use crate::frame::{self, IPC_LIMIT, MAX_FRAME};
use serde_json::{Value, json};
use std::{
    collections::HashMap,
    fs::{self, File, OpenOptions},
    io,
    os::{
        fd::AsRawFd,
        unix::fs::{FileTypeExt, MetadataExt, OpenOptionsExt, PermissionsExt},
    },
    path::{Path, PathBuf},
    sync::{Arc, Mutex},
    time::Duration,
};
use tokio::{
    io::BufReader,
    net::{UnixListener, UnixStream},
    sync::{Semaphore, mpsc, oneshot},
    task::JoinSet,
    time::timeout,
};

const IO_TIME: Duration = Duration::from_secs(10);
const RESPONSE_TIME: Duration = Duration::from_secs(65);
type Pending = Arc<Mutex<HashMap<u64, oneshot::Sender<Value>>>>;

struct SocketOwner {
    path: PathBuf,
    inode: Option<(u64, u64)>,
    _lock: File,
}

impl SocketOwner {
    async fn bind(path: &Path) -> io::Result<(Self, UnixListener)> {
        let directory = path
            .parent()
            .ok_or_else(|| frame::invalid("Socket needs a parent directory"))?;
        if !directory.exists() {
            fs::create_dir(directory)?;
            fs::set_permissions(directory, fs::Permissions::from_mode(0o700))?;
        }
        let info = fs::symlink_metadata(directory)?;
        if !info.is_dir() || info.uid() != unsafe { libc::getuid() } || info.mode() & 0o077 != 0 {
            return Err(frame::invalid(
                "Socket directory must be owned by this user with mode 0700",
            ));
        }
        let lock = OpenOptions::new()
            .write(true)
            .create(true)
            .truncate(false)
            .mode(0o600)
            .custom_flags(libc::O_NOFOLLOW | libc::O_CLOEXEC)
            .open(format!("{}.lock", path.display()))?;
        if unsafe { libc::flock(lock.as_raw_fd(), libc::LOCK_EX | libc::LOCK_NB) } != 0 {
            return Err(io::Error::last_os_error());
        }
        let mut owner = Self {
            path: path.to_owned(),
            inode: None,
            _lock: lock,
        };
        match fs::symlink_metadata(path) {
            Ok(info) => {
                if !info.file_type().is_socket() || info.uid() != unsafe { libc::getuid() } {
                    return Err(frame::invalid("Refusing to replace non-owned socket path"));
                }
                match timeout(IO_TIME, UnixStream::connect(path)).await {
                    Ok(Err(error))
                        if matches!(
                            error.kind(),
                            io::ErrorKind::ConnectionRefused | io::ErrorKind::NotFound
                        ) =>
                    {
                        fs::remove_file(path)?
                    }
                    _ => {
                        return Err(io::Error::new(
                            io::ErrorKind::AddrInUse,
                            "Transport already running",
                        ));
                    }
                }
            }
            Err(error) if error.kind() == io::ErrorKind::NotFound => (),
            Err(error) => return Err(error),
        }
        let listener = UnixListener::bind(path)?;
        let info = fs::symlink_metadata(path)?;
        owner.inode = Some((info.dev(), info.ino()));
        fs::set_permissions(path, fs::Permissions::from_mode(0o600))?;
        Ok((owner, listener))
    }
}

impl Drop for SocketOwner {
    fn drop(&mut self) {
        if let Ok(info) = fs::symlink_metadata(&self.path) {
            if self.inode == Some((info.dev(), info.ino())) {
                let _ = fs::remove_file(&self.path);
            }
        }
    }
}

struct PendingGuard {
    id: u64,
    pending: Pending,
}
impl Drop for PendingGuard {
    fn drop(&mut self) {
        self.pending.lock().unwrap().remove(&self.id);
    }
}

async fn connection(
    mut stream: UnixStream,
    id: u64,
    dispatch: Arc<Semaphore>,
    pending: Pending,
    output: mpsc::Sender<(u64, Value)>,
) -> io::Result<()> {
    let request = frame::read_json(
        &mut BufReader::new(&mut stream),
        Some(IO_TIME),
        IO_TIME,
        MAX_FRAME,
    )
    .await?
    .ok_or_else(|| frame::invalid("Empty request"))?;
    let permit = timeout(IO_TIME, dispatch.acquire_owned())
        .await?
        .map_err(io::Error::other)?;
    // Queued clients must still be attached when their request is dispatched.
    let mut extra = [0u8; 1];
    match stream.try_read(&mut extra) {
        Ok(_) => {
            return Err(frame::invalid(
                "Client disconnected or sent another request",
            ));
        }
        Err(error) if error.kind() == io::ErrorKind::WouldBlock => (),
        Err(error) => return Err(error),
    }
    let (send, receive) = oneshot::channel();
    pending.lock().unwrap().insert(id, send);
    let _pending = PendingGuard { id, pending };
    timeout(IO_TIME, output.send((id, request)))
        .await?
        .map_err(io::Error::other)?;
    let disconnected = async {
        loop {
            stream.readable().await?;
            match stream.try_read(&mut [0u8; 1]) {
                Err(error) if error.kind() == io::ErrorKind::WouldBlock => continue,
                Err(error) => return Err(error),
                Ok(_) => {
                    return Err(frame::invalid(
                        "Client disconnected or sent another request",
                    ));
                }
            }
        }
    };
    let reply = timeout(RESPONSE_TIME, async {
        tokio::select! {
            reply = receive => reply.map_err(io::Error::other),
            error = disconnected => error,
        }
    })
    .await??;
    drop(permit);
    frame::write_json(&mut stream, &reply, IO_TIME, MAX_FRAME).await
}

pub async fn serve(path: &str, clients: usize, dispatch: usize) -> io::Result<()> {
    let (_owner, listener) = SocketOwner::bind(Path::new(path)).await?;
    let pending: Pending = Arc::new(Mutex::new(HashMap::new()));
    let (outgoing, mut requests) = mpsc::channel::<(u64, Value)>(clients);
    let output_pending = pending.clone();
    let mut writer = tokio::spawn(async move {
        let mut stdout = tokio::io::stdout();
        frame::write_json(&mut stdout, &json!({"ready":true}), IO_TIME, IPC_LIMIT).await?;
        while let Some((id, request)) = requests.recv().await {
            if output_pending.lock().unwrap().contains_key(&id) {
                frame::write_json(
                    &mut stdout,
                    &json!({"id":id,"request":request}),
                    RESPONSE_TIME,
                    IPC_LIMIT,
                )
                .await?;
            }
        }
        Ok::<_, io::Error>(())
    });
    let input_pending = pending.clone();
    let mut reader = tokio::spawn(async move {
        let mut stdin = BufReader::new(tokio::io::stdin());
        while let Some(reply) = frame::read_json(&mut stdin, None, IO_TIME, IPC_LIMIT).await? {
            let id = reply
                .get("id")
                .and_then(Value::as_u64)
                .ok_or_else(|| frame::invalid("Invalid dispatcher response ID"))?;
            let value = reply
                .get("response")
                .ok_or_else(|| frame::invalid("Missing dispatcher response"))?;
            if let Some(sender) = input_pending.lock().unwrap().remove(&id) {
                let _ = sender.send(value.clone());
            }
        }
        Ok::<_, io::Error>(())
    });
    let slots = Arc::new(Semaphore::new(clients));
    let dispatch = Arc::new(Semaphore::new(dispatch));
    let mut tasks = JoinSet::new();
    let mut id: u64 = 0;
    let mut term = tokio::signal::unix::signal(tokio::signal::unix::SignalKind::terminate())?;
    let mut interrupt = tokio::signal::unix::signal(tokio::signal::unix::SignalKind::interrupt())?;
    let result = loop {
        tokio::select! {
            accepted = listener.accept() => {
                let (stream, _) = match accepted { Ok(pair) => pair, Err(error) => break Err(error) };
                if let Ok(slot) = slots.clone().try_acquire_owned() {
                    id = id.checked_add(1).ok_or_else(|| io::Error::other("Transport request ID exhausted"))?;
                    let pending = pending.clone(); let outgoing = outgoing.clone(); let dispatch = dispatch.clone();
                    tasks.spawn(async move { let _slot = slot; connection(stream, id, dispatch, pending, outgoing).await });
                }
            }
            result = &mut reader => break result.map_err(io::Error::other).and_then(|result| result),
            result = &mut writer => break result.map_err(io::Error::other).and_then(|result| result),
            _ = tasks.join_next(), if !tasks.is_empty() => (),
            _ = term.recv() => break Ok(()),
            _ = interrupt.recv() => break Ok(()),
        }
    };
    reader.abort();
    writer.abort();
    tasks.abort_all();
    while tasks.join_next().await.is_some() {}
    pending.lock().unwrap().clear();
    result
}

async fn exchange(path: &str, request: &Value, deadline: Duration) -> io::Result<Value> {
    timeout(deadline, async {
        let mut stream = UnixStream::connect(path).await?;
        frame::write_json(&mut stream, request, deadline, MAX_FRAME).await?;
        frame::read_json(
            &mut BufReader::new(stream),
            Some(deadline),
            deadline,
            MAX_FRAME,
        )
        .await?
        .ok_or_else(|| {
            frame::invalid("Transport closed without a reply; operation outcome may be unknown")
        })
    })
    .await?
}

pub async fn client(path: &str, deadline: Duration, repeat: bool) -> io::Result<()> {
    let mut stdin = BufReader::new(tokio::io::stdin());
    let mut stdout = tokio::io::stdout();
    while let Some(request) = frame::read_json(&mut stdin, None, IO_TIME, MAX_FRAME).await? {
        let reply = exchange(path, &request, deadline).await?;
        frame::write_json(&mut stdout, &reply, IO_TIME, MAX_FRAME).await?;
        if !repeat {
            break;
        }
    }
    Ok(())
}
