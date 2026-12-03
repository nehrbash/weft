use crate::frame::{MAX_FRAME, PROVIDER_FRAME, read_raw, write_raw};
use std::io;
use std::process::Stdio;
use std::time::Duration;
use tokio::io::{AsyncRead, AsyncWrite, AsyncWriteExt, BufReader};
use tokio::process::{Child, Command};
use tokio::signal::unix::{SignalKind, signal};
use tokio::task::JoinHandle;
use tokio::time::{Instant, sleep, timeout};

#[derive(Clone, Copy)]
struct Deadlines {
    frame_limit: usize,
    frame: Duration,
    write: Duration,
    drain: Duration,
    terminate: Duration,
    reap: Duration,
}

impl Default for Deadlines {
    fn default() -> Self {
        Self {
            frame_limit: MAX_FRAME,
            frame: Duration::from_secs(10),
            write: Duration::from_secs(10),
            drain: Duration::from_secs(65),
            terminate: Duration::from_secs(3),
            reap: Duration::from_secs(5),
        }
    }
}

async fn relay<R, W>(reader: R, mut writer: W, deadlines: Deadlines) -> io::Result<()>
where
    R: AsyncRead + Unpin,
    W: AsyncWrite + Unpin,
{
    let mut reader = BufReader::new(reader);
    while let Some(frame) =
        read_raw(&mut reader, None, deadlines.frame, deadlines.frame_limit).await?
    {
        write_raw(&mut writer, &frame, deadlines.write, deadlines.frame_limit).await?;
    }
    timeout(deadlines.write, writer.shutdown())
        .await
        .map_err(|_| io::Error::new(io::ErrorKind::TimedOut, "stdio writer did not close"))?
}

fn signal_group(pid: u32, signal: libc::c_int) -> io::Result<()> {
    let result = unsafe { libc::kill(-(pid as libc::pid_t), signal) };
    if result == 0 {
        return Ok(());
    }
    let error = io::Error::last_os_error();
    if error.raw_os_error() == Some(libc::ESRCH) {
        Ok(())
    } else {
        Err(error)
    }
}

async fn exited_without_reaping(pid: u32) -> io::Result<()> {
    loop {
        {
            let mut info: libc::siginfo_t = unsafe { std::mem::zeroed() };
            let result = unsafe {
                libc::waitid(
                    libc::P_PID,
                    pid as libc::id_t,
                    &mut info,
                    libc::WEXITED | libc::WNOHANG | libc::WNOWAIT,
                )
            };
            if result == 0 {
                if unsafe { info.si_pid() } != 0 {
                    return Ok(());
                }
            } else {
                let error = io::Error::last_os_error();
                if error.kind() != io::ErrorKind::Interrupted {
                    return Err(error);
                }
            }
        }
        sleep(Duration::from_millis(20)).await;
    }
}

async fn terminate(
    child: &mut Child,
    pid: u32,
    exited: bool,
    deadlines: Deadlines,
) -> io::Result<()> {
    // EOF lets Guile cancel managed jobs that have their own process groups.
    if !exited
        && timeout(deadlines.terminate, exited_without_reaping(pid))
            .await
            .is_err()
    {
        signal_group(pid, libc::SIGTERM)?;
        let _ = timeout(deadlines.terminate, exited_without_reaping(pid)).await;
    }
    // The unreaped leader reserves the process-group identity until descendants are stopped.
    signal_group(pid, libc::SIGKILL)?;
    let status = timeout(deadlines.reap, child.wait()).await.map_err(|_| {
        io::Error::new(io::ErrorKind::TimedOut, "stdio child could not be reaped")
    })??;
    if exited && !status.success() {
        Err(io::Error::other(format!(
            "stdio child exited with {status}"
        )))
    } else {
        Ok(())
    }
}

fn task_result(result: Result<io::Result<()>, tokio::task::JoinError>) -> io::Result<()> {
    result.map_err(io::Error::other)?
}

async fn stop_relay(task: &mut JoinHandle<io::Result<()>>, finished: bool) {
    if !finished {
        task.abort();
        let _ = task.await;
    }
}

async fn run_io<R, W>(args: &[String], reader: R, writer: W, deadlines: Deadlines) -> io::Result<()>
where
    R: AsyncRead + Unpin + Send + 'static,
    W: AsyncWrite + Unpin + Send + 'static,
{
    run_process(args, None, reader, writer, deadlines).await
}

async fn run_process<R, W>(
    args: &[String],
    cwd: Option<&str>,
    reader: R,
    writer: W,
    deadlines: Deadlines,
) -> io::Result<()>
where
    R: AsyncRead + Unpin + Send + 'static,
    W: AsyncWrite + Unpin + Send + 'static,
{
    let (program, arguments) = args.split_first().ok_or_else(|| {
        io::Error::new(
            io::ErrorKind::InvalidInput,
            "stdio requires a child command",
        )
    })?;
    let mut terminate_signal = signal(SignalKind::terminate())?;
    let mut interrupt_signal = signal(SignalKind::interrupt())?;
    let mut command = Command::new(program);
    command
        .args(arguments)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::inherit())
        .kill_on_drop(true);
    match cwd {
        Some(directory) => {
            command
                .current_dir(directory)
                .env_remove("WEFT_TRANSPORT_STDIO");
        }
        None => {
            command.env("WEFT_TRANSPORT_STDIO", "1");
        }
    }
    crate::process::configure_owned(&mut command);
    let mut child = command.spawn()?;
    let pid = child.id().expect("spawned child has a PID");
    let input = child.stdin.take().expect("child stdin is piped");
    let output = child.stdout.take().expect("child stdout is piped");
    let mut incoming = tokio::spawn(relay(reader, input, deadlines));
    let mut outgoing = tokio::spawn(relay(output, writer, deadlines));
    let mut incoming_done = false;
    let mut outgoing_done = false;
    let mut child_exited = false;
    let mut drain_deadline = None;
    let child_exit = exited_without_reaping(pid);
    tokio::pin!(child_exit);

    let result = loop {
        tokio::select! {
            result = &mut incoming, if !incoming_done => {
                incoming_done = true;
                if let Err(error) = task_result(result) {
                    break Err(error);
                }
                drain_deadline = Some(Instant::now() + deadlines.drain);
            }
            result = &mut outgoing, if !outgoing_done => {
                outgoing_done = true;
                if let Err(error) = task_result(result) {
                    break Err(error);
                }
                if child_exited {
                    break Ok(());
                }
                if drain_deadline.is_none() {
                    drain_deadline = Some(Instant::now() + deadlines.drain);
                }
            }
            result = &mut child_exit, if !child_exited => {
                if let Err(error) = result {
                    break Err(error);
                }
                child_exited = true;
                if let Err(error) = signal_group(pid, libc::SIGKILL) {
                    break Err(error);
                }
                stop_relay(&mut incoming, incoming_done).await;
                incoming_done = true;
                if outgoing_done {
                    break Ok(());
                }
                drain_deadline = Some(Instant::now() + deadlines.drain);
            }
            _ = terminate_signal.recv() => {
                break Err(io::Error::new(io::ErrorKind::Interrupted, "stdio transport terminated"));
            }
            _ = interrupt_signal.recv() => {
                break Err(io::Error::new(io::ErrorKind::Interrupted, "stdio transport interrupted"));
            }
            _ = async {
                match drain_deadline {
                    Some(deadline) => tokio::time::sleep_until(deadline).await,
                    None => std::future::pending().await,
                }
            } => {
                break Err(io::Error::new(io::ErrorKind::TimedOut, "stdio child did not finish after input closed"));
            }
        }
    };

    stop_relay(&mut incoming, incoming_done).await;
    let cleanup = terminate(&mut child, pid, child_exited, deadlines).await;
    stop_relay(&mut outgoing, outgoing_done).await;
    result.and(cleanup)
}

pub async fn run(args: &[String]) -> io::Result<()> {
    run_io(
        args,
        tokio::io::stdin(),
        tokio::io::stdout(),
        Deadlines::default(),
    )
    .await
}

pub async fn provider(args: &[String]) -> io::Result<()> {
    let (cwd, command) = args.split_first().ok_or_else(|| {
        io::Error::new(
            io::ErrorKind::InvalidInput,
            "provider requires a directory and command",
        )
    })?;
    run_process(
        command,
        Some(cwd),
        tokio::io::stdin(),
        tokio::io::stdout(),
        Deadlines {
            frame_limit: PROVIDER_FRAME,
            ..Deadlines::default()
        },
    )
    .await
}

#[cfg(test)]
mod tests {
    use super::*;
    use tokio::io::{AsyncReadExt, duplex};

    fn arguments(script: &str) -> Vec<String> {
        vec!["sh".into(), "-c".into(), script.into()]
    }

    fn deadlines() -> Deadlines {
        Deadlines {
            frame_limit: MAX_FRAME,
            frame: Duration::from_millis(150),
            write: Duration::from_millis(150),
            drain: Duration::from_secs(2),
            terminate: Duration::from_millis(150),
            reap: Duration::from_secs(2),
        }
    }

    #[tokio::test]
    async fn eof_drains_pipelined_requests_without_parsing_json() {
        let (writer, mut output) = duplex(1024);
        let input = std::io::Cursor::new(b"{}\nnot JSON\n{\"id\":3}\n".to_vec());
        let task = tokio::spawn(async move {
            run_io(
                &arguments("while IFS= read -r line; do printf '%s\\n' \"$line\"; done"),
                input,
                writer,
                deadlines(),
            )
            .await
        });
        let mut bytes = Vec::new();
        output.read_to_end(&mut bytes).await.unwrap();
        task.await.unwrap().unwrap();
        assert_eq!(bytes, b"{}\nnot JSON\n{\"id\":3}\n");
    }

    #[tokio::test]
    async fn idle_input_has_no_partial_frame_deadline() {
        let (mut input, reader) = duplex(1024);
        let (writer, mut output) = duplex(1024);
        let task = tokio::spawn(relay(reader, writer, deadlines()));
        sleep(Duration::from_millis(250)).await;
        input.write_all(b"idle then ready\n").await.unwrap();
        input.shutdown().await.unwrap();
        let mut bytes = Vec::new();
        output.read_to_end(&mut bytes).await.unwrap();
        task.await.unwrap().unwrap();
        assert_eq!(bytes, b"idle then ready\n");
    }

    #[tokio::test]
    async fn partial_child_frame_times_out_and_reaps_child() {
        let (writer, mut output) = duplex(1024);
        let input = std::io::Cursor::new(Vec::<u8>::new());
        let task = tokio::spawn(async move {
            run_io(
                &arguments("printf '{'; sleep 60"),
                input,
                writer,
                deadlines(),
            )
            .await
        });
        let mut bytes = Vec::new();
        output.read_to_end(&mut bytes).await.unwrap();
        let error = timeout(Duration::from_secs(3), task)
            .await
            .unwrap()
            .unwrap()
            .unwrap_err();
        assert_eq!(error.kind(), io::ErrorKind::TimedOut);
        assert!(bytes.is_empty());
    }

    #[tokio::test]
    async fn exited_leader_cannot_leave_descendants_holding_stdout() {
        let (writer, mut output) = duplex(1024);
        let input = std::io::Cursor::new(Vec::<u8>::new());
        let task = tokio::spawn(async move {
            run_io(
                &arguments("sleep 60 & printf '%s\\n' \"$!\""),
                input,
                writer,
                deadlines(),
            )
            .await
        });
        let mut bytes = Vec::new();
        timeout(Duration::from_secs(3), output.read_to_end(&mut bytes))
            .await
            .unwrap()
            .unwrap();
        task.await.unwrap().unwrap();
        let pid = String::from_utf8(bytes)
            .unwrap()
            .trim()
            .parse::<u32>()
            .unwrap();
        // SIGKILL completion is asynchronous for grandchildren.
        let deadline = Instant::now() + Duration::from_secs(3);
        loop {
            match std::fs::read_to_string(format!("/proc/{pid}/stat")) {
                Ok(stat) => {
                    let (_, status) = stat.rsplit_once(") ").unwrap();
                    if matches!(status.chars().next(), Some('Z' | 'X' | 'x')) {
                        break;
                    }
                    assert!(
                        Instant::now() < deadline,
                        "descendant is still running: {stat}"
                    );
                }
                Err(error) if error.kind() == io::ErrorKind::NotFound => break,
                Err(error) => panic!("could not inspect descendant {pid}: {error}"),
            }
            sleep(Duration::from_millis(10)).await;
        }
    }

    #[tokio::test]
    async fn unsuccessful_child_exit_is_reported() {
        let input = std::io::Cursor::new(Vec::<u8>::new());
        let error = run_io(&arguments("exit 23"), input, tokio::io::sink(), deadlines())
            .await
            .unwrap_err();
        assert!(error.to_string().contains("23"));
    }

    #[tokio::test]
    async fn output_eof_allows_child_cleanup() {
        let input = std::io::Cursor::new(Vec::<u8>::new());
        let error = run_io(
            &arguments("exec 1>&-; sleep 0.1; exit 24"),
            input,
            tokio::io::sink(),
            deadlines(),
        )
        .await
        .unwrap_err();
        assert!(error.to_string().contains("24"));
    }

    #[tokio::test]
    async fn provider_sets_owner_directory_and_removes_wrapper_marker() {
        let (writer, mut output) = duplex(1024);
        let task = tokio::spawn(async move {
            run_process(
                &arguments("printf '%s/%s\\n' \"$PWD\" \"${WEFT_TRANSPORT_STDIO-unset}\""),
                Some("/tmp"),
                std::io::Cursor::new(Vec::<u8>::new()),
                writer,
                deadlines(),
            )
            .await
        });
        let mut bytes = Vec::new();
        output.read_to_end(&mut bytes).await.unwrap();
        task.await.unwrap().unwrap();
        assert_eq!(bytes, b"/tmp/unset\n");
    }

    #[tokio::test]
    async fn provider_relays_multi_megabyte_frames() {
        run_process(
            &arguments("printf '%02097152d\\n' 0"),
            Some("/tmp"),
            std::io::Cursor::new(Vec::<u8>::new()),
            tokio::io::sink(),
            Deadlines {
                frame_limit: PROVIDER_FRAME,
                ..deadlines()
            },
        )
        .await
        .unwrap();
    }

    #[tokio::test]
    async fn provider_frame_limit_counts_newline() {
        let settings = Deadlines {
            frame_limit: 131072,
            ..deadlines()
        };
        run_process(
            &arguments("printf '%0131071d\\n' 0"),
            Some("/tmp"),
            std::io::Cursor::new(Vec::<u8>::new()),
            tokio::io::sink(),
            settings,
        )
        .await
        .unwrap();
        let error = run_process(
            &arguments("printf '%0131072d\\n' 0"),
            Some("/tmp"),
            std::io::Cursor::new(Vec::<u8>::new()),
            tokio::io::sink(),
            settings,
        )
        .await
        .unwrap_err();
        assert_eq!(error.kind(), io::ErrorKind::InvalidData);
    }
}
