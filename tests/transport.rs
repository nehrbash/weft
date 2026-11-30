use serde_json::{Value, json};
use std::{
    fs,
    os::unix::fs::{DirBuilderExt, PermissionsExt},
    path::PathBuf,
    process::Stdio,
    sync::atomic::{AtomicU64, Ordering},
    time::Duration,
};
use tokio::{
    io::{AsyncBufReadExt, AsyncWriteExt, BufReader},
    net::UnixStream,
    process::{Child, ChildStdin, ChildStdout, Command},
    time::timeout,
};

static NEXT: AtomicU64 = AtomicU64::new(0);

struct Server {
    directory: PathBuf,
    child: Child,
    input: Option<ChildStdin>,
    output: BufReader<ChildStdout>,
}

impl Server {
    async fn new() -> Self {
        let directory = std::env::temp_dir().join(format!(
            "weft-transport-test-{}-{}",
            std::process::id(),
            NEXT.fetch_add(1, Ordering::Relaxed)
        ));
        fs::DirBuilder::new()
            .mode(0o700)
            .create(&directory)
            .unwrap();
        let mut child = Command::new(env!("CARGO_BIN_EXE_weft-transport"))
            .args([
                "serve",
                directory.join("socket").to_str().unwrap(),
                "8",
                "1",
            ])
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::inherit())
            .kill_on_drop(true)
            .spawn()
            .unwrap();
        let input = child.stdin.take();
        let output = BufReader::new(child.stdout.take().unwrap());
        let mut server = Self {
            directory,
            child,
            input,
            output,
        };
        assert_eq!(server.receive().await, json!({"ready":true}));
        server
    }
    async fn connect(&self) -> UnixStream {
        UnixStream::connect(self.directory.join("socket"))
            .await
            .unwrap()
    }
    async fn receive(&mut self) -> Value {
        let mut line = String::new();
        timeout(Duration::from_secs(3), self.output.read_line(&mut line))
            .await
            .unwrap()
            .unwrap();
        serde_json::from_str(&line).unwrap()
    }
    async fn respond(&mut self, id: &Value, value: Value) {
        let line = format!("{}\n", json!({"id":id,"response":value}));
        self.input
            .as_mut()
            .unwrap()
            .write_all(line.as_bytes())
            .await
            .unwrap();
    }
    async fn stop(&mut self) {
        drop(self.input.take());
        assert!(
            timeout(Duration::from_secs(3), self.child.wait())
                .await
                .unwrap()
                .unwrap()
                .success()
        );
        assert!(!self.directory.join("socket").exists());
    }
}
impl Drop for Server {
    fn drop(&mut self) {
        let _ = self.child.start_kill();
        let _ = fs::remove_dir_all(&self.directory);
    }
}

async fn reply(stream: UnixStream) -> Value {
    let mut line = String::new();
    timeout(
        Duration::from_secs(3),
        BufReader::new(stream).read_line(&mut line),
    )
    .await
    .unwrap()
    .unwrap();
    serde_json::from_str(&line).unwrap()
}

#[tokio::test]
async fn partial_clients_do_not_block_complete_requests() {
    let mut server = Server::new().await;
    assert_eq!(
        fs::metadata(server.directory.join("socket"))
            .unwrap()
            .permissions()
            .mode()
            & 0o777,
        0o600
    );
    let mut partial = server.connect().await;
    partial.write_all(b"{\"code\":\"").await.unwrap();
    let mut complete = server.connect().await;
    complete
        .write_all("{\"code\":\"é\"}\n".as_bytes())
        .await
        .unwrap();
    let request = server.receive().await;
    assert_eq!(request["request"]["code"], "é");
    server.respond(&request["id"], json!({"result":42})).await;
    assert_eq!(reply(complete).await["result"], 42);
    drop(partial);
    server.stop().await;
}

#[tokio::test]
async fn queued_disconnect_is_not_dispatched_and_late_reply_is_not_reused() {
    let mut server = Server::new().await;
    let mut first = server.connect().await;
    first.write_all(b"{\"code\":\"first\"}\n").await.unwrap();
    let first_request = server.receive().await;
    let mut abandoned = server.connect().await;
    abandoned
        .write_all(b"{\"code\":\"must-not-run\"}\n")
        .await
        .unwrap();
    tokio::time::sleep(Duration::from_millis(30)).await;
    drop(abandoned);
    server
        .respond(&first_request["id"], json!({"result":1}))
        .await;
    assert_eq!(reply(first).await["result"], 1);
    let mut next = server.connect().await;
    next.write_all(b"{\"code\":\"next\"}\n").await.unwrap();
    let next_request = server.receive().await;
    assert_eq!(next_request["request"]["code"], "next");
    assert_ne!(first_request["id"], next_request["id"]);
    server
        .respond(&first_request["id"], json!({"result":"stale"}))
        .await;
    server
        .respond(&next_request["id"], json!({"result":2}))
        .await;
    assert_eq!(reply(next).await["result"], 2);
    server.stop().await;
}

#[tokio::test]
async fn live_listener_cannot_be_replaced() {
    let mut server = Server::new().await;
    let result = Command::new(env!("CARGO_BIN_EXE_weft-transport"))
        .args([
            "serve",
            server.directory.join("socket").to_str().unwrap(),
            "8",
            "1",
        ])
        .stdin(Stdio::null())
        .output()
        .await
        .unwrap();
    assert!(!result.status.success());
    let mut stream = server.connect().await;
    stream.write_all(b"{}\n").await.unwrap();
    let request = server.receive().await;
    server.respond(&request["id"], json!({"alive":true})).await;
    assert_eq!(reply(stream).await["alive"], true);
    server.stop().await;
}

#[tokio::test]
async fn helper_death_closes_accepted_request_without_retry() {
    let mut server = Server::new().await;
    let mut client = Command::new(env!("CARGO_BIN_EXE_weft-transport"))
        .args([
            "request-loop",
            server.directory.join("socket").to_str().unwrap(),
            "2",
        ])
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    client
        .stdin
        .as_mut()
        .unwrap()
        .write_all(b"{\"mutate\":true}\n")
        .await
        .unwrap();
    assert_eq!(server.receive().await["request"]["mutate"], true);
    server.child.kill().await.unwrap();
    let output = timeout(Duration::from_secs(3), client.wait_with_output())
        .await
        .unwrap()
        .unwrap();
    assert!(!output.status.success());
    assert!(output.stdout.is_empty());
    assert!(String::from_utf8_lossy(&output.stderr).contains("outcome may be unknown"));
}

#[tokio::test]
async fn expired_queued_request_is_never_dispatched() {
    let mut server = Server::new().await;
    let mut first = server.connect().await;
    first.write_all(b"{\"code\":\"first\"}\n").await.unwrap();
    let first_request = server.receive().await;
    let mut expired = server.connect().await;
    expired
        .write_all(b"{\"code\":\"expired\"}\n")
        .await
        .unwrap();
    let mut line = String::new();
    assert_eq!(
        timeout(
            Duration::from_secs(12),
            BufReader::new(expired).read_line(&mut line)
        )
        .await
        .unwrap()
        .unwrap(),
        0
    );
    server
        .respond(&first_request["id"], json!({"result":1}))
        .await;
    assert_eq!(reply(first).await["result"], 1);
    let mut next = server.connect().await;
    next.write_all(b"{\"code\":\"next\"}\n").await.unwrap();
    let next_request = server.receive().await;
    assert_eq!(next_request["request"]["code"], "next");
    server
        .respond(&next_request["id"], json!({"result":2}))
        .await;
    assert_eq!(reply(next).await["result"], 2);
    server.stop().await;
}
