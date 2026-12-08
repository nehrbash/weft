use std::{fs, process::Stdio, time::Duration};
use tokio::{
    io::{AsyncBufReadExt, BufReader},
    process::Command,
    time::{sleep, timeout},
};

fn running(pid: u32) -> bool {
    match fs::read_to_string(format!("/proc/{pid}/stat")) {
        Ok(stat) => !matches!(
            stat.rsplit_once(") ").unwrap().1.chars().next(),
            Some('Z' | 'X' | 'x')
        ),
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => false,
        // ESRCH: the process exited while its stat file was being read.
        Err(error) if error.raw_os_error() == Some(3) => false,
        Err(error) => panic!("cannot inspect owned process: {error}"),
    }
}

async fn dies_with_helper(mode: &[&str]) {
    let mut helper = Command::new(env!("CARGO_BIN_EXE_weft-transport"))
        .args(mode)
        .args(["sh", "-c", "printf '%s\\n' \"$$\"; exec sleep 60"])
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::inherit())
        .kill_on_drop(true)
        .spawn()
        .unwrap();
    let mut line = String::new();
    timeout(
        Duration::from_secs(3),
        BufReader::new(helper.stdout.take().unwrap()).read_line(&mut line),
    )
    .await
    .unwrap()
    .unwrap();
    let pid = line.trim().parse::<u32>().unwrap();
    assert!(running(pid));
    helper.kill().await.unwrap();
    let stopped = timeout(Duration::from_secs(3), async {
        while running(pid) {
            sleep(Duration::from_millis(10)).await;
        }
    })
    .await
    .is_ok();
    if !stopped {
        unsafe {
            libc::kill(pid as libc::pid_t, libc::SIGKILL);
        }
    }
    assert!(
        stopped,
        "direct child {pid} survived its supervisor's SIGKILL"
    );
}

#[tokio::test]
async fn provider_dies_when_supervisor_is_killed() {
    dies_with_helper(&["provider", "/tmp"]).await;
}

#[tokio::test]
async fn stdio_child_dies_when_supervisor_is_killed() {
    dies_with_helper(&["stdio", "--"]).await;
}
