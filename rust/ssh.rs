use crate::frame::{MAX_FRAME, read_json, write_json};
use std::{io, process::Stdio, time::Duration};
use tokio::{
    io::{AsyncBufRead, AsyncWrite, BufReader},
    process::Command,
    time::timeout,
};

const EXCHANGE_TIMEOUT: Duration = Duration::from_secs(10);
const REMOTE_COMMAND: &str = "exec \"$HOME/.guix-home/profile/bin/weft\" agent-bridge";
const STAGE_COMMAND: &str = "exec \"$HOME/.guix-home/profile/bin/weft\" stage-bridge";

fn arguments<'a>(host: &'a str, remote: &'a str) -> io::Result<Vec<&'a str>> {
    if host.is_empty()
        || host.len() > 255
        || host.starts_with('-')
        || !host
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || b"-_.@:".contains(&b))
    {
        return Err(io::Error::new(
            io::ErrorKind::InvalidInput,
            "invalid SSH host or alias",
        ));
    }
    Ok(vec![
        "-T",
        "-o",
        "BatchMode=yes",
        "-o",
        "StrictHostKeyChecking=yes",
        "-o",
        "ConnectTimeout=5",
        "-o",
        "ServerAliveInterval=5",
        "-o",
        "ServerAliveCountMax=2",
        "--",
        host,
        remote,
    ])
}

async fn relay<R, W>(
    host: &str,
    remote: &str,
    program: &str,
    input: &mut R,
    output: &mut W,
    exchange_timeout: Duration,
) -> io::Result<()>
where
    R: AsyncBufRead + Unpin,
    W: AsyncWrite + Unpin,
{
    let mut terminate = tokio::signal::unix::signal(tokio::signal::unix::SignalKind::terminate())?;
    let mut interrupt = tokio::signal::unix::signal(tokio::signal::unix::SignalKind::interrupt())?;
    let mut command = Command::new(program);
    command
        .args(arguments(host, remote)?)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::inherit())
        .kill_on_drop(true);
    crate::process::configure_owned(&mut command);
    let mut child = command.spawn()?;
    let pid = child.id().expect("new child has a PID");
    let mut remote_input = child.stdin.take().expect("piped child stdin");
    let mut remote_output = BufReader::new(child.stdout.take().expect("piped child stdout"));
    let exchange = async {
        while let Some(request) = read_json(input, None, exchange_timeout, MAX_FRAME).await? {
            if !request.is_object() {
                return Err(io::Error::new(
                    io::ErrorKind::InvalidData,
                    "expected a broker request object",
                ));
            }
            let reply = timeout(exchange_timeout, async {
                write_json(&mut remote_input, &request, exchange_timeout, MAX_FRAME).await?;
                read_json(
                    &mut remote_output,
                    Some(exchange_timeout),
                    exchange_timeout,
                    MAX_FRAME,
                )
                .await?
                .ok_or_else(|| {
                    io::Error::new(
                        io::ErrorKind::UnexpectedEof,
                        "SSH bridge closed without a reply; operation outcome may be unknown",
                    )
                })
            })
            .await
            .map_err(|_| {
                io::Error::new(
                    io::ErrorKind::TimedOut,
                    "SSH exchange timed out; operation outcome may be unknown",
                )
            })??;
            if !reply.is_object() {
                return Err(io::Error::new(
                    io::ErrorKind::InvalidData,
                    "expected a broker reply object",
                ));
            }
            write_json(output, &reply, exchange_timeout, MAX_FRAME).await?;
        }
        Ok(())
    };
    let result = tokio::select! {
        result = exchange => result,
        _ = terminate.recv() => Ok(()),
        _ = interrupt.recv() => Ok(()),
    };
    // Keep the leader unreaped until its process group has been stopped.
    unsafe { libc::kill(-(pid as libc::pid_t), libc::SIGKILL) };
    drop(remote_input);
    drop(remote_output);
    let reaped = child.wait().await;
    match result {
        Err(error) => Err(error),
        Ok(()) => reaped.map(|_| ()),
    }
}

pub async fn run(host: &str, program: &str) -> io::Result<()> {
    relay(
        host,
        REMOTE_COMMAND,
        program,
        &mut BufReader::new(tokio::io::stdin()),
        &mut tokio::io::stdout(),
        EXCHANGE_TIMEOUT,
    )
    .await
}

/// Relay owner stage frames to `weft stage-bridge` on HOST; one reply per request.
pub async fn run_stage(host: &str, program: &str) -> io::Result<()> {
    relay(
        host,
        STAGE_COMMAND,
        program,
        &mut BufReader::new(tokio::io::stdin()),
        &mut tokio::io::stdout(),
        EXCHANGE_TIMEOUT,
    )
    .await
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;
    use std::{fs, os::unix::fs::PermissionsExt, path::PathBuf};
    use tokio::io::{AsyncWriteExt, BufReader};

    static NEXT_FIXTURE: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);

    struct Fixture(PathBuf);

    impl Fixture {
        fn new(body: &str) -> Self {
            let path = std::env::temp_dir().join(format!(
                "weft-ssh-test-{}-{}-{}",
                std::process::id(),
                std::time::SystemTime::now()
                    .duration_since(std::time::UNIX_EPOCH)
                    .unwrap()
                    .as_nanos(),
                NEXT_FIXTURE.fetch_add(1, std::sync::atomic::Ordering::Relaxed)
            ));
            fs::create_dir(&path).unwrap();
            let script = path.join("ssh");
            fs::write(&script, format!("#!/bin/sh\nprintf '%s\\n' \"$@\" > '{}'/args\necho start >> '{}'/starts\necho $$ > '{}'/pid\n{body}\n", path.display(), path.display(), path.display())).unwrap();
            fs::set_permissions(&script, fs::Permissions::from_mode(0o700)).unwrap();
            Self(path)
        }

        fn program(&self) -> String {
            self.0.join("ssh").to_string_lossy().into_owned()
        }
    }

    impl Drop for Fixture {
        fn drop(&mut self) {
            let _ = fs::remove_dir_all(&self.0);
        }
    }

    #[test]
    fn host_is_not_shell_or_option_text() {
        for host in [
            "",
            "-oProxyCommand=bad",
            "redfish; id",
            "redfish$(id)",
            "redfish\nwhoami",
        ] {
            assert!(arguments(host, REMOTE_COMMAND).is_err(), "{host}");
        }
        assert_eq!(
            arguments("owner@redfish", REMOTE_COMMAND).unwrap().last(),
            Some(&REMOTE_COMMAND)
        );
    }

    #[test]
    fn stage_relay_runs_the_stage_bridge_with_the_same_hardening() {
        let args = arguments("owner@redfish", STAGE_COMMAND).unwrap();
        assert_eq!(args.last(), Some(&STAGE_COMMAND));
        assert!(args.contains(&"BatchMode=yes") && args.contains(&"StrictHostKeyChecking=yes"));
        assert!(STAGE_COMMAND.ends_with("weft\" stage-bridge"));
    }

    #[tokio::test]
    async fn multiple_requests_share_one_fixed_ssh_bridge() {
        let fixture = Fixture::new("cat");
        let program = fixture.program();
        let (client, bridge) = tokio::io::duplex(8192);
        let (input, mut output) = tokio::io::split(bridge);
        let task = tokio::spawn(async move {
            relay(
                "owner@redfish",
                REMOTE_COMMAND,
                &program,
                &mut BufReader::new(input),
                &mut output,
                Duration::from_secs(2),
            )
            .await
        });
        let (reader, mut writer) = tokio::io::split(client);
        let mut reader = BufReader::new(reader);
        for text in ["$(touch /tmp/never); `id`", "second request"] {
            let value = json!({"text":text});
            write_json(&mut writer, &value, Duration::from_secs(2), MAX_FRAME)
                .await
                .unwrap();
            assert_eq!(
                read_json(
                    &mut reader,
                    Some(Duration::from_secs(2)),
                    Duration::from_secs(2),
                    MAX_FRAME
                )
                .await
                .unwrap(),
                Some(value)
            );
        }
        writer.shutdown().await.unwrap();
        task.await.unwrap().unwrap();
        assert_eq!(
            fs::read_to_string(fixture.0.join("args")).unwrap(),
            arguments("owner@redfish", REMOTE_COMMAND)
                .unwrap()
                .join("\n")
                + "\n"
        );
        let pid: i32 = fs::read_to_string(fixture.0.join("pid"))
            .unwrap()
            .trim()
            .parse()
            .unwrap();
        assert_eq!(unsafe { libc::kill(pid, 0) }, -1);
    }

    #[tokio::test]
    async fn stalled_remote_is_killed_without_retry() {
        let fixture = Fixture::new("read line\nsleep 30");
        let program = fixture.program();
        let (mut client, bridge) = tokio::io::duplex(8192);
        let (input, mut output) = tokio::io::split(bridge);
        let task = tokio::spawn(async move {
            relay(
                "redfish",
                REMOTE_COMMAND,
                &program,
                &mut BufReader::new(input),
                &mut output,
                Duration::from_millis(100),
            )
            .await
        });
        write_json(
            &mut client,
            &json!({"op":"send"}),
            Duration::from_secs(1),
            MAX_FRAME,
        )
        .await
        .unwrap();
        let error = timeout(Duration::from_secs(2), task)
            .await
            .unwrap()
            .unwrap()
            .unwrap_err();
        assert_eq!(error.kind(), io::ErrorKind::TimedOut);
        let pid: i32 = fs::read_to_string(fixture.0.join("pid"))
            .unwrap()
            .trim()
            .parse()
            .unwrap();
        assert_eq!(unsafe { libc::kill(pid, 0) }, -1);
    }
    #[tokio::test]
    async fn lost_reply_reports_ambiguity_without_resending() {
        let fixture = Fixture::new("read line\nexit 0");
        let program = fixture.program();
        let (mut client, bridge) = tokio::io::duplex(8192);
        let (input, mut output) = tokio::io::split(bridge);
        let task = tokio::spawn(async move {
            relay(
                "redfish",
                REMOTE_COMMAND,
                &program,
                &mut BufReader::new(input),
                &mut output,
                Duration::from_secs(1),
            )
            .await
        });
        write_json(
            &mut client,
            &json!({"op":"send"}),
            Duration::from_secs(1),
            MAX_FRAME,
        )
        .await
        .unwrap();
        let error = timeout(Duration::from_secs(2), task)
            .await
            .unwrap()
            .unwrap()
            .unwrap_err();
        assert_eq!(error.kind(), io::ErrorKind::UnexpectedEof);
        assert!(
            error
                .to_string()
                .contains("operation outcome may be unknown")
        );
        assert_eq!(
            fs::read_to_string(fixture.0.join("starts")).unwrap(),
            "start\n"
        );
    }
}
