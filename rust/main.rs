mod database;
mod frame;
mod process;
mod socket;
mod ssh;
mod stdio;

use std::{io, time::Duration};

#[tokio::main(flavor = "current_thread")]
async fn main() {
    let args: Vec<String> = std::env::args().skip(1).collect();
    let result = match args.first().map(String::as_str) {
        Some("database") if args.len() == 2 => database::run(&args[1]).await,
        Some("serve") if args.len() == 4 => {
            match (args[2].parse::<usize>(), args[3].parse::<usize>()) {
                (Ok(clients), Ok(dispatch))
                    if clients > 0 && clients <= 256 && dispatch > 0 && dispatch <= clients =>
                {
                    socket::serve(&args[1], clients, dispatch).await
                }
                _ => Err(frame::invalid("Invalid transport concurrency")),
            }
        }
        Some("request" | "request-loop") if args.len() == 3 => match args[2].parse::<f64>() {
            Ok(seconds) if seconds.is_finite() && seconds > 0.0 && seconds <= 120.0 => {
                socket::client(
                    &args[1],
                    Duration::from_secs_f64(seconds),
                    args[0] == "request-loop",
                )
                .await
            }
            _ => Err(frame::invalid("Invalid transport deadline")),
        },
        Some("ssh") if args.len() == 2 || args.len() == 3 => {
            ssh::run(&args[1], args.get(2).map_or("ssh", String::as_str)).await
        }
        Some("stage-ssh") if args.len() == 2 || args.len() == 3 => {
            ssh::run_stage(&args[1], args.get(2).map_or("ssh", String::as_str)).await
        }
        Some("stdio") if args.get(1).map(String::as_str) == Some("--") && args.len() > 2 => {
            stdio::run(&args[2..]).await
        }
        Some("provider") if args.len() >= 3 => stdio::provider(&args[1..]).await,
        _ => Err(io::Error::other(
            "Usage: weft-transport serve SOCKET CLIENTS DISPATCH | request[-loop] SOCKET SECONDS | ssh HOST [PROGRAM] | stdio -- COMMAND...",
        )),
    };
    let code = match result {
        Ok(()) => 0,
        Err(error) => {
            eprintln!("weft-transport: {error}");
            1
        }
    };
    // Tokio's stdin thread can outlive a cancelled read on an idle terminal.
    std::process::exit(code);
}
