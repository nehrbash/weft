use std::{io, os::unix::process::CommandExt};
use tokio::process::Command;

pub fn configure_owned(command: &mut Command) {
    let owner = unsafe { libc::getpid() };
    command.as_std_mut().process_group(0);
    unsafe {
        command.as_std_mut().pre_exec(move || {
            if libc::prctl(libc::PR_SET_PDEATHSIG, libc::SIGKILL) != 0 {
                return Err(io::Error::last_os_error());
            }
            // The owner can die between fork and installing the death signal.
            if libc::getppid() != owner {
                return Err(io::Error::from_raw_os_error(libc::ESRCH));
            }
            Ok(())
        });
    }
}
