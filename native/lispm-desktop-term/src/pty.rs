// A pseudoterminal for alacritty's event loop that leaves signals alone.
//
// Copyright (C) 2026  Ryan.K
// SPDX-License-Identifier: AGPL-3.0-or-later
//
// On Unix, alacritty_terminal's own PTY learns of its child's exit through a
// SIGCHLD handler, and so does Emacs, each handler calling the one installed
// before it: once both are in one process they call each other until the stack
// overflows.  This PTY installs no handler.  A thread of its own waits for
// the child with waitpid(), reaps it, and pokes a socket the event loop
// polls, as alacritty's SIGCHLD pipe would.
//
// On Windows, this PTY uses the native ConPTY API (CreatePseudoConsole,
// ResizePseudoConsole, ClosePseudoConsole) with anonymous pipes and IOCP
// completion packets posted to alacritty's Poller.
//
// What the program writes is shown to a watcher as it is read, before
// alacritty parses it, for what alacritty ignores.

use std::process::ExitStatus;
use std::sync::{Condvar, Mutex};
use std::time::Duration;

/// The child's exit status, once it exited, and a way to wait for it.
#[derive(Default)]
pub struct Exit {
    status: Mutex<Option<ExitStatus>>,
    known: Condvar,
}

impl Exit {
    /// Wait for the child's exit status, at most TIMEOUT.
    pub fn wait(&self, timeout: Duration) -> Option<ExitStatus> {
        let guard = self.status.lock().ok()?;
        let (guard, _) = self.known.wait_timeout_while(guard, timeout, |s| s.is_none()).ok()?;
        *guard
    }
}

/// Shown each read of what the program wrote.
pub type Watch = Box<dyn FnMut(&[u8]) + Send>;

#[cfg(unix)]
mod unix_pty {
    use std::fs::File;
    use std::io::{self, Read, Write};
    use std::os::fd::{AsRawFd, FromRawFd, OwnedFd, RawFd};
    use std::os::unix::net::UnixStream;
    use std::os::unix::process::{CommandExt, ExitStatusExt};
    use std::path::Path;
    use std::process::{Command, ExitStatus, Stdio};
    use std::sync::Arc;

    use alacritty_terminal::event::{OnResize, WindowSize};
    use alacritty_terminal::tty::{ChildEvent, EventedPty, EventedReadWrite};
    use polling::{Event, PollMode, Poller};

    use super::{Exit, Watch};

    // The keys alacritty's event loop tells its PTY's events by, crate-private
    // there: the PTY's output, and its child's events.  Cargo.toml pins the
    // version they were read from.
    const READ_WRITE_KEY: usize = 0;
    const CHILD_EVENT_KEY: usize = 1;

    /// The PTY's master as alacritty reads it.
    pub struct Output {
        file: File,
        watch: Watch,
    }

    impl Read for Output {
        fn read(&mut self, buf: &mut [u8]) -> io::Result<usize> {
            let read = self.file.read(buf)?;
            (self.watch)(&buf[..read]);
            Ok(read)
        }
    }

    pub struct Pty {
        output: Output,
        child_events: UnixStream,
        exit: Arc<Exit>,
        pid: i32,
    }

    fn winsize(size: WindowSize) -> libc::winsize {
        libc::winsize {
            ws_row: size.num_lines,
            ws_col: size.num_cols,
            ws_xpixel: size.num_cols * size.cell_width,
            ws_ypixel: size.num_lines * size.cell_height,
        }
    }

    fn check(result: libc::c_int) -> io::Result<libc::c_int> {
        if result == -1 { Err(io::Error::last_os_error()) } else { Ok(result) }
    }

    impl Pty {
        /// Run PROGRAM with ARGS in DIRECTORY with exactly ENVIRONMENT, pairs of
        /// name and value, on a new pseudoterminal of SIZE.  WATCH is shown what
        /// the program writes, as it is read.
        pub fn spawn(
            program: &str,
            args: &[String],
            directory: &Path,
            environment: &[(String, String)],
            size: WindowSize,
            watch: Watch,
        ) -> io::Result<Pty> {
            let (mut master, mut slave): (RawFd, RawFd) = (-1, -1);
            let mut ws = winsize(size);
            check(unsafe {
                libc::openpty(&mut master, &mut slave, std::ptr::null_mut(), std::ptr::null_mut(), &mut ws)
            })?;
            let master = unsafe { OwnedFd::from_raw_fd(master) };
            let slave = unsafe { OwnedFd::from_raw_fd(slave) };

            // Input is UTF-8, so erasing removes a whole character (where termios supports IUTF8).
            #[cfg(any(target_os = "macos", target_os = "linux"))]
            unsafe {
                let mut termios: libc::termios = std::mem::zeroed();
                if libc::tcgetattr(master.as_raw_fd(), &mut termios) == 0 {
                    termios.c_iflag |= libc::IUTF8;
                    libc::tcsetattr(master.as_raw_fd(), libc::TCSANOW, &termios);
                }
            }

            let mut command = Command::new(program);
            command
                .args(args)
                .current_dir(directory)
                .env_clear()
                .envs(environment.iter().map(|(k, v)| (k, v)))
                .stdin(Stdio::from(slave.try_clone()?))
                .stdout(Stdio::from(slave.try_clone()?))
                .stderr(Stdio::from(slave.try_clone()?));
            let (master_fd, slave_fd) = (master.as_raw_fd(), slave.as_raw_fd());
            unsafe {
                command.pre_exec(move || {
                    // A session of its own, the PTY its controlling terminal.
                    check(libc::setsid())?;
                    check(libc::ioctl(slave_fd, libc::TIOCSCTTY as _, 0))?;
                    libc::close(slave_fd);
                    libc::close(master_fd);
                    // Emacs's signal handling is not the program's.
                    for signal in [
                        libc::SIGCHLD, libc::SIGHUP, libc::SIGINT, libc::SIGQUIT, libc::SIGTERM,
                        libc::SIGALRM, libc::SIGPIPE, libc::SIGTSTP, libc::SIGTTIN, libc::SIGTTOU,
                    ] {
                        libc::signal(signal, libc::SIG_DFL);
                    }
                    let mut mask: libc::sigset_t = std::mem::zeroed();
                    libc::sigemptyset(&mut mask);
                    libc::sigprocmask(libc::SIG_SETMASK, &mask, std::ptr::null_mut());
                    Ok(())
                });
            }
            let child = command.spawn()?;
            drop(slave);
            let pid = child.id() as i32;
            // The child is reaped by the waiter below, never by `Child'.
            std::mem::forget(child);

            unsafe {
                let flags = libc::fcntl(master.as_raw_fd(), libc::F_GETFL);
                libc::fcntl(master.as_raw_fd(), libc::F_SETFL, flags | libc::O_NONBLOCK);
            }

            let (child_events, mut poke) = UnixStream::pair()?;
            child_events.set_nonblocking(true)?;
            // A killed terminal drops the PTY, and its end of the socket, before
            // the program it hung up exits, and a write to a socket whose reader
            // is gone raises SIGPIPE.  Interactive Emacs ignores SIGPIPE, but
            // batch Emacs leaves it as it found it, fatal, and the poke would
            // end Emacs.  So the waiter holds the reading end open itself until
            // it poked.
            let reader = child_events.try_clone()?;
            let exit = Arc::new(Exit::default());
            let waiter_exit = exit.clone();
            std::thread::Builder::new().name(format!("lispm-desktop-term wait {pid}")).spawn(move || {
                let mut status: libc::c_int = 0;
                loop {
                    let reaped = unsafe { libc::waitpid(pid, &mut status, 0) };
                    if reaped == pid {
                        break;
                    }
                    if reaped == -1 && io::Error::last_os_error().kind() != io::ErrorKind::Interrupted {
                        status = 0;
                        break;
                    }
                }
                if let Ok(mut slot) = waiter_exit.status.lock() {
                    *slot = Some(ExitStatus::from_raw(status));
                }
                waiter_exit.known.notify_all();
                let _ = poke.write_all(&[1]);
                drop(reader);
            })?;

            Ok(Pty { output: Output { file: File::from(master), watch }, child_events, exit, pid })
        }

        pub fn pid(&self) -> u32 {
            self.pid as u32
        }

        pub fn exit(&self) -> Arc<Exit> {
            self.exit.clone()
        }
    }

    impl Drop for Pty {
        fn drop(&mut self) {
            // Hang the program up; the waiter reaps it.
            unsafe {
                libc::kill(self.pid, libc::SIGHUP);
            }
        }
    }

    impl EventedReadWrite for Pty {
        type Reader = Output;
        type Writer = File;

        unsafe fn register(&mut self, poll: &Arc<Poller>, mut interest: Event, mode: PollMode) -> io::Result<()> {
            interest.key = READ_WRITE_KEY;
            unsafe {
                poll.add_with_mode(&self.output.file, interest, mode)?;
                poll.add_with_mode(&self.child_events, Event::readable(CHILD_EVENT_KEY), PollMode::Level)
            }
        }

        fn reregister(&mut self, poll: &Arc<Poller>, mut interest: Event, mode: PollMode) -> io::Result<()> {
            interest.key = READ_WRITE_KEY;
            poll.modify_with_mode(&self.output.file, interest, mode)?;
            poll.modify_with_mode(&self.child_events, Event::readable(CHILD_EVENT_KEY), PollMode::Level)
        }

        fn deregister(&mut self, poll: &Arc<Poller>) -> io::Result<()> {
            poll.delete(&self.output.file)?;
            poll.delete(&self.child_events)
        }

        fn reader(&mut self) -> &mut Output {
            &mut self.output
        }

        fn writer(&mut self) -> &mut File {
            &mut self.output.file
        }
    }

    impl EventedPty for Pty {
        fn next_child_event(&mut self) -> Option<ChildEvent> {
            let mut byte = [0u8; 1];
            match self.child_events.read(&mut byte) {
                Ok(1) => {
                    let status = self.exit.status.lock().ok().and_then(|s| *s);
                    Some(ChildEvent::Exited(status))
                }
                _ => None,
            }
        }
    }

    impl OnResize for Pty {
        fn on_resize(&mut self, size: WindowSize) {
            // A failed resize leaves the old size; it never ends Emacs.
            let ws = winsize(size);
            unsafe {
                libc::ioctl(self.output.file.as_raw_fd(), libc::TIOCSWINSZ, &ws as *const _);
            }
        }
    }

    #[cfg(test)]
    mod tests {
        use super::*;
        use std::time::Duration;

        #[test]
        fn dropping_a_running_program_raises_no_sigpipe() {
            // Test binaries ignore SIGPIPE, batch Emacs does not: a SIGPIPE
            // ends this test binary as it would end Emacs.
            let before = unsafe { libc::signal(libc::SIGPIPE, libc::SIG_DFL) };
            let size = WindowSize { num_lines: 24, num_cols: 80, cell_width: 1, cell_height: 1 };
            let args = ["-c".to_string(), "exec sleep 30".to_string()];
            let environment = [("PATH".to_string(), std::env::var("PATH").unwrap_or_default())];
            let pty = Pty::spawn("/bin/sh", &args, Path::new("/"), &environment, size, Box::new(|_| {}))
                .expect("spawn");
            let exit = pty.exit();
            drop(pty);
            let status = exit.wait(Duration::from_secs(5));
            // The waiter pokes as soon as it knows the exit status.
            std::thread::sleep(Duration::from_millis(200));
            unsafe { libc::signal(libc::SIGPIPE, before) };
            assert_eq!(status.and_then(|s| s.signal()), Some(libc::SIGHUP));
        }
    }
}

#[cfg(unix)]
pub use unix_pty::Pty;

#[cfg(windows)]
mod windows_pty {
    use std::collections::VecDeque;
    use std::ffi::OsStr;
    use std::io::{self, Read, Write};
    use std::iter::once;
    use std::mem::{size_of, zeroed};
    use std::os::windows::ffi::OsStrExt;
    use std::os::windows::process::ExitStatusExt;
    use std::path::Path;
    use std::process::ExitStatus;
    use std::ptr::{null, null_mut};
    use std::sync::atomic::{AtomicBool, Ordering};
    use std::sync::{Arc, Mutex};

    use alacritty_terminal::event::{OnResize, WindowSize};
    use alacritty_terminal::tty::windows::{PTY_CHILD_EVENT_TOKEN, PTY_READ_WRITE_TOKEN};
    use alacritty_terminal::tty::{ChildEvent, EventedPty, EventedReadWrite};
    use polling::os::iocp::{CompletionPacket, PollerIocpExt};
    use polling::{Event, PollMode, Poller};
    use windows_sys::Win32::Foundation::{
        CloseHandle, DuplicateHandle, DUPLICATE_SAME_ACCESS, HANDLE, INVALID_HANDLE_VALUE, S_OK,
    };
    use windows_sys::Win32::Security::SECURITY_ATTRIBUTES;
    use windows_sys::Win32::Storage::FileSystem::{ReadFile, WriteFile};
    use windows_sys::Win32::System::Console::{
        ClosePseudoConsole, CreatePseudoConsole, ResizePseudoConsole, COORD, HPCON,
    };
    use windows_sys::Win32::System::Pipes::CreatePipe;
    use windows_sys::Win32::System::Threading::{
        CreateProcessW, DeleteProcThreadAttributeList, GetCurrentProcess, GetExitCodeProcess,
        InitializeProcThreadAttributeList, TerminateProcess, UpdateProcThreadAttribute,
        WaitForSingleObject, CREATE_UNICODE_ENVIRONMENT, EXTENDED_STARTUPINFO_PRESENT, INFINITE,
        LPPROC_THREAD_ATTRIBUTE_LIST, PROCESS_INFORMATION, PROC_THREAD_ATTRIBUTE_PSEUDOCONSOLE,
        STARTF_USESTDHANDLES, STARTUPINFOEXW,
    };

    use super::{Exit, Watch};

    struct SendHandle(HANDLE);
    unsafe impl Send for SendHandle {}

    impl Drop for SendHandle {
        fn drop(&mut self) {
            if !self.0.is_null() && self.0 != INVALID_HANDLE_VALUE {
                unsafe {
                    CloseHandle(self.0);
                }
            }
        }
    }

    struct ConptyHandle(HPCON);
    unsafe impl Send for ConptyHandle {}

    impl Drop for ConptyHandle {
        fn drop(&mut self) {
            if self.0 != 0 {
                unsafe {
                    ClosePseudoConsole(self.0);
                }
            }
        }
    }

    struct ReadBuffer {
        bytes: VecDeque<u8>,
        eof: bool,
    }

    /// Buffered ConPTY reader drained by alacritty's event loop.
    pub struct Output {
        buffer: Arc<Mutex<ReadBuffer>>,
        poller: Arc<Mutex<Option<Arc<Poller>>>>,
        watch: Watch,
    }

    impl Read for Output {
        fn read(&mut self, dst: &mut [u8]) -> io::Result<usize> {
            let mut guard = self.buffer.lock().map_err(|_| io::Error::other("buffer lock poisoned"))?;
            if guard.bytes.is_empty() {
                if guard.eof {
                    return Ok(0);
                }
                return Err(io::Error::from(io::ErrorKind::WouldBlock));
            }
            let count = dst.len().min(guard.bytes.len());
            for slot in &mut dst[..count] {
                if let Some(byte) = guard.bytes.pop_front() {
                    *slot = byte;
                }
            }
            let has_more = !guard.bytes.is_empty();
            drop(guard);
            (self.watch)(&dst[..count]);
            if has_more {
                if let Ok(slot) = self.poller.lock() {
                    if let Some(poller) = slot.as_ref() {
                        let _ = poller.post(CompletionPacket::new(Event::readable(PTY_READ_WRITE_TOKEN)));
                    }
                }
            }
            Ok(count)
        }
    }

    /// Synchronous ConPTY input pipe writer.
    pub struct Input {
        handle: SendHandle,
    }

    impl Write for Input {
        fn write(&mut self, buf: &[u8]) -> io::Result<usize> {
            if buf.is_empty() {
                return Ok(0);
            }
            let mut written: u32 = 0;
            let len = buf.len().min(u32::MAX as usize) as u32;
            let ok = unsafe { WriteFile(self.handle.0, buf.as_ptr(), len, &mut written, null_mut()) };
            if ok == 0 {
                Err(io::Error::last_os_error())
            } else {
                Ok(written as usize)
            }
        }

        fn flush(&mut self) -> io::Result<()> {
            Ok(())
        }
    }

    pub struct Pty {
        // Drop order: terminate process and close ConPTY before closing pipes.
        process: SendHandle,
        hpc: ConptyHandle,
        output: Output,
        input: Input,
        poller: Arc<Mutex<Option<Arc<Poller>>>>,
        child_exited: Arc<AtomicBool>,
        child_reported: bool,
        exit: Arc<Exit>,
        pid: u32,
    }

    fn to_wide(value: &OsStr) -> Vec<u16> {
        value.encode_wide().chain(once(0)).collect()
    }

    fn push_escaped_arg(cmd: &mut String, arg: &str) {
        let quote = arg.is_empty() || arg.bytes().any(|b| b == b' ' || b == b'\t');
        if quote {
            cmd.push('"');
        }
        let mut backslashes = 0usize;
        for ch in arg.chars() {
            if ch == '\\' {
                backslashes += 1;
            } else {
                if ch == '"' {
                    for _ in 0..=backslashes {
                        cmd.push('\\');
                    }
                }
                backslashes = 0;
            }
            cmd.push(ch);
        }
        if quote {
            for _ in 0..backslashes {
                cmd.push('\\');
            }
            cmd.push('"');
        }
    }

    fn build_cmdline(program: &str, args: &[String]) -> Vec<u16> {
        let mut cmd = String::new();
        push_escaped_arg(&mut cmd, program);
        for arg in args {
            cmd.push(' ');
            push_escaped_arg(&mut cmd, arg);
        }
        to_wide(OsStr::new(&cmd))
    }

    fn build_environment(environment: &[(String, String)]) -> Vec<u16> {
        let mut block = Vec::new();
        for (key, value) in environment {
            block.extend(OsStr::new(key).encode_wide());
            block.push(b'=' as u16);
            block.extend(OsStr::new(value).encode_wide());
            block.push(0);
        }
        if block.is_empty() {
            block.push(0);
        }
        block.push(0);
        block
    }

    fn coord(size: WindowSize) -> COORD {
        COORD {
            X: size.num_cols.clamp(1, i16::MAX as u16) as i16,
            Y: size.num_lines.clamp(1, i16::MAX as u16) as i16,
        }
    }

    fn create_pipe() -> io::Result<(SendHandle, SendHandle)> {
        let mut read_handle: HANDLE = null_mut();
        let mut write_handle: HANDLE = null_mut();
        let sa = SECURITY_ATTRIBUTES {
            nLength: size_of::<SECURITY_ATTRIBUTES>() as u32,
            lpSecurityDescriptor: null_mut(),
            bInheritHandle: 0,
        };
        let ok = unsafe { CreatePipe(&mut read_handle, &mut write_handle, &sa, 0) };
        if ok == 0 {
            Err(io::Error::last_os_error())
        } else {
            Ok((SendHandle(read_handle), SendHandle(write_handle)))
        }
    }

    impl Pty {
        /// Run PROGRAM with ARGS in DIRECTORY with ENVIRONMENT on a Windows ConPTY.
        pub fn spawn(
            program: &str,
            args: &[String],
            directory: &Path,
            environment: &[(String, String)],
            size: WindowSize,
            watch: Watch,
        ) -> io::Result<Pty> {
            let (conin_read, conin_write) = create_pipe()?;
            let (conout_read, conout_write) = create_pipe()?;

            let mut hpc: HPCON = 0;
            let hr = unsafe { CreatePseudoConsole(coord(size), conin_read.0, conout_write.0, 0, &mut hpc) };
            if hr != S_OK {
                return Err(io::Error::from_raw_os_error(hr));
            }
            let hpc = ConptyHandle(hpc);
            // ConPTY duplicates the pipe ends it needs; close our copies of the PTY-side ends.
            drop(conin_read);
            drop(conout_write);

            let mut attr_size: usize = 0;
            unsafe {
                InitializeProcThreadAttributeList(null_mut(), 1, 0, &mut attr_size);
            }
            let mut attr_buf = vec![0u8; attr_size];
            let attr_list = attr_buf.as_mut_ptr() as LPPROC_THREAD_ATTRIBUTE_LIST;
            if unsafe { InitializeProcThreadAttributeList(attr_list, 1, 0, &mut attr_size) } == 0 {
                return Err(io::Error::last_os_error());
            }

            let mut startup: STARTUPINFOEXW = unsafe { zeroed() };
            startup.StartupInfo.cb = size_of::<STARTUPINFOEXW>() as u32;
            startup.StartupInfo.dwFlags = STARTF_USESTDHANDLES;
            startup.lpAttributeList = attr_list;

            let update_ok = unsafe {
                UpdateProcThreadAttribute(
                    attr_list,
                    0,
                    PROC_THREAD_ATTRIBUTE_PSEUDOCONSOLE as usize,
                    hpc.0 as *const _,
                    size_of::<HPCON>(),
                    null_mut(),
                    null_mut(),
                )
            };
            if update_ok == 0 {
                unsafe { DeleteProcThreadAttributeList(attr_list) };
                return Err(io::Error::last_os_error());
            }

            let mut cmdline = build_cmdline(program, args);
            let mut env_block = build_environment(environment);
            let cwd = to_wide(directory.as_os_str());
            let mut proc_info: PROCESS_INFORMATION = unsafe { zeroed() };

            let created = unsafe {
                CreateProcessW(
                    null(),
                    cmdline.as_mut_ptr(),
                    null(),
                    null(),
                    0,
                    EXTENDED_STARTUPINFO_PRESENT | CREATE_UNICODE_ENVIRONMENT,
                    env_block.as_mut_ptr() as *const _,
                    cwd.as_ptr(),
                    &startup.StartupInfo,
                    &mut proc_info,
                )
            };
            unsafe { DeleteProcThreadAttributeList(attr_list) };
            if created == 0 {
                return Err(io::Error::last_os_error());
            }

            if !proc_info.hThread.is_null() {
                unsafe { CloseHandle(proc_info.hThread) };
            }
            let process = SendHandle(proc_info.hProcess);
            let pid = proc_info.dwProcessId;

            let mut wait_handle: HANDLE = null_mut();
            let dup_ok = unsafe {
                let current = GetCurrentProcess();
                DuplicateHandle(
                    current,
                    process.0,
                    current,
                    &mut wait_handle,
                    0,
                    0,
                    DUPLICATE_SAME_ACCESS,
                )
            };
            if dup_ok == 0 {
                return Err(io::Error::last_os_error());
            }
            let wait_process = SendHandle(wait_handle);

            let poller: Arc<Mutex<Option<Arc<Poller>>>> = Arc::new(Mutex::new(None));
            let buffer = Arc::new(Mutex::new(ReadBuffer { bytes: VecDeque::new(), eof: false }));

            let reader_buf = buffer.clone();
            let reader_poller = poller.clone();
            std::thread::Builder::new().name(format!("lispm-desktop-term read {pid}")).spawn(move || {
                let _handle = conout_read;
                let mut chunk = [0u8; 4096];
                loop {
                    let mut read_bytes: u32 = 0;
                    let ok = unsafe {
                        ReadFile(
                            _handle.0,
                            chunk.as_mut_ptr(),
                            chunk.len() as u32,
                            &mut read_bytes,
                            null_mut(),
                        )
                    };
                    if ok == 0 || read_bytes == 0 {
                        if let Ok(mut guard) = reader_buf.lock() {
                            guard.eof = true;
                        }
                        if let Ok(slot) = reader_poller.lock() {
                            if let Some(p) = slot.as_ref() {
                                let _ = p.post(CompletionPacket::new(Event::readable(PTY_READ_WRITE_TOKEN)));
                            }
                        }
                        break;
                    }
                    if let Ok(mut guard) = reader_buf.lock() {
                        guard.bytes.extend(&chunk[..read_bytes as usize]);
                    }
                    if let Ok(slot) = reader_poller.lock() {
                        if let Some(p) = slot.as_ref() {
                            let _ = p.post(CompletionPacket::new(Event::readable(PTY_READ_WRITE_TOKEN)));
                        }
                    }
                }
            })?;

            let exit = Arc::new(Exit::default());
            let waiter_exit = exit.clone();
            let child_exited = Arc::new(AtomicBool::new(false));
            let waiter_flag = child_exited.clone();
            let waiter_poller = poller.clone();
            std::thread::Builder::new().name(format!("lispm-desktop-term wait {pid}")).spawn(move || {
                let _proc = wait_process;
                unsafe {
                    WaitForSingleObject(_proc.0, INFINITE);
                }
                let mut code: u32 = 0;
                unsafe {
                    GetExitCodeProcess(_proc.0, &mut code);
                }
                if let Ok(mut slot) = waiter_exit.status.lock() {
                    *slot = Some(ExitStatus::from_raw(code));
                }
                waiter_exit.known.notify_all();
                waiter_flag.store(true, Ordering::Release);
                if let Ok(slot) = waiter_poller.lock() {
                    if let Some(p) = slot.as_ref() {
                        let _ = p.post(CompletionPacket::new(Event::readable(PTY_CHILD_EVENT_TOKEN)));
                    }
                }
            })?;

            Ok(Pty {
                process,
                hpc,
                output: Output { buffer, poller: poller.clone(), watch },
                input: Input { handle: conin_write },
                poller,
                child_exited,
                child_reported: false,
                exit,
                pid,
            })
        }

        pub fn pid(&self) -> u32 {
            self.pid
        }

        pub fn exit(&self) -> Arc<Exit> {
            self.exit.clone()
        }
    }

    impl Drop for Pty {
        fn drop(&mut self) {
            unsafe {
                TerminateProcess(self.process.0, 1);
            }
        }
    }

    impl EventedReadWrite for Pty {
        type Reader = Output;
        type Writer = Input;

        unsafe fn register(&mut self, poll: &Arc<Poller>, interest: Event, _mode: PollMode) -> io::Result<()> {
            if let Ok(mut slot) = self.poller.lock() {
                *slot = Some(poll.clone());
            }
            if interest.writable {
                let _ = poll.post(CompletionPacket::new(Event::writable(PTY_READ_WRITE_TOKEN)));
            }
            let has_output = self.output.buffer.lock().map(|b| !b.bytes.is_empty() || b.eof).unwrap_or(false);
            if interest.readable && has_output {
                let _ = poll.post(CompletionPacket::new(Event::readable(PTY_READ_WRITE_TOKEN)));
            }
            if self.child_exited.load(Ordering::Acquire) && !self.child_reported {
                let _ = poll.post(CompletionPacket::new(Event::readable(PTY_CHILD_EVENT_TOKEN)));
            }
            Ok(())
        }

        fn reregister(&mut self, poll: &Arc<Poller>, interest: Event, mode: PollMode) -> io::Result<()> {
            unsafe { self.register(poll, interest, mode) }
        }

        fn deregister(&mut self, _poll: &Arc<Poller>) -> io::Result<()> {
            if let Ok(mut slot) = self.poller.lock() {
                *slot = None;
            }
            Ok(())
        }

        fn reader(&mut self) -> &mut Output {
            &mut self.output
        }

        fn writer(&mut self) -> &mut Input {
            &mut self.input
        }
    }

    impl EventedPty for Pty {
        fn next_child_event(&mut self) -> Option<ChildEvent> {
            if self.child_exited.load(Ordering::Acquire) && !self.child_reported {
                self.child_reported = true;
                let status = self.exit.status.lock().ok().and_then(|s| *s);
                Some(ChildEvent::Exited(status))
            } else {
                None
            }
        }
    }

    impl OnResize for Pty {
        fn on_resize(&mut self, size: WindowSize) {
            unsafe {
                let _ = ResizePseudoConsole(self.hpc.0, coord(size));
            }
        }
    }
}

#[cfg(windows)]
pub use windows_pty::Pty;
