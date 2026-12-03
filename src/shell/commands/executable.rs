// Copyright 2018-2025 the Deno authors. MIT license.

use std::path::PathBuf;

use crate::ExecuteResult;
use crate::FutureExecuteResult;
use crate::ShellCommand;
use crate::ShellCommandContext;
use futures::FutureExt;

/// Command that resolves the command name and
/// executes it in a separate process.
pub struct ExecutableCommand {
  display_name: String,
  command_path: PathBuf,
}

impl ExecutableCommand {
  pub fn new(display_name: String, command_path: PathBuf) -> Self {
    Self {
      display_name,
      command_path,
    }
  }
}

impl ShellCommand for ExecutableCommand {
  fn execute(&self, context: ShellCommandContext) -> FutureExecuteResult {
    let display_name = self.display_name.clone();
    let command_name = self.command_path.clone();
    async move {
      // don't spawn if already aborted
      if let Some(exit_code) = context.state.kill_signal().aborted_code() {
        return ExecuteResult::from_exit_code(exit_code);
      }

      #[cfg(windows)]
      let command_name =
        prepare_windows_executable_path(command_name, context.state.cwd());

      let mut stderr = context.stderr;
      let mut sub_command = tokio::process::Command::new(&command_name);
      let child = sub_command
        .current_dir(context.state.cwd())
        .args(context.args)
        .env_clear()
        .envs(context.state.env_vars())
        .stdout(context.stdout.into_stdio())
        .stdin(context.stdin.into_stdio())
        .stderr(stderr.clone().into_stdio())
        .spawn();

      let mut child = match child {
        Ok(child) => child,
        Err(err) => {
          let _ = stderr.write_line(&format!(
            "Error launching '{}': {}",
            display_name, err
          ));
          return ExecuteResult::from_exit_code(1);
        }
      };

      context.state.track_child_process(&child);

      // avoid deadlock since this is holding onto the pipes
      drop(sub_command);

      loop {
        tokio::select! {
          result = child.wait() => match result {
            Ok(status) => {
              #[cfg(unix)]
              let exit_code = {
                use std::os::unix::process::ExitStatusExt;
                status.code().unwrap_or_else(|| {
                  // Process was terminated by a signal, return 128 + signal_number per POSIX
                  status.signal().map(|sig| 128 + sig).unwrap_or(1)
                })
              };
              #[cfg(not(unix))]
              let exit_code = status.code().unwrap_or(1);

              return ExecuteResult::Continue(
                exit_code,
                Vec::new(),
                Vec::new(),
              );
            }
            Err(err) => {
              let _ = stderr.write_line(&format!("{}", err));
              return ExecuteResult::from_exit_code(1);
            }
          },
          signal = context.state.kill_signal().wait_any() => {
            if let Some(_id) = child.id() {
              #[cfg(unix)]
              kill(_id as i32, signal);

              if cfg!(not(unix)) && signal.causes_abort() {
                let _ = child.start_kill();
                let status = child.wait().await.ok();
                return ExecuteResult::from_exit_code(
                  status.and_then(|s| s.code()).unwrap_or(signal.aborted_code()),
                );
              }
            }
          }
        }
      }
    }
    .boxed_local()
  }
}

#[cfg(unix)]
pub fn kill(pid: i32, signal: crate::SignalKind) -> Option<()> {
  use nix::sys::signal::Signal;
  use nix::sys::signal::kill as unix_kill;
  use nix::unistd::Pid;
  let signo: i32 = signal.into();
  let sig = Signal::try_from(signo).ok()?;
  unix_kill(Pid::from_raw(pid), Some(sig)).ok()?;
  Some(())
}

/// Prepares a Windows executable path for process creation without resolving
/// symlinks or junctions.
///
/// The Windows loader can reject native image paths of at least `MAX_PATH`
/// (260 UTF-16 code units) unless they carry an extended-length (`\\?\`)
/// prefix. Batch scripts are excluded because `cmd.exe` requires ordinary
/// paths.
#[cfg(windows)]
fn prepare_windows_executable_path(
  command_path: PathBuf,
  cwd: &std::path::Path,
) -> PathBuf {
  use std::ffi::OsString;
  use std::os::windows::ffi::OsStrExt;
  use std::os::windows::ffi::OsStringExt;
  use std::path::Component;
  use std::path::Prefix;

  let is_batch = command_path.extension().is_some_and(|ext| {
    ext.eq_ignore_ascii_case("cmd") || ext.eq_ignore_ascii_case("bat")
  });
  if is_batch {
    return command_path;
  }

  let resolved = if command_path.is_relative() {
    let mut components = command_path.components();
    match (components.next(), components.next()) {
      // Leave bare single-component names untouched for PATH lookup.
      (Some(Component::Normal(_)), None) | (None, _) => {
        return command_path;
      }
      // Resolve same-drive relative paths (e.g. `C:sub\app.exe`) against `cwd`
      // instead of the host process's per-drive working directory.
      (Some(Component::Prefix(prefix)), second)
        if !matches!(second, Some(Component::RootDir)) =>
      {
        match (prefix.kind(), cwd.components().next()) {
          (Prefix::Disk(drive), Some(Component::Prefix(cwd_prefix)))
            if matches!(
              cwd_prefix.kind(),
              Prefix::Disk(cwd_drive) | Prefix::VerbatimDisk(cwd_drive)
                if drive.eq_ignore_ascii_case(&cwd_drive)
            ) =>
          {
            let mut joined = cwd.to_path_buf();
            if let Some(comp) = second {
              joined.push(comp.as_os_str());
            }
            for comp in components {
              joined.push(comp.as_os_str());
            }
            joined
          }
          _ => command_path.clone(),
        }
      }
      _ => cwd.join(&command_path),
    }
  } else {
    command_path.clone()
  };

  let Ok(abs_path) = std::path::absolute(&resolved) else {
    return command_path;
  };

  if abs_path.as_os_str().encode_wide().count() < 260 {
    return command_path;
  }

  match abs_path.components().next() {
    Some(Component::Prefix(prefix)) => match prefix.kind() {
      Prefix::Verbatim(_)
      | Prefix::VerbatimDisk(_)
      | Prefix::VerbatimUNC(_, _)
      | Prefix::DeviceNS(_) => abs_path,
      Prefix::Disk(_) => {
        let mut prefixed = OsString::from(r"\\?\");
        prefixed.push(abs_path.as_os_str());
        PathBuf::from(prefixed)
      }
      Prefix::UNC(_, _) => {
        let wide: Vec<u16> = abs_path.as_os_str().encode_wide().collect();
        if wide.starts_with(&[b'\\' as u16, b'\\' as u16]) {
          let mut prefixed = OsString::from(r"\\?\UNC\");
          prefixed.push(OsString::from_wide(&wide[2..]));
          PathBuf::from(prefixed)
        } else {
          abs_path
        }
      }
    },
    _ => command_path,
  }
}

#[cfg(all(test, windows))]
mod tests {
  use std::os::windows::ffi::OsStrExt;
  use std::path::Path;
  use std::path::PathBuf;

  use super::prepare_windows_executable_path;

  fn make_disk_path_of_utf16_len(target_len: usize, ext: &str) -> PathBuf {
    let prefix = r"C:\d\";
    let suffix = format!(".{ext}");
    assert!(target_len > prefix.len() + suffix.len());
    let filler_len = target_len - prefix.len() - suffix.len();
    let path =
      PathBuf::from(format!("{prefix}{}{suffix}", "a".repeat(filler_len)));
    assert_eq!(path.as_os_str().encode_wide().count(), target_len);
    path
  }

  #[test]
  fn windows_long_path_boundary_259_vs_260() {
    let cwd = Path::new(r"C:\work");
    let short_path = make_disk_path_of_utf16_len(259, "exe");
    assert_eq!(
      prepare_windows_executable_path(short_path.clone(), cwd),
      short_path
    );

    let boundary_path = make_disk_path_of_utf16_len(260, "exe");
    assert_eq!(
      prepare_windows_executable_path(boundary_path.clone(), cwd),
      PathBuf::from(format!(r"\\?\{}", boundary_path.display()))
    );
  }

  #[test]
  fn windows_long_path_counts_utf16_surrogate_pairs() {
    let cwd = Path::new(r"C:\work");
    // Each `😀` is 1 char (4 UTF-8 bytes) but 2 UTF-16 code units.
    // `C:\` (3) + 127 * 2 (254) + `.exe` (4) = 261 UTF-16 units (< 260 chars).
    let path = PathBuf::from(format!(r"C:\{}.exe", "😀".repeat(127)));
    assert!(path.to_str().unwrap().chars().count() < 260);
    assert_eq!(path.as_os_str().encode_wide().count(), 261);
    assert_eq!(
      prepare_windows_executable_path(path.clone(), cwd),
      PathBuf::from(format!(r"\\?\{}", path.display()))
    );
  }

  #[test]
  fn windows_long_path_skips_batch_scripts_case_insensitively() {
    let cwd = Path::new(r"C:\work");
    for ext in ["cmd", "bat", "CMD", "BAT"] {
      let path = make_disk_path_of_utf16_len(270, ext);
      assert_eq!(
        prepare_windows_executable_path(path.clone(), cwd),
        path,
        "batch extension .{ext} must not be prefixed"
      );
    }
  }

  #[test]
  fn windows_long_path_preserves_verbatim_and_device_prefixes() {
    let cwd = Path::new(r"C:\work");
    let verbatim = PathBuf::from(format!(r"\\?\C:\{}.exe", "a".repeat(265)));
    assert_eq!(
      prepare_windows_executable_path(verbatim.clone(), cwd),
      verbatim
    );

    let device = PathBuf::from(format!(r"\\.\C:\{}.exe", "a".repeat(265)));
    assert_eq!(prepare_windows_executable_path(device.clone(), cwd), device);
  }

  #[test]
  fn windows_long_path_prefixes_unc_paths() {
    let cwd = Path::new(r"C:\work");
    let unc = PathBuf::from(format!(r"\\server\share\{}.exe", "a".repeat(260)));
    assert_eq!(
      prepare_windows_executable_path(unc, cwd),
      PathBuf::from(format!(r"\\?\UNC\server\share\{}.exe", "a".repeat(260)))
    );
  }

  #[test]
  fn windows_long_path_resolves_relative_against_shell_cwd() {
    let cwd = PathBuf::from(format!(r"C:\{}", "d".repeat(240)));
    let rel = PathBuf::from(r"sub\nested\tool.exe");
    assert_eq!(
      prepare_windows_executable_path(rel, &cwd),
      PathBuf::from(format!(r"\\?\{}\sub\nested\tool.exe", cwd.display()))
    );

    // Same-drive drive-relative path resolves against shell `cwd`.
    let drive_rel = PathBuf::from(r"C:sub\nested\tool.exe");
    assert_eq!(
      prepare_windows_executable_path(drive_rel, &cwd),
      PathBuf::from(format!(r"\\?\{}\sub\nested\tool.exe", cwd.display()))
    );

    // Bare single-component command stays untouched for PATH lookup.
    let bare = PathBuf::from("python.exe");
    assert_eq!(prepare_windows_executable_path(bare.clone(), &cwd), bare);
  }

  #[test]
  fn windows_long_path_normalizes_slashes_and_dot_segments() {
    let cwd = Path::new(r"C:\work");
    let raw = PathBuf::from(format!("C:/dir/sub/../{}.exe", "a".repeat(260)));
    assert_eq!(
      prepare_windows_executable_path(raw, cwd),
      PathBuf::from(format!(r"\\?\C:\dir\{}.exe", "a".repeat(260)))
    );
  }
}
