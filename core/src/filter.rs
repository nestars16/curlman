use anyhow::{Context, Result, ensure};
use std::{
    io::{Read, Seek, Write},
    path::Path,
    process::Command,
    sync::atomic::{AtomicBool, Ordering},
    time::{Duration, Instant},
};
pub fn run(args: &[String], body: &[u8], root: &Path, cancel: &AtomicBool) -> Result<Vec<u8>> {
    invoke(args, Some(body), root, cancel)
}
pub fn check(args: &[String]) -> Result<()> {
    invoke(args, None, Path::new("."), &AtomicBool::new(false))?;
    Ok(())
}
fn invoke(
    args: &[String],
    body: Option<&[u8]>,
    root: &Path,
    cancel: &AtomicBool,
) -> Result<Vec<u8>> {
    let bin = format!("jq{}", std::env::consts::EXE_SUFFIX);
    let sidecar = std::env::current_exe()?.with_file_name(&bin);
    let path = if sidecar.is_file() {
        sidecar
    } else {
        std::env::split_paths(&std::env::var_os("PATH").unwrap_or_default())
            .filter(|p| p.is_absolute())
            .map(|p| p.join(&bin))
            .find(|p| p.is_file())
            .context("install jq or place jq beside curlman")?
    };
    let mut cmd = Command::new(path);
    cmd.env_clear();
    let empty = tempfile::tempdir()?;
    cmd.current_dir(root).arg("-L").arg(empty.path());
    let mut i = 0;
    while i + 1 < args.len() {
        let flag = &args[i];
        ensure!(
            matches!(
                flag.as_str(),
                "--raw-output"
                    | "--raw-output0"
                    | "--compact-output"
                    | "--slurp"
                    | "--raw-input"
                    | "--sort-keys"
                    | "--null-input"
                    | "--exit-status"
                    | "--join-output"
                    | "--ascii-output"
                    | "--monochrome-output"
                    | "--tab"
                    | "--stream"
                    | "--unbuffered"
                    | "--arg"
                    | "--argjson"
                    | "--indent"
            ) || flag
                .strip_prefix('-')
                .is_some_and(|s| !s.is_empty() && s.chars().all(|c| "crRsSnejMa".contains(c))),
            "unsupported jq argument {flag}"
        );
        let count = match flag.as_str() {
            "--arg" | "--argjson" => 3,
            "--indent" => 2,
            _ => 1,
        };
        ensure!(i + count < args.len(), "missing jq option value or filter");
        // For validation jq compiles the program against empty input. Skip switches
        // that synthesize input or return nonzero when the stream is empty.
        if body.is_some() || count > 1 {
            cmd.args(&args[i..i + count]);
        }
        i += count;
    }
    ensure!(i + 1 == args.len(), "expected one quoted jq filter");
    let expr = &args[i];
    ensure!(
        !expr
            .split(|c: char| !c.is_alphanumeric())
            .any(|x| matches!(x, "include" | "import")),
        "jq module loading disabled"
    );
    ensure!(
        !expr.starts_with('-') || expr.parse::<f64>().is_ok(),
        "unexpected jq option"
    );
    let mut file = tempfile::tempfile()?;
    file.write_all(body.unwrap_or_default())?;
    file.rewind()?;
    // Keep the child free to write while polling for cancellation.
    let mut output = tempfile::tempfile()?;
    let mut errors = tempfile::tempfile()?;
    let mut child = cmd
        .arg(format!(" {expr}"))
        .stdin(file)
        .stdout(output.try_clone()?)
        .stderr(errors.try_clone()?)
        .spawn()
        .context("start jq")?;
    let start = Instant::now();
    let status = loop {
        if let Some(status) = child.try_wait()? {
            break status;
        }
        if cancel.load(Ordering::Relaxed)
            || start.elapsed() > Duration::from_secs(60)
            || output.metadata()?.len() > 64 * 1024 * 1024
            || errors.metadata()?.len() > 1024 * 1024
        {
            let _ = child.kill();
            let _ = child.wait();
            anyhow::bail!("jq cancelled or exceeded time/output limit")
        }
        std::thread::sleep(Duration::from_millis(10));
    };
    if !status.success() {
        errors.rewind()?;
        let mut error = String::new();
        errors.take(65536).read_to_string(&mut error)?;
        anyhow::bail!("jq {status} {error}")
    }
    ensure!(
        output.metadata()?.len() <= 64 * 1024 * 1024,
        "jq output exceeds 64 MiB"
    );
    output.rewind()?;
    let mut bytes = vec![];
    output.read_to_end(&mut bytes)?;
    Ok(bytes)
}
