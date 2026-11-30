use std::env;
use std::path::PathBuf;
use std::process::Command;

fn lean_prefix() -> PathBuf {
    if let Ok(prefix) = env::var("LEAN_SYSROOT") {
        return PathBuf::from(prefix);
    }
    let output = Command::new("lean")
        .arg("--print-prefix")
        .output()
        .expect("failed to invoke `lean --print-prefix`");
    assert!(
        output.status.success(),
        "`lean --print-prefix` exited with {}",
        output.status
    );
    let stdout = String::from_utf8(output.stdout).expect("invalid UTF-8 from `lean --print-prefix`");
    PathBuf::from(stdout.trim())
}

fn main() {
    println!("cargo:rerun-if-changed=src/shim.c");
    println!("cargo:rerun-if-env-changed=LEAN_SYSROOT");

    let include_dir = lean_prefix().join("include");
    cc::Build::new()
        .file("src/shim.c")
        .include(&include_dir)
        .compile("lean_ffi_shim");
}
