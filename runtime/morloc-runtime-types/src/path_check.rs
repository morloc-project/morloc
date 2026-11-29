//! `@check.path`: whether a path argument, or a path element of a list
//! argument, suits its mode before the program opens it.
//!
//! ```text
//! r   exists and is readable
//! w   exists and is writable, or does not exist in a writable directory
//! x   does not exist, in a writable directory (exclusive create)
//! rw  exists and is readable and writable
//! ```

use std::ffi::CString;

pub fn check_path(path: &str, mode: &str) -> Result<(), String> {
    match mode {
        "r" => check_r(path),
        "w" => check_w(path),
        "x" => check_x(path),
        "rw" => check_r(path).and_then(|_| check_w_existing(path)),
        other => Err(format!("check.path: unknown mode '{}'; expected one of: r, w, x, rw", other)),
    }
}

fn c_path(path: &str) -> Result<CString, String> {
    CString::new(path).map_err(|_| format!("check.path: '{}' contains a NUL byte", path))
}

fn accessible(path: &CString, how: libc::c_int) -> bool {
    unsafe { libc::access(path.as_ptr(), how) == 0 }
}

fn check_r(path: &str) -> Result<(), String> {
    if accessible(&c_path(path)?, libc::R_OK) {
        Ok(())
    } else {
        Err(format!("check.path: r requires path '{}' to exist and be readable", path))
    }
}

fn check_w_existing(path: &str) -> Result<(), String> {
    if accessible(&c_path(path)?, libc::W_OK) {
        Ok(())
    } else {
        Err(format!("check.path: rw requires path '{}' to exist and be writable", path))
    }
}

fn check_w(path: &str) -> Result<(), String> {
    let c = c_path(path)?;
    if accessible(&c, libc::W_OK) {
        return Ok(());
    }
    let err = std::io::Error::last_os_error();
    if err.raw_os_error() != Some(libc::ENOENT) {
        return Err(format!("check.path: w requires path '{}' to be writable ({})", path, err));
    }
    check_parent_writable(path, "w")
}

fn check_x(path: &str) -> Result<(), String> {
    if std::path::Path::new(path).exists() {
        return Err(format!("check.path: x requires path '{}' to not yet exist", path));
    }
    check_parent_writable(path, "x")
}

fn check_parent_writable(path: &str, mode: &str) -> Result<(), String> {
    let parent = match std::path::Path::new(path).parent() {
        Some(p) if !p.as_os_str().is_empty() => p.to_string_lossy().into_owned(),
        _ => ".".to_string(),
    };
    if accessible(&c_path(&parent)?, libc::W_OK) {
        Ok(())
    } else {
        Err(format!("check.path: {} requires parent directory of '{}' to be writable", mode, path))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn each_mode_admits_what_it_names() {
        let dir = std::env::temp_dir().join(format!("mlc-path-check-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(&dir).unwrap();
        let file = dir.join("f");
        std::fs::write(&file, b"x").unwrap();
        let (file, absent) = (file.to_str().unwrap().to_string(), dir.join("new").to_str().unwrap().to_string());
        let missing_dir = dir.join("no/new").to_str().unwrap().to_string();
        for (path, mode, ok) in [
            (&file, "r", true),
            (&absent, "r", false),
            (&file, "w", true),
            (&absent, "w", true),
            (&missing_dir, "w", false),
            (&file, "x", false),
            (&absent, "x", true),
            (&missing_dir, "x", false),
            (&file, "rw", true),
            (&absent, "rw", false),
        ] {
            assert_eq!(check_path(path, mode).is_ok(), ok, "{mode} {path}");
        }
        assert!(check_path(&file, "a").unwrap_err().contains("unknown mode 'a'"));
        assert!(check_path("a\0b", "r").is_err());
        let _ = std::fs::remove_dir_all(&dir);
    }
}
