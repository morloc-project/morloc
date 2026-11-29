//! Where the stage of a multi-output run saves its output (FMT-10): a
//! `morloc-stage-XXXXXX` directory, made by `mkdtemp`, in the temporary base,
//! holding `value.pkt` or `stream.pkt`. The nexus makes these names; the
//! runtime trusts a file only at a path of this shape.

const DIR_PREFIX: &str = "morloc-stage-";
const VALUE_FILE: &str = "value.pkt";
const STREAM_FILE: &str = "stream.pkt";

/// The `mkdtemp` template of a stage directory in `base`.
pub fn dir_template(base: &str) -> String {
    format!("{}/{DIR_PREFIX}XXXXXX", base.trim_end_matches('/'))
}

pub fn value_path(dir: &str) -> String {
    format!("{dir}/{VALUE_FILE}")
}

pub fn stream_path(dir: &str) -> String {
    format!("{dir}/{STREAM_FILE}")
}

/// The directory and file name of `path` when it is a stage output in
/// `base`.
pub fn output_at<'a>(base: &str, path: &'a str) -> Option<(&'a str, &'a str)> {
    let rest = path.strip_prefix(base.trim_end_matches('/'))?.strip_prefix('/')?.strip_prefix(DIR_PREFIX)?;
    let (suffix, name) = rest.split_once('/')?;
    let unique = suffix.len() == 6 && suffix.bytes().all(|b| b.is_ascii_alphanumeric());
    (unique && (name == STREAM_FILE || name == VALUE_FILE)).then(|| (&path[..path.len() - name.len() - 1], name))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_runtime_recognises_every_output_the_nexus_names() {
        for base in ["/tmp", "/tmp/", "/run/user/1000/x"] {
            let dir = dir_template(base).replace("XXXXXX", "a1B2c3");
            for path in [value_path(&dir), stream_path(&dir)] {
                let (d, name) = output_at(base, &path).unwrap();
                assert_eq!(d, dir);
                assert_eq!(format!("{d}/{name}"), path);
            }
            assert_eq!(output_at(base, &format!("{dir}/arg0.pkt")), None);
            assert_eq!(output_at(base, &value_path(&dir_template(base).replace("XXXXXX", "a1B2c"))), None);
            assert_eq!(output_at("/elsewhere", &value_path(&dir)), None);
        }
    }
}
