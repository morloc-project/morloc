//! The names a record is given and the names it needs (WIRE-17).

use crate::schema::Schema;
use std::ffi::{c_char, CStr};

/// Why `given` cannot name the fields of a record of these `keys`, of which
/// `optional` may be left out: every name that is no field, with the field it
/// most resembles, then every field left out. None when they can.
pub fn problem<S: AsRef<str>>(given: &[S], keys: &[String], optional: impl Fn(usize) -> bool) -> Option<String> {
    let given: Vec<&str> = given.iter().map(|g| g.as_ref()).collect();
    if let Some((_, twice)) = given.iter().enumerate().find(|(i, g)| given[..*i].contains(g)) {
        return Some(format!("field {} is given twice", morloc_runtime_types::shown::quoted(twice)));
    }
    let unknown: Vec<&str> = given.iter().copied().filter(|g| !keys.iter().any(|k| k == g)).collect();
    let missing: Vec<&str> = keys
        .iter()
        .enumerate()
        .filter(|(i, k)| !optional(*i) && !given.contains(&k.as_str()))
        .map(|(_, k)| k.as_str())
        .collect();
    let mut parts: Vec<String> = Vec::new();
    for u in &unknown {
        let hint = nearest(u, keys.iter().map(|k| k.as_str()).filter(|k| !given.contains(k)));
        parts.push(match hint {
            Some(k) => format!("{} is not a field of this record (did you mean '{}'?)", morloc_runtime_types::shown::quoted(u), k),
            None => format!("{} is not a field of this record", morloc_runtime_types::shown::quoted(u)),
        });
    }
    match missing.as_slice() {
        [] => {}
        [one] => parts.push(format!("missing field '{}'", one)),
        many => parts.push(format!(
            "missing fields {}",
            many.iter().map(|k| format!("'{}'", k)).collect::<Vec<_>>().join(", ")
        )),
    }
    if parts.is_empty() {
        return None;
    }
    if !unknown.is_empty() {
        parts.push(format!("its fields are {}", keys.join(", ")));
    }
    Some(parts.join("; "))
}

/// Whether each field of a record may be left out.
pub fn optional_fields(row: &Schema) -> Vec<bool> {
    row.parameters.iter().map(|p| p.serial_type == crate::schema::SerialType::Optional).collect()
}

fn nearest<'k>(name: &str, keys: impl Iterator<Item = &'k str>) -> Option<&'k str> {
    let low = name.to_lowercase();
    keys.map(|k| (distance(&low, &k.to_lowercase()), k))
        .filter(|(d, k)| *d <= (k.chars().count().max(low.chars().count()) / 3).max(1) && *d < k.chars().count())
        .min_by_key(|(d, _)| *d)
        .map(|(_, k)| k)
}

fn distance(a: &str, b: &str) -> usize {
    let b: Vec<char> = b.chars().collect();
    let mut row: Vec<usize> = (0..=b.len()).collect();
    for (i, ca) in a.chars().enumerate() {
        let mut diagonal = row[0];
        row[0] = i + 1;
        for (j, cb) in b.iter().enumerate() {
            let swap = diagonal + usize::from(ca != *cb);
            diagonal = row[j + 1];
            row[j + 1] = swap.min(diagonal + 1).min(row[j] + 1);
        }
    }
    row[b.len()]
}

/// # Safety
/// `schema` is a record's live C schema and `names` holds `n` C strings.
unsafe fn names_problem(schema: *const crate::cschema::CSchema, names: *const *const c_char, n: usize) -> *mut c_char {
    let s = crate::cschema::CSchema::tree(schema);
    let given: Vec<String> = (0..n).map(|i| CStr::from_ptr(*names.add(i)).to_string_lossy().into_owned()).collect();
    let optional = optional_fields(s);
    match problem(&given, &s.keys, |i| optional[i]) {
        Some(text) => {
            let text = std::ffi::CString::new(text.replace('\0', "\\0")).unwrap_or_default();
            libc::strdup(text.as_ptr())
        }
        None => std::ptr::null_mut(),
    }
}

mod c_abi {
    use super::*;

    /// A `malloc`ed message, or NULL when `names` can name the record.
    ///
    /// # Safety
    /// As `names_problem`.
    #[no_mangle]
    pub unsafe extern "C" fn mlc_record_names_problem(
        schema: *const crate::cschema::CSchema,
        names: *const *const c_char,
        n: usize,
    ) -> *mut c_char {
        names_problem(schema, names, n)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn names_are_checked_against_the_fields() {
        let keys: Vec<String> = ["name", "age", "note"].iter().map(|s| s.to_string()).collect();
        let check = |given: &[&str]| problem(given, &keys, |i| i == 2);
        assert_eq!(check(&["age", "name"]), None);
        assert_eq!(check(&["age", "name", "note"]), None);
        assert_eq!(check(&["age"]).unwrap(), "missing field 'name'");
        assert_eq!(check(&[]).unwrap(), "missing fields 'name', 'age'");
        assert_eq!(check(&["age", "age"]).unwrap(), "field 'age' is given twice");
        let m = check(&["Nme", "age", "nota"]).unwrap();
        assert_eq!(
            m,
            "'Nme' is not a field of this record (did you mean 'name'?); 'nota' is not a field of this record \
             (did you mean 'note'?); missing field 'name'; its fields are name, age, note"
        );
        assert!(!check(&["name", "age", "zzz"]).unwrap().contains("did you mean"));
    }
}
