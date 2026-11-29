//! The daemon's JSON request: read by the daemon, written by the router's
//! forward and by the nexus's MCP and HTTP front ends.

use std::borrow::Cow;

use serde_json::value::RawValue;

#[repr(C)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DaemonMethod {
    Call = 0,
    Discover = 1,
    Health = 2,
    Eval = 3,
    Typecheck = 4,
    Bind = 5,
    Bindings = 6,
    Unbind = 7,
}

const METHODS: [(DaemonMethod, &str); 8] = [
    (DaemonMethod::Call, "call"),
    (DaemonMethod::Discover, "discover"),
    (DaemonMethod::Health, "health"),
    (DaemonMethod::Eval, "eval"),
    (DaemonMethod::Typecheck, "typecheck"),
    (DaemonMethod::Bind, "bind"),
    (DaemonMethod::Bindings, "bindings"),
    (DaemonMethod::Unbind, "unbind"),
];

impl DaemonMethod {
    /// The method's name in a request's `method` field.
    pub fn name(self) -> &'static str {
        METHODS[self as usize].1
    }

    pub fn from_name(name: &str) -> Option<Self> {
        METHODS.iter().find(|(_, n)| *n == name).map(|(m, _)| *m)
    }
}

/// A request. `args` and `render` keep the text the client sent, so an
/// integer wider than a double keeps its digits and a value of any depth
/// passes; a JSON `null` for either is present, not absent.
#[derive(Debug, Default, serde::Serialize, serde::Deserialize)]
pub struct Request<'a> {
    #[serde(default, borrow, skip_serializing_if = "Option::is_none")]
    pub id: Option<Cow<'a, str>>,
    #[serde(default, borrow, skip_serializing_if = "Option::is_none")]
    pub method: Option<Cow<'a, str>>,
    #[serde(default, borrow, skip_serializing_if = "Option::is_none")]
    pub command: Option<Cow<'a, str>>,
    #[serde(default, borrow, deserialize_with = "present", skip_serializing_if = "Option::is_none")]
    pub args: Option<&'a RawValue>,
    #[serde(default, borrow, skip_serializing_if = "Option::is_none")]
    pub expr: Option<Cow<'a, str>>,
    #[serde(default, borrow, skip_serializing_if = "Option::is_none")]
    pub name: Option<Cow<'a, str>>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub media: Option<bool>,
    #[serde(default, borrow, deserialize_with = "present", skip_serializing_if = "Option::is_none")]
    pub render: Option<&'a RawValue>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub render_default: Option<bool>,
}

fn present<'de, D: serde::Deserializer<'de>>(d: D) -> Result<Option<&'de RawValue>, D::Error> {
    serde::Deserialize::deserialize(d).map(Some)
}

impl Request<'_> {
    pub fn to_json(&self) -> String {
        serde_json::to_string(self).expect("a request of strings and JSON text serializes")
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn every_method_has_one_name() {
        for (i, (m, n)) in METHODS.iter().enumerate() {
            assert_eq!(*m as usize, i);
            assert_eq!(m.name(), *n);
            assert_eq!(DaemonMethod::from_name(n), Some(*m));
        }
        assert_eq!(DaemonMethod::from_name("Call"), None);
    }

    #[test]
    fn a_request_reads_back_as_written() {
        let deep = format!("{}1{}", "[".repeat(400), "]".repeat(400));
        let args = format!(r#"{{"big":18446744073709551617,"deep":{deep}}}"#);
        let args: &RawValue = serde_json::from_str(&args).unwrap();
        let render = serde_json::value::to_raw_value("png").unwrap();
        let sent = Request {
            id: Some("a\"b".into()),
            method: Some(DaemonMethod::Call.name().into()),
            command: Some("f".into()),
            args: Some(args),
            media: Some(true),
            render: Some(&render),
            ..Default::default()
        };
        let text = sent.to_json();
        assert_eq!(
            text,
            format!(r#"{{"id":"a\"b","method":"call","command":"f","args":{},"media":true,"render":"png"}}"#, args.get())
        );
        let got: Request = serde_json::from_str(&text).unwrap();
        assert_eq!(got.id.as_deref(), Some("a\"b"));
        assert_eq!(got.args.map(RawValue::get), Some(args.get()));
        assert_eq!(got.render.map(RawValue::get), Some("\"png\""));
        assert_eq!((got.media, got.render_default, got.expr), (Some(true), None, None));
    }

    #[test]
    fn a_null_args_is_present() {
        let got: Request = serde_json::from_str(r#"{"method":"call","args":null}"#).unwrap();
        assert_eq!(got.args.map(RawValue::get), Some("null"));
        let got: Request = serde_json::from_str(r#"{"method":"call"}"#).unwrap();
        assert!(got.args.is_none());
    }
}
