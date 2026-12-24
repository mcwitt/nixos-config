//! As much of HTTP/1.1 as `bud web` needs: one request per connection, with
//! small limits and strict parsing. Anything unusual is refused.

use std::io::{Read, Write};
use std::net::TcpStream;
use std::os::unix::net::UnixStream;
use std::time::{Duration, Instant};

const MAX_HEAD: usize = 16 << 10;
const MAX_BODY: usize = 256 << 10;
const TIMEOUT: Duration = Duration::from_secs(10);

/// A connection, from TCP or from a Unix socket.
pub trait Stream: Read + Write + Send {
    fn timeouts(&self, read: Duration, write: Duration);
}

impl Stream for TcpStream {
    fn timeouts(&self, read: Duration, write: Duration) {
        let _ = (self.set_read_timeout(Some(read)), self.set_write_timeout(Some(write)));
    }
}

impl Stream for UnixStream {
    fn timeouts(&self, read: Duration, write: Duration) {
        let _ = (self.set_read_timeout(Some(read)), self.set_write_timeout(Some(write)));
    }
}

pub struct Request {
    pub method: String,
    pub path: String,
    pub query: Vec<(String, String)>,
    headers: Vec<(String, String)>,
    pub body: Vec<u8>,
}

impl Request {
    pub fn header(&self, name: &str) -> Option<&str> {
        self.headers.iter().find(|(n, _)| n == name).map(|(_, v)| v.as_str())
    }

    pub fn param(&self, name: &str) -> Option<&str> {
        self.query.iter().find(|(n, _)| n == name).map(|(_, v)| v.as_str())
    }
}

pub struct Response {
    pub status: u16,
    pub kind: &'static str,
    pub body: Vec<u8>,
    /// Whether the browser may keep it; never for anything about a session.
    pub cache: bool,
}

/// Read one request. The error is the status to answer with, or None when
/// the connection is not worth an answer.
pub fn read(stream: &mut dyn Stream) -> Result<Request, Option<u16>> {
    let deadline = Instant::now() + TIMEOUT;
    let mut data = Vec::new();
    let head_end = loop {
        if let Some(i) = data.windows(4).position(|w| w == b"\r\n\r\n") {
            break i;
        }
        if data.len() > MAX_HEAD {
            return Err(Some(431));
        }
        more(stream, &mut data, deadline)?;
    };
    let head = std::str::from_utf8(&data[..head_end]).map_err(|_| Some(400))?;
    let mut lines = head.split("\r\n");
    let mut first = lines.next().unwrap_or("").split(' ');
    let (Some(method), Some(target), Some("HTTP/1.1" | "HTTP/1.0"), None) = (first.next(), first.next(), first.next(), first.next())
    else {
        return Err(Some(400));
    };
    let mut headers: Vec<(String, String)> = Vec::new();
    for line in lines {
        let (name, value) = line.split_once(':').ok_or(Some(400))?;
        let name = name.to_ascii_lowercase();
        if name.is_empty() || name.contains(char::is_whitespace) {
            return Err(Some(400));
        }
        // Two values for one of these could be read differently by a proxy.
        let single = ["host", "origin", "authorization", "content-length", "content-type"];
        if single.contains(&name.as_str()) && headers.iter().any(|(n, _)| *n == name) {
            return Err(Some(400));
        }
        headers.push((name, value.trim().to_string()));
    }
    let find = |n: &str| headers.iter().find(|(h, _)| h == n).map(|(_, v)| v.as_str());
    if find("transfer-encoding").is_some() {
        return Err(Some(411));
    }
    let length = match find("content-length") {
        Some(v) if !v.is_empty() && v.bytes().all(|b| b.is_ascii_digit()) => v.parse().map_err(|_| Some(413))?,
        Some(_) => return Err(Some(400)),
        None => 0,
    };
    if length > MAX_BODY {
        return Err(Some(413));
    }
    let (path, query) = target.split_once('?').unwrap_or((target, ""));
    let query = query
        .split('&')
        .filter(|kv| !kv.is_empty())
        .map(|kv| {
            let (k, v) = kv.split_once('=').unwrap_or((kv, ""));
            Some((decode(k)?, decode(v)?))
        })
        .collect::<Option<Vec<_>>>()
        .ok_or(Some(400))?;
    let (method, path) = (method.to_string(), path.to_string());
    let mut body = data.split_off(head_end + 4);
    while body.len() < length {
        more(stream, &mut body, deadline)?;
    }
    body.truncate(length);
    Ok(Request { method, path, query, headers, body })
}

fn more(stream: &mut dyn Stream, data: &mut Vec<u8>, deadline: Instant) -> Result<(), Option<u16>> {
    let left = deadline.saturating_duration_since(Instant::now());
    if left.is_zero() {
        return Err(None);
    }
    stream.timeouts(left, TIMEOUT);
    let mut buf = [0; 8192];
    match stream.read(&mut buf) {
        Ok(n) if n > 0 => data.extend_from_slice(&buf[..n]),
        _ => return Err(None),
    }
    Ok(())
}

fn decode(s: &str) -> Option<String> {
    let mut out = Vec::new();
    let mut bytes = s.bytes();
    while let Some(b) = bytes.next() {
        out.push(match b {
            b'%' => {
                let hex = [bytes.next()?, bytes.next()?];
                u8::from_str_radix(std::str::from_utf8(&hex).ok()?, 16).ok()?
            }
            b'+' => b' ',
            b => b,
        });
    }
    String::from_utf8(out).ok()
}

/// The page loads only its own files, runs only its own script, and cannot
/// be framed.
const POLICY: &str = "default-src 'none'; script-src 'self'; style-src 'self'; img-src 'self'; connect-src 'self'; \
manifest-src 'self'; worker-src 'self'; base-uri 'none'; form-action 'none'; frame-ancestors 'none'";

pub fn write(stream: &mut dyn Stream, r: &Response) {
    let reason = match r.status {
        200 => "OK",
        202 => "Accepted",
        400 => "Bad Request",
        401 => "Unauthorized",
        403 => "Forbidden",
        404 => "Not Found",
        405 => "Method Not Allowed",
        409 => "Conflict",
        413 => "Content Too Large",
        421 => "Misdirected Request",
        503 => "Service Unavailable",
        _ => "Error",
    };
    let head = format!(
        "HTTP/1.1 {} {reason}\r\nContent-Type: {}\r\nContent-Length: {}\r\nConnection: close\r\nCache-Control: {}\r\n\
         Content-Security-Policy: {POLICY}\r\nX-Content-Type-Options: nosniff\r\nX-Frame-Options: DENY\r\n\
         Referrer-Policy: no-referrer\r\nCross-Origin-Resource-Policy: same-origin\r\n\
         Cross-Origin-Opener-Policy: same-origin\r\n\r\n",
        r.status,
        r.kind,
        r.body.len(),
        if r.cache { "no-cache" } else { "no-store" },
    );
    stream.timeouts(TIMEOUT, TIMEOUT);
    let _ = stream.write_all(head.as_bytes()).and_then(|_| stream.write_all(&r.body));
}
