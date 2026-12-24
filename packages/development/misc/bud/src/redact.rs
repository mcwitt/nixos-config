//! Best-effort removal of credentials from text that leaves this machine's
//! terminal for a browser. It knows common token shapes only.

/// A prefix, and how many token characters must follow it.
const TOKENS: &[(&str, usize)] = &[
    ("sk-", 20),
    ("ghp_", 30),
    ("gho_", 30),
    ("ghu_", 30),
    ("ghs_", 30),
    ("github_pat_", 30),
    ("glpat-", 18),
    ("xoxb-", 20),
    ("xoxp-", 20),
    ("xoxe-", 20),
    ("xapp-", 20),
    ("hf_", 30),
    ("AKIA", 16),
    ("ASIA", 16),
    ("AIza", 30),
    ("tskey-", 16),
    ("dtn_", 30),
    ("eyJ", 40),
];

const MARK: &str = "[redacted]";

pub fn redact(text: &str) -> String {
    let text = private_keys(text);
    let token = |c: char| c.is_ascii_alphanumeric() || matches!(c, '_' | '-');
    let mut out = String::with_capacity(text.len());
    let mut rest = text.as_str();
    let mut before = ' ';
    while let Some(c) = rest.chars().next() {
        // The end of an escape sequence, as in `\x1b[1mghp_…`, is a boundary too.
        let boundary = !token(before) || out.ends_with('m') && out[out.rfind('\x1b').unwrap_or(out.len())..].starts_with("\x1b[");
        let hit = TOKENS.iter().find(|(p, n)| {
            boundary && rest.strip_prefix(p).is_some_and(|r| r.chars().take_while(|c| token(*c)).count() >= *n)
        });
        if let Some((prefix, _)) = hit {
            out.push_str(prefix);
            out.push_str(MARK);
            // A JWT has dots between its parts.
            let dots = *prefix == "eyJ";
            rest = rest.trim_start_matches(|c| token(c) || dots && c == '.');
            before = ' ';
            continue;
        }
        out.push(c);
        before = c;
        rest = &rest[c.len_utf8()..];
    }
    out
}

fn private_keys(text: &str) -> String {
    let mut out = String::new();
    let mut rest = text;
    while let Some(i) = rest.find("PRIVATE KEY-----") {
        let body = i + "PRIVATE KEY-----".len();
        out.push_str(&rest[..body]);
        out.push_str(MARK);
        rest = &rest[body..];
        // Without an end, as at the edge of a screen, all that follows is taken as the key.
        let Some(end) = rest.find("-----END") else { return out };
        let close = rest[end..].find("KEY-----").map_or(rest.len(), |e| end + e + "KEY-----".len());
        out.push_str(&rest[end..close]);
        rest = &rest[close..];
    }
    out + rest
}

#[cfg(test)]
mod tests {
    use super::redact;

    #[test]
    fn redacts_tokens_and_keys_only() {
        let t = "a".repeat(36);
        assert_eq!(redact(&format!("x ghp_{t} y")), "x ghp_[redacted] y");
        assert_eq!(redact(&format!("\x1b[1mghp_{t}\x1b[0m")), "\x1b[1mghp_[redacted]\x1b[0m");
        assert_eq!(redact(&format!("K=sk-ant-api03-{t}")), "K=sk-[redacted]");
        assert_eq!(redact(&format!("eyJ{t}abcd.eyJ{t}.sig ok")), "eyJ[redacted] ok");
        let key = "-----BEGIN PRIVATE KEY-----\nMII\n-----END PRIVATE KEY-----\nafter";
        assert_eq!(redact(key), "-----BEGIN PRIVATE KEY-----[redacted]-----END PRIVATE KEY-----\nafter");
        for same in ["risk-assessment-of-the-whole-thing", "sk-short", "é ❯ ─", "task-aaaaaaaaaaaaaaaaaaaaaaaaaa"] {
            assert_eq!(redact(same), same);
        }
    }
}
