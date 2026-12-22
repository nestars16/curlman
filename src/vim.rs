use rune::{Key, KeyEvent, TextEdit};
use std::collections::HashMap;
#[derive(Default)]
pub struct Vim {
    pub insert: bool,
    pub visual: bool,
    pub pending: String,
    registers: HashMap<char, String>,
    reg: Option<char>,
    count: usize,
    pub search: String,
}
fn left(s: &str, i: usize) -> usize {
    s[..i].char_indices().next_back().map_or(0, |x| x.0)
}
fn right(s: &str, i: usize) -> usize {
    i + s[i..].chars().next().map_or(0, char::len_utf8)
}
fn start(s: &str, i: usize) -> usize {
    s[..i].rfind('\n').map_or(0, |x| x + 1)
}
fn end(s: &str, i: usize) -> usize {
    s[i..].find('\n').map_or(s.len(), |x| x + i)
}
fn motion(s: &str, i: usize, c: char) -> usize {
    let a = start(s, i);
    let b = end(s, i);
    match c {
        'h' => left(s, i),
        'l' => right(s, i),
        '0' => a,
        '$' => b,
        'G' => s.len(),
        'g' => 0,
        'j' | 'k' => {
            let next = if c == 'j' {
                if b == s.len() {
                    return i;
                }
                b + 1
            } else {
                if a == 0 {
                    return i;
                }
                start(s, a - 1)
            };
            next + s[next..end(s, next)]
                .char_indices()
                .nth(s[a..i].chars().count())
                .map_or(end(s, next) - next, |p| p.0)
        }
        'w' => {
            let tail = s[i..]
                .trim_start_matches(|c: char| !c.is_whitespace())
                .trim_start();
            s.len() - tail.len()
        }
        'b' => s[..i]
            .trim_end()
            .trim_end_matches(|c: char| !c.is_whitespace())
            .len(),
        _ => i,
    }
}
impl Vim {
    pub fn mode(&self) -> &str {
        if self.insert {
            "INSERT"
        } else if self.visual {
            "VISUAL"
        } else {
            "NORMAL"
        }
    }
    pub fn reset(&mut self) {
        self.pending.clear();
        self.count = 0;
        self.reg = None;
        self.visual = false;
        self.insert = false
    }
    pub fn find(&self, e: &mut TextEdit) {
        if self.search.is_empty() {
            return;
        }
        let i = right(&e.text, e.focus);
        if let Some(p) = e.text[i..]
            .find(&self.search)
            .map(|p| p + i)
            .or_else(|| e.text.find(&self.search))
        {
            e.set_caret(p)
        }
    }
    pub fn handle(&mut self, e: &mut TextEdit, event: &KeyEvent) -> bool {
        if matches!(event.key, Key::Escape) {
            self.reset();
            e.set_caret(e.focus);
            return true;
        }
        if self.insert {
            return false;
        }
        if event.is_command('r') {
            e.redo();
            return true;
        }
        let Key::Text(t) = &event.key else {
            return false;
        };
        let Some(c) = t.chars().next() else {
            return true;
        };
        if self.pending == "\"" {
            self.reg = Some(c);
            self.pending.clear();
            return true;
        }
        if c.is_ascii_digit() && (c != '0' || self.count > 0) {
            self.count = (self.count * 10 + c.to_digit(10).unwrap() as usize).min(9999);
            return true;
        }
        let n = self.count.max(1);
        let mut pos = e.focus;
        let op = self.pending.chars().next();
        if matches!(c, 'd' | 'y' | 'c' | 'g' | '"') && op.is_none() && !self.visual {
            self.pending.push(c);
            return true;
        }
        let mut action = None;
        match c {
            'v' => {
                self.visual = !self.visual;
                e.set_caret(pos);
                return true;
            }
            'i' | 'a' | 'A' | 'I' | 'o' => {
                self.insert = true;
                e.set_caret(match c {
                    'a' => right(&e.text, pos),
                    'A' | 'o' => end(&e.text, pos),
                    'I' => start(&e.text, pos),
                    _ => pos,
                });
                if c == 'o' {
                    e.insert("\n")
                }
            }
            'n' => self.find(e),
            'u' => e.undo(),
            'p' | 'P' => {
                if let Some(v) = self.registers.get(&self.reg.unwrap_or('"')) {
                    if c == 'p' {
                        e.set_caret(right(&e.text, pos))
                    }
                    e.insert(v)
                }
            }
            'd' | 'y' | 'c' if self.visual => action = Some(c),
            'd' | 'y' | 'c' if op == Some(c) => {
                let a = start(&e.text, pos);
                for _ in 0..n {
                    pos = right(&e.text, end(&e.text, pos))
                }
                e.set_selection(a, pos);
                action = op
            }
            'x' | 'h' | 'j' | 'k' | 'l' | 'w' | 'b' | 'G' | 'g' | '0' | '$' => {
                for _ in 0..n {
                    pos = motion(&e.text, pos, if c == 'x' { 'l' } else { c })
                }
                action = if c == 'x' {
                    Some('d')
                } else {
                    op.filter(|x| *x != 'g')
                };
                if self.visual || action.is_some() {
                    e.set_selection(e.anchor, pos)
                } else {
                    e.set_caret(pos)
                }
            }
            _ => {}
        }
        if let Some(a) = action {
            let r = e.selected().to_string();
            self.registers.insert(self.reg.unwrap_or('"'), r);
            if a == 'y' {
                e.set_caret(e.anchor.min(e.focus))
            } else {
                e.insert("");
                self.insert = a == 'c'
            }
            self.visual = false;
        }
        self.pending.clear();
        self.count = 0;
        self.reg = None;
        true
    }
}
#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn operations_with_utf8() {
        let mut vim = Vim::default();
        let mut edit = TextEdit::new("λ\n東京\nthree");
        edit.set_caret(0);
        for c in "2dd".chars() {
            vim.handle(
                &mut edit,
                &KeyEvent {
                    key: Key::Text(c.to_string()),
                    mods: Default::default(),
                },
            );
        }
        assert_eq!(edit.text, "three");
        edit.undo();
        assert_eq!(edit.text, "λ\n東京\nthree");
    }
}
