#[path = "builder.rs"]
mod builder;
#[path = "flows.rs"]
mod flows;
#[path = "requests.rs"]
mod requests;
#[path = "response.rs"]
mod response;

use super::vim::Vim;
use anyhow::{Context, Result, ensure};
use curlman_core::{
    store::{self, Data},
    transfer::{self, Response},
};
use rune::{
    AppSpec, CaretStyle, Color, Cx, El, Key, KeyEvent, ScrollSpec, TextEdit, Tx, col, el, row,
    text, text_input,
};
use rune_kit::{CodeEditor, Kit};
use std::{
    collections::HashMap,
    sync::{
        Arc,
        atomic::{AtomicBool, Ordering},
        mpsc,
    },
    thread,
    time::{Duration, SystemTime},
};

type Event = (u64, Result<Response, String>);

/// The Requests page has a list above the editor and response.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Pane {
    List,
    Editor,
    Response,
}

#[derive(Default)]
struct VariableDraft {
    edit: TextEdit,
    dirty: bool,
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Page {
    Requests,
    Environments,
    History,
    Flows,
}

const PAGES: [(Page, &str); 4] = [
    (Page::Requests, "Requests"),
    (Page::Environments, "Environments"),
    (Page::History, "History"),
    (Page::Flows, "Flows"),
];

struct State {
    d: Data,
    id: u64,
    editor: TextEdit,
    name: TextEdit,
    group: TextEdit,
    vim: Vim,
    builder: Option<builder::Builder>,
    flow: flows::FlowUi,
    jobs: HashMap<u64, Arc<AtomicBool>>,
    results: HashMap<u64, Result<Response, String>>,
    tx: mpsc::Sender<Event>,
    rx: mpsc::Receiver<Event>,
    notice: String,
    tab: usize,
    page: Page,
    palette: bool,
    pick: usize,
    hist: usize,
    pane: Pane,
    /// Response body scroll: offset, furthest offset and viewport height.
    body: [f32; 3],
    profile: TextEdit,
    key: TextEdit,
    value: TextEdit,
    variable_values: HashMap<(String, String), VariableDraft>,
    variable_pick: Option<String>,
    path: TextEdit,
    secret: bool,
    cmd: TextEdit,
    leader: bool,
    height: f32,
    width: f32,
    modified: Option<SystemTime>,
}

pub(crate) fn kit() -> &'static Kit {
    rune_theme_opencode::kit(true)
}

/// The kit for code surfaces: gutters sit on the pane colour instead of a raised strip.
fn code_kit() -> &'static Kit {
    static KIT: std::sync::OnceLock<Kit> = std::sync::OnceLock::new();
    KIT.get_or_init(|| {
        let mut k = kit().clone();
        k.c.layer_01 = k.c.bg_base;
        k
    })
}

pub(crate) fn paint(rgb: u32) -> Color {
    Color::srgb(rgb)
}

fn modified() -> Option<SystemTime> {
    std::fs::metadata(store::FILE).ok()?.modified().ok()
}

fn init() -> State {
    let (tx, rx) = mpsc::channel();
    let mut s = State {
        d: Data::default(),
        id: 0,
        editor: Default::default(),
        name: Default::default(),
        group: Default::default(),
        vim: Vim::default(),
        jobs: HashMap::new(),
        results: HashMap::new(),
        tx,
        rx,
        notice: String::new(),
        tab: 0,
        page: Page::Requests,
        palette: false,
        pick: 0,
        hist: 0,
        pane: Pane::Editor,
        body: [0.; 3],
        builder: None,
        flow: flows::FlowUi::default(),
        profile: Default::default(),
        key: Default::default(),
        value: Default::default(),
        variable_values: HashMap::new(),
        variable_pick: None,
        path: Default::default(),
        secret: false,
        cmd: Default::default(),
        leader: false,
        height: 0.25,
        width: 0.42,
        modified: None,
    };
    s.update(|d| {
        if d.requests.is_empty() {
            d.add(
                "Workspace",
                "Get started",
                "curl https://example.com",
                "interface",
            );
        }
        Ok(())
    });
    s.path = TextEdit::new(s.d.directory().unwrap_or_default().display().to_string());
    s.select(0);
    s
}

impl State {
    fn update(&mut self, f: impl FnOnce(&mut Data) -> Result<()>) -> bool {
        match store::change(f) {
            Ok(d) => {
                self.d = d;
                self.refresh_variables();
                self.modified = modified();
                self.notice.clear();
                true
            }
            Err(e) => {
                self.notice = e.to_string();
                false
            }
        }
    }
    fn refresh_variables(&mut self) {
        let active = &self.d.active;
        let values = self.d.profiles.get(active);
        self.variable_values.retain(|(profile, key), draft| {
            draft.dirty || (values.is_some() && profile == active && self.d.keys.contains(key))
        });
        let Some(values) = values else {
            return;
        };
        for key in &self.d.keys {
            let draft = self
                .variable_values
                .entry((active.clone(), key.clone()))
                .or_default();
            let secret = self.d.secrets.contains(key);
            if !draft.dirty {
                let value = values.get(key);
                let value = value.filter(|_| !secret).map_or("", String::as_str);
                if draft.edit.text != value {
                    draft.edit = TextEdit::new(value);
                }
            }
            draft.edit.set_secure(secret);
        }
    }

    fn commit_variable(&mut self, id: &(String, String)) -> bool {
        let Some(draft) = self.variable_values.get(id).filter(|draft| draft.dirty) else {
            return true;
        };
        let (profile, key) = id;
        let value = draft.edit.text.clone();
        if !self.update(|d| {
            ensure!(d.keys.contains(key), "variable deleted externally");
            d.set(profile, key, &value, false)
        }) {
            return false;
        }
        let draft = self.variable_values.get_mut(id).unwrap();
        if self.d.secrets.contains(key) {
            draft.edit = TextEdit::default();
            draft.edit.set_secure(true);
        }
        draft.dirty = false;
        self.refresh_variables();
        true
    }

    fn commit_active_variables(&mut self) -> bool {
        let ids: Vec<_> = self
            .variable_values
            .iter()
            .filter(|((profile, _), draft)| profile == &self.d.active && draft.dirty)
            .map(|(id, _)| id.clone())
            .collect();
        ids.iter().all(|id| self.commit_variable(id))
    }

    fn switch_profile(&mut self, name: &str, tx: &mut Tx) -> bool {
        if self.commit_active_variables() && self.update(|d| d.profile(name)) {
            self.value = TextEdit::default();
            tx.blur();
            true
        } else {
            false
        }
    }

    fn select(&mut self, id: u64) {
        if let Some(r) = self
            .d
            .requests
            .iter()
            .find(|r| r.id == id)
            .or(self.d.requests.first())
        {
            self.id = r.id;
            self.editor = TextEdit::new(&r.source);
            self.editor.set_caret(0);
            self.group = TextEdit::new(&r.collection);
            self.name = TextEdit::new(&r.name);
            self.vim.reset()
        } else {
            self.id = 0;
            self.editor = TextEdit::default();
            self.name = TextEdit::default()
        }
    }
    /// Moves the selection `step` rows through the request list, saving the draft first.
    fn step(&mut self, step: isize) {
        let len = self.d.requests.len() as isize;
        if len == 0 || !self.save() {
            return;
        }
        let at = self
            .d
            .requests
            .iter()
            .position(|r| r.id == self.id)
            .unwrap_or(0) as isize;
        let id = self.d.requests[(at + step).rem_euclid(len) as usize].id;
        self.select(id)
    }
    fn save(&mut self) -> bool {
        let id = self.id;
        let Some(old) = self.d.requests.iter().find(|r| r.id == id).cloned() else {
            return false;
        };
        let (name, source, collection) = (
            self.name.text.clone(),
            self.editor.text.clone(),
            self.group.text.clone(),
        );
        if old.name == name && old.source == source && old.collection == collection {
            return true;
        }
        self.update(|d| {
            let r = d
                .requests
                .iter_mut()
                .find(|r| r.id == id)
                .context("request deleted externally")?;
            ensure!(
                old.source == r.source && old.name == r.name && old.collection == r.collection,
                "external edit conflict · copy draft before switching"
            );
            r.name = name;
            r.source = source;
            r.collection = collection;
            Ok(())
        })
    }
    fn run(&mut self) {
        if !self.save() {
            return;
        }
        let id = self.id;
        if self.jobs.contains_key(&id) {
            self.notice = "Already running".into();
            return;
        }
        let Some(request) = self.d.requests.iter().find(|r| r.id == id).cloned() else {
            return;
        };
        let cancel = Arc::new(AtomicBool::new(false));
        self.jobs.insert(id, cancel.clone());
        self.results.remove(&id);
        let tx = self.tx.clone();
        let profile = self.d.active.clone();
        thread::spawn(move || {
            let result = transfer::run(&request, &profile, &cancel).map_err(|e| format!("{e:#}"));
            let _ = tx.send((id, result));
        });
        self.page = Page::Requests;
        self.notice.clear();
    }
    fn command(&mut self, key: &str) {
        self.palette = false;
        match key {
            "New" => {
                let group = if self.group.text.is_empty() {
                    "Workspace".to_string()
                } else {
                    self.group.text.clone()
                };
                if self.update(|d| {
                    d.add(&group, "Untitled", "", "interface");
                    Ok(())
                }) {
                    self.select(self.d.next);
                    self.page = Page::Requests;
                    self.vim.insert = true
                }
            }
            "Delete" => {
                let id = self.id;
                if self.update(|d| {
                    d.requests.retain(|r| r.id != id);
                    Ok(())
                }) {
                    self.select(0)
                }
            }
            "Send" => self.run(),
            "CreateFlow" => builder::open(self, None),
            "RunFlow" => {
                self.page = Page::Flows;
                flows::run(self);
            }
            "AddToFlow" => flows::add_request(self, self.id),
            "Cancel" => {
                for c in self.jobs.values() {
                    c.store(true, Ordering::Relaxed)
                }
                flows::cancel(self);
            }
            "Save" | "w" => {
                if self.save() {
                    self.notice = "Saved".into()
                }
            }
            "Requests" => self.page = Page::Requests,
            "NextPane" | "PrevPane" | "FocusUp" | "FocusDown"
                if self.page == Page::Requests && self.builder.is_none() =>
            {
                self.pane = match (key, self.pane) {
                    ("FocusUp", Pane::Editor | Pane::Response) => Pane::List,
                    ("FocusDown", Pane::List) | ("PrevPane", Pane::Response) => Pane::Editor,
                    ("NextPane", Pane::Editor) => Pane::Response,
                    (_, pane) => pane,
                };
            }
            "NextPane" | "PrevPane" | "FocusUp" | "FocusDown" => {}
            "NextPage" | "PrevPage" => {
                let at = PAGES.iter().position(|(p, _)| *p == self.page).unwrap_or(0);
                let next = if key == "NextPage" {
                    (at + 1).min(PAGES.len() - 1)
                } else {
                    at.saturating_sub(1)
                };
                self.page = PAGES[next].0;
            }
            "History" => self.page = Page::History,
            "Flows" => self.page = Page::Flows,
            "Environments" => self.page = Page::Environments,
            "Next" => self.step(1),
            "Previous" => self.step(-1),
            "NextTab" => self.tab = (self.tab + 1) % response::TABS.len(),
            "PrevTab" => self.tab = (self.tab + response::TABS.len() - 1) % response::TABS.len(),
            "Commands" => {
                self.palette = true;
                self.pick = 0;
                self.cmd = TextEdit::default()
            }
            "ClearHistory" => {
                self.update(|d| {
                    d.history.clear();
                    d.flow_history.clear();
                    Ok(())
                });
            }
            _ => self.notice = format!("Unknown command · {key}"),
        }
    }
    fn binding<'a>(&'a self, name: &str, default: &'a str) -> &'a str {
        self.d
            .bindings
            .get(name)
            .map(String::as_str)
            .unwrap_or(default)
    }
    /// Commands whose title matches the palette filter, in palette order.
    fn matches(&self) -> Vec<&'static Command> {
        let query = self.cmd.text.trim().to_lowercase();
        // Substring hits on group or title first, then fuzzy hits on the title alone.
        let hay = |c: &Command| format!("{} {}", c.group, c.title).to_lowercase();
        let mut hits: Vec<_> = COMMANDS
            .iter()
            .filter(|c| hay(c).contains(&query))
            .collect();
        hits.extend(
            COMMANDS
                .iter()
                .filter(|c| !hay(c).contains(&query) && fuzzy(&c.title.to_lowercase(), &query)),
        );
        hits
    }
}

/// `query`'s characters appear in `hay` in order (OpenCode's palette is fuzzy too).
fn fuzzy(hay: &str, query: &str) -> bool {
    let mut it = hay.chars();
    query
        .chars()
        .filter(|c| !c.is_whitespace())
        .all(|q| it.any(|h| h == q))
}

struct Command {
    id: &'static str,
    title: &'static str,
    group: &'static str,
    key: &'static str,
}

const fn cmd(
    id: &'static str,
    title: &'static str,
    group: &'static str,
    key: &'static str,
) -> Command {
    Command {
        id,
        title,
        group,
        key,
    }
}

/// Every action lives here, reachable from the palette and its key. `id` is the name
/// users rebind in their settings, so existing ids never change.
const COMMANDS: &[Command] = &[
    cmd("Send", "Send request", "Request", "ctrl+enter"),
    cmd("New", "New request", "Request", "ctrl+n"),
    cmd("Save", "Save request", "Request", "ctrl+s"),
    cmd("Delete", "Delete request", "Request", "space d"),
    cmd("Next", "Next request", "Navigate", ""),
    cmd("Previous", "Previous request", "Navigate", ""),
    cmd("NextTab", "Next response tab", "Navigate", "ctrl+tab"),
    cmd(
        "PrevTab",
        "Previous response tab",
        "Navigate",
        "ctrl+shift+tab",
    ),
    cmd("FocusUp", "Focus upper pane", "Navigate", "ctrl+k"),
    cmd("FocusDown", "Focus lower pane", "Navigate", "ctrl+j"),
    cmd("NextPane", "Focus right pane", "Navigate", "ctrl+l"),
    cmd("PrevPane", "Focus left pane", "Navigate", "ctrl+h"),
    cmd("NextPage", "Next page", "Navigate", "ctrl+shift+l"),
    cmd("PrevPage", "Previous page", "Navigate", "ctrl+shift+h"),
    cmd("Requests", "Go to requests", "Navigate", "ctrl+1"),
    cmd("Environments", "Go to environments", "Navigate", "ctrl+2"),
    cmd("History", "Go to history", "Navigate", "ctrl+3"),
    cmd("Flows", "Go to flows", "Navigate", "ctrl+4"),
    cmd("CreateFlow", "Create flow", "Flow", ""),
    cmd("RunFlow", "Run selected flow", "Flow", ""),
    cmd("AddToFlow", "Add request to flow", "Flow", ""),
    cmd("Cancel", "Cancel running requests", "Request", "space c"),
    cmd("ClearHistory", "Clear history", "History", ""),
    cmd("Commands", "Command palette", "App", "ctrl+p"),
];

fn chord(ev: &KeyEvent) -> Option<String> {
    Some(match &ev.key {
        Key::Enter if ev.mods.cmd => "ctrl+enter".into(),
        Key::Tab if ev.mods.ctrl && ev.mods.shift => "ctrl+shift+tab".into(),
        Key::Tab if ev.mods.ctrl => "ctrl+tab".into(),
        Key::Command(c) if ev.mods.shift => format!("ctrl+shift+{}", c.to_ascii_lowercase()),
        Key::Command(c) => format!("ctrl+{c}"),
        _ => return None,
    })
}

/// App-wide keys. `leader` says whether a bare Space may start a leader chord here
/// (not while typing into a field or in Vim insert mode).
fn keys(s: &mut State, ev: &KeyEvent, tx: &mut Tx, leader: bool) -> bool {
    // Escape closes the top layer first: palette, then a secondary page.
    if matches!(ev.key, Key::Escape) {
        if s.palette {
            s.palette = false;
            sync_focus(s, tx);
            return true;
        }
        if s.page == Page::Flows && flows::escape(s, tx) {
            return true;
        }
        if s.page != Page::Requests {
            s.page = Page::Requests;
            sync_focus(s, tx);
            return true;
        }
        if s.leader {
            s.leader = false;
            return true;
        }
        if s.pane != Pane::Editor {
            s.pane = Pane::Editor;
            tx.focus("editor", true);
            return true;
        }
        return false;
    }
    let combo = match &ev.key {
        Key::Text(x) if s.leader => {
            s.leader = false;
            format!("space {x}")
        }
        Key::Text(x) if leader && x == " " => {
            s.leader = true;
            return true;
        }
        _ => match chord(ev) {
            Some(c) => c,
            None => return false,
        },
    };
    for c in COMMANDS {
        if s.binding(c.id, c.key) == combo {
            let id = if c.id == "Send" && s.page == Page::Flows {
                "RunFlow"
            } else {
                c.id
            };
            run_command(s, id, tx);
            return true;
        }
    }
    // A leader chord that matches nothing is swallowed, never typed.
    combo.starts_with("space ")
}

fn run_command(s: &mut State, id: &str, tx: &mut Tx) {
    if s.page == Page::Environments && !s.commit_active_variables() {
        return;
    }
    let was_palette = s.palette;
    let old_pane = s.pane;
    s.command(id);
    if was_palette
        || old_pane != s.pane
        || !matches!(id, "NextPane" | "PrevPane" | "FocusUp" | "FocusDown")
    {
        sync_focus(s, tx);
    }
}

fn sync_focus(s: &State, tx: &mut Tx) {
    if s.palette {
        tx.focus("command", true)
    } else if s.page == Page::Requests && builder::name_is_open(s) {
        tx.focus("flow-builder-name", true)
    } else if s.page == Page::Requests && s.builder.is_none() && s.pane == Pane::Editor {
        tx.focus("editor", true)
    } else {
        tx.blur()
    }
}

fn app_key(s: &mut State, ev: &KeyEvent, tx: &mut Tx) -> bool {
    if s.page == Page::Requests && s.builder.is_some() && !s.palette {
        return builder::key(s, ev, tx);
    }
    if keys(s, ev, tx, true) {
        return true;
    }
    let key = match &ev.key {
        Key::Text(t) if !ev.mods.cmd => t.as_str(),
        Key::Down => "j",
        Key::Up => "k",
        Key::Left => "h",
        Key::Right => "l",
        Key::Enter => "enter",
        _ => return false,
    };
    match s.page {
        Page::Environments => env_key(s, key, tx),
        Page::History => history_key(s, key, tx),
        Page::Flows => flows::key(s, key, tx),
        Page::Requests => match s.pane {
            Pane::List => list_key(s, key, tx),
            Pane::Response => response_key(s, key, tx),
            Pane::Editor => false,
        },
    }
}

/// Request list: j/k move, g/G ends, enter edit.
fn list_key(s: &mut State, key: &str, tx: &mut Tx) -> bool {
    match key {
        "j" => s.step(1),
        "k" => s.step(-1),
        "g" | "G" => {
            let pick = if key == "g" {
                s.d.requests.first()
            } else {
                s.d.requests.last()
            };
            if let Some(id) = pick.map(|r| r.id)
                && s.save()
            {
                s.select(id)
            }
        }
        "enter" | "i" => {
            s.pane = Pane::Editor;
            tx.focus("editor", true);
            return true;
        }
        _ => return false,
    }
    tx.scroll_into_view(format!("req{}", s.id));
    true
}

/// Response: h/l or 1-9 pick a tab, j/k scroll, d/u half a page, g/G ends.
fn response_key(s: &mut State, key: &str, tx: &mut Tx) -> bool {
    let [y, max, view] = s.body;
    let to = |tx: &mut Tx, s: &State, y: f32| {
        tx.scroll_to_y(format!("body-{}-{}", s.id, s.tab), y.clamp(0., max.max(0.)))
    };
    match key {
        "h" => s.command("PrevTab"),
        "l" => s.command("NextTab"),
        "j" => to(tx, s, y + 60.),
        "k" => to(tx, s, y - 60.),
        "d" => to(tx, s, y + view / 2.),
        "u" => to(tx, s, y - view / 2.),
        "g" => to(tx, s, 0.),
        "G" => to(tx, s, max),
        n if n.len() == 1 && ("1"..="9").contains(&n) => {
            let i = n.parse::<usize>().unwrap() - 1;
            if i < response::TABS.len() {
                s.tab = i
            }
        }
        _ => return false,
    }
    true
}

/// Environments: j/k pick a variable, h/l switch environment, enter or i edit its value,
/// a add a variable, n create an environment.
fn env_key(s: &mut State, key: &str, tx: &mut Tx) -> bool {
    let active = s.d.profiles.contains_key(&s.d.active);
    match key {
        "enter" if !active => tx.focus("env-new", true),
        "j" | "k" => {
            let len = s.d.keys.len();
            if !active || len == 0 {
                return true;
            }
            let at =
                s.d.keys
                    .iter()
                    .position(|k| Some(k) == s.variable_pick.as_ref());
            let next = match (at, key) {
                (None, "j") => 0,
                (None, _) => len - 1,
                (Some(i), "j") => (i + 1) % len,
                (Some(i), _) => (i + len - 1) % len,
            };
            s.variable_pick = s.d.keys.iter().nth(next).cloned();
            tx.scroll_into_view(format!("var-{next}"));
        }
        "h" | "l" => {
            let names: Vec<_> = s.d.profiles.keys().cloned().collect();
            if names.is_empty() {
                return true;
            }
            let at = names.iter().position(|n| *n == s.d.active);
            let next = match (at, key) {
                (None, _) => 0,
                (Some(i), "l") => (i + 1) % names.len(),
                (Some(i), _) => (i + names.len() - 1) % names.len(),
            };
            let name = names[next].clone();
            s.switch_profile(&name, tx);
        }
        "enter" | "i" if active => {
            if let Some(name) = s
                .variable_pick
                .as_ref()
                .filter(|name| s.d.keys.contains(*name))
                .or_else(|| s.d.keys.first())
            {
                tx.focus(format!("env-value-{name}"), true);
            }
        }
        "a" if active => {
            s.key = TextEdit::default();
            s.value = TextEdit::default();
            s.secret = false;
            tx.focus("env-key", true);
        }
        "n" => tx.focus("env-new", true),
        _ => return false,
    }
    true
}

/// History: j/k move, g/G jump to the ends, enter opens the request it ran.
fn history_key(s: &mut State, key: &str, tx: &mut Tx) -> bool {
    if matches!(key, "enter" | "o")
        && tx
            .focused()
            .is_some_and(|key| key.starts_with("flow-history-"))
    {
        return false;
    }
    let len = s.d.history.len();
    if len == 0 {
        return matches!(key, "j" | "k" | "g" | "G" | "enter");
    }
    match key {
        "j" => s.hist = (s.hist + 1).min(len - 1),
        "k" => s.hist = s.hist.saturating_sub(1),
        "g" => s.hist = 0,
        "G" => s.hist = len - 1,
        "enter" | "o" => {
            let line = s.d.history[s.hist.min(len - 1)].clone();
            let found =
                s.d.requests
                    .iter()
                    .find(|r| line.ends_with(&format!("{} / {}", r.collection, r.name)))
                    .map(|r| r.id);
            match found {
                Some(id) if s.save() => {
                    s.select(id);
                    s.page = Page::Requests;
                    tx.focus("editor", true);
                }
                Some(_) => {}
                None => s.notice = "That request no longer exists".into(),
            }
            return true;
        }
        _ => return false,
    }
    tx.scroll_into_view(format!("hist-{}", s.hist));
    true
}

/// Esc in an environment field leaves the field; Esc again leaves the page.
fn field_key(s: &mut State, ev: &KeyEvent, tx: &mut Tx) -> bool {
    if matches!(ev.key, Key::Escape) {
        tx.blur();
        return true;
    }
    keys(s, ev, tx, false)
}

fn set_var(s: &mut State, tx: &mut Tx) {
    let (key, v, secret) = (s.key.text.clone(), s.value.text.clone(), s.secret);
    if s.update(|d| d.set(&d.active.clone(), &key, &v, secret)) {
        s.key = TextEdit::default();
        s.value = TextEdit::default();
        s.secret = false;
        tx.blur();
    }
}

fn create_env(s: &mut State, tx: &mut Tx) {
    let name = s.profile.text.trim().to_owned();
    if name.is_empty() {
        s.notice = "Enter a name for the new environment".into();
        tx.focus("env-new", true);
        return;
    }
    if s.switch_profile(&name, tx) {
        s.profile = Default::default();
    }
}

fn editor_key(s: &mut State, ev: &KeyEvent, tx: &mut Tx) -> bool {
    if keys(s, ev, tx, !s.vim.insert) {
        return true;
    }
    if !s.vim.insert
        && let Key::Text(k) = &ev.key
        && (k == ":" || k == "/")
    {
        s.command("Commands");
        s.cmd = TextEdit::new(k);
        tx.focus("command", true);
        return true;
    }
    let handled = s.vim.handle(&mut s.editor, ev);
    if handled {
        s.save();
    }
    handled
}

fn palette_key(s: &mut State, ev: &KeyEvent, tx: &mut Tx) -> bool {
    let count = s.matches().len().max(1);
    match ev.key {
        Key::Escape => {
            s.palette = false;
            sync_focus(s, tx);
        }
        Key::Down => s.pick = (s.pick + 1) % count,
        Key::Up => s.pick = (s.pick + count - 1) % count,
        Key::Command('n') => s.pick = (s.pick + 1) % count,
        Key::Command('p') => s.pick = (s.pick + count - 1) % count,
        Key::Enter => {
            submit_palette(s, tx);
            return true;
        }
        _ => return false,
    }
    if let Some(c) = s.matches().get(s.pick) {
        tx.scroll_into_view(format!("cmd-{}", c.id))
    }
    true
}

fn submit_palette(s: &mut State, tx: &mut Tx) {
    let typed = s.cmd.text.trim().to_owned();
    if matches!(typed.as_str(), ":q" | ":wq") {
        if s.save() {
            tx.quit()
        }
        return;
    }
    if let Some(search) = typed.strip_prefix('/') {
        s.vim.search = search.into();
        s.vim.find(&mut s.editor);
        s.palette = false;
        tx.focus("editor", true);
        return;
    }
    if let Some(ex) = typed.strip_prefix(':') {
        s.command(ex);
        tx.focus("editor", true);
        return;
    }
    if let Some(c) = s.matches().get(s.pick) {
        run_command(s, c.id, tx)
    } else {
        s.palette = false
    }
}

fn poll(s: &mut State, _: f64, _: &mut Tx) -> bool {
    let mut dirty = flows::poll(s);
    while let Ok((id, result)) = s.rx.try_recv() {
        s.jobs.remove(&id);
        s.results.insert(id, result);
        dirty = true
    }
    let stamp = modified();
    if stamp != s.modified
        && let Ok(d) = store::read()
    {
        let current = |d: &Data| {
            d.requests
                .iter()
                .find(|r| r.id == s.id)
                .map(|r| (r.source.clone(), r.name.clone(), r.collection.clone()))
        };
        let changed = current(&d) != current(&s.d) || s.id == 0 && !d.requests.is_empty();
        if !changed || s.id == 0 || s.save() {
            s.d = d;
            s.refresh_variables();
            s.modified = stamp;
            if changed {
                s.select(s.id)
            }
            dirty = true
        }
    }
    dirty
}

// ---------------------------------------------------------------- shared pieces

fn caption(v: impl Into<String>, color: Color) -> El {
    text(v.into()).font(kit().ty.text_small).color(color)
}

/// A borderless single-line field that only shows a surface while focused.
fn field(v: &TextEdit, hint: &str) -> El {
    let k = kit();
    text_input(v, k.ty.text_small)
        .single_line()
        .label(hint.to_owned())
        .py(6.)
        .w(0.)
        .grow(1.)
        .px(8.)
        .radius(k.radius.sm)
        .color(k.c.text_base)
        .fill(k.c.layer_01)
        .placeholder(hint.to_owned(), k.c.text_faint)
        .focus_border(k.c.border_focus)
}

/// `key label · key label`, key in base text and label muted, as OpenCode's footers do.
fn hints(items: &[(&str, &str)]) -> El {
    let k = kit();
    let mut line = row().center_y().gap(6.);
    for (i, (key, what)) in items.iter().enumerate() {
        if i > 0 {
            line = line.child(caption("·", k.c.text_faint));
        }
        line = line
            .child(caption(*key, k.c.text_base))
            .child(caption(*what, k.c.text_muted));
    }
    line
}

fn button(v: &str, f: impl Fn(&mut State) + 'static) -> El {
    rune_kit::Button::new(v)
        .control_size(rune_kit::ControlSize::Small)
        .on_press(f)
        .build(kit())
}

// ---------------------------------------------------------------- chrome

fn header(s: &State) -> El {
    let k = kit();
    let mut tabs = row()
        .key("pages")
        .role("tablist")
        .label("Pages")
        .h_full()
        .gap(4.);
    for (i, (page, name)) in PAGES.into_iter().enumerate() {
        let active = s.page == page;
        tabs = tabs.child(
            col()
                .key(format!("page-{i}"))
                .role("tab")
                .label(name)
                .focus_selected(active)
                .h_full()
                .px(10.)
                .on_press(move |s: &mut State| {
                    if s.page != Page::Environments || s.commit_active_variables() {
                        s.page = page;
                    }
                })
                .child(el().grow(1.))
                .child(
                    text(name)
                        .font(if active {
                            k.ty.text_small_medium
                        } else {
                            k.ty.text_small
                        })
                        .color(if active {
                            k.c.text_base
                        } else {
                            k.c.text_muted
                        }),
                )
                .child(el().grow(1.))
                .child(el().w_full().h(2.).radius(1.).fill(if active {
                    k.c.text_base
                } else {
                    Color::TRANSPARENT
                })),
        );
    }
    let env = row()
        .center_y()
        .gap(7.)
        .px(10.)
        .h(26.)
        .radius(k.radius.sm)
        .fill(k.c.layer_01)
        .hover(k.c.layer_02)
        .on_press(|s: &mut State| s.page = Page::Environments)
        .child(el().size(6., 6.).radius(3.).fill(if s.d.active.is_empty() {
            k.c.text_faint
        } else {
            paint(0x9ee77a)
        }))
        .child(caption(
            if s.d.active.is_empty() {
                "no environment"
            } else {
                s.d.active.as_str()
            },
            if s.d.active.is_empty() {
                k.c.text_muted
            } else {
                k.c.text_base
            },
        ));
    row()
        .w_full()
        .h(40.)
        .px(14.)
        .gap(18.)
        .center_y()
        .child(text("curlman").font(k.ty.body_medium).color(k.c.text_base))
        .child(tabs)
        .child(el().grow(1.))
        .child(env)
}

fn footer(s: &State) -> El {
    let k = kit();
    let show_mode =
        s.page == Page::Requests && s.pane == Pane::Editor && s.builder.is_none() && !s.palette;
    let mut footer = row().w_full().h(30.).px(14.).gap(12.).center_y();
    if show_mode {
        footer = footer.child(
            row()
                .h(18.)
                .px(7.)
                .center()
                .radius(k.radius.xs)
                .fill(if s.vim.insert {
                    paint(0x9ee77a)
                } else {
                    k.c.bg_accent
                })
                .child(
                    text(s.vim.mode())
                        .font(k.ty.text_xsmall_medium)
                        .color(k.c.text_inverse),
                ),
        );
    }
    let left = if s.leader {
        caption("space …  d delete · c cancel", k.c.text_base)
    } else if !s.notice.is_empty() {
        caption(&s.notice, paint(0xf5a742))
    } else if let Some(progress) = flows::progress(s) {
        caption(progress, k.c.text_muted)
    } else if let Some(builder) = s.builder.as_ref().filter(|_| s.page == Page::Requests) {
        caption(builder.counts(), k.c.text_muted)
    } else {
        caption("autosaved", k.c.text_faint)
    };
    footer
        .child(left.truncate().w(0.).grow(1.))
        .child(hints(match s.page {
            Page::Requests if builder::name_is_open(s) => &[
                ("enter", "save"),
                ("ctrl+enter", "save and run"),
                ("esc", "cancel"),
            ],
            Page::Requests if s.builder.is_some() => &[
                ("j/k", "requests"),
                ("h/l", "steps"),
                ("space/enter", "add"),
                ("p/n", "parallel/next"),
                ("shift+j/k", "move step"),
                ("d/u", "remove/undo"),
                ("f", "finish"),
                ("esc", "cancel"),
            ],
            Page::Requests => match s.pane {
                Pane::Editor => &[
                    ("ctrl+enter", "send"),
                    ("ctrl+k/l", "list/response"),
                    ("ctrl+tab", "tabs"),
                    ("ctrl+p", "commands"),
                ],
                Pane::List => &[
                    ("j/k", "move"),
                    ("enter", "edit"),
                    ("ctrl+j", "editor"),
                    ("ctrl+p", "commands"),
                ],
                Pane::Response => &[
                    ("h/l", "tabs"),
                    ("j/k", "scroll"),
                    ("d/u", "half page"),
                    ("g/G", "top/bottom"),
                    ("ctrl+k/h", "list/editor"),
                ],
            },
            Page::Environments if !s.d.profiles.contains_key(&s.d.active) => {
                if s.d.profiles.is_empty() {
                    &[("enter / n", "new env"), ("esc", "back")]
                } else {
                    &[
                        ("h/l", "environment"),
                        ("enter / n", "new env"),
                        ("esc", "back"),
                    ]
                }
            }
            Page::Environments => &[
                ("j/k", "variable"),
                ("h/l", "environment"),
                ("enter", "edit"),
                ("a", "add"),
                ("n", "new env"),
                ("esc", "back"),
            ],
            Page::Flows => &[
                ("j/k", "move"),
                ("h/l", "pane"),
                ("a", "add step"),
                ("n", "new flow"),
                ("ctrl+enter", "run"),
                ("ctrl+p", "commands"),
            ],
            Page::History => &[
                ("j/k", "move"),
                ("enter", "open request"),
                ("ctrl+shift+h/l", "pages"),
                ("esc", "back"),
            ],
        }))
}

fn palette(s: &State) -> El {
    let k = kit();
    let items = s.matches();
    let mut list = col().w_full().gap(1.);
    let mut group = "";
    for (i, c) in items.iter().enumerate() {
        if c.group != group {
            group = c.group;
            list = list.child(
                row()
                    .h(28.)
                    .px(14.)
                    .center_y()
                    .child(caption(group, k.c.text_faint)),
            );
        }
        let active = i == s.pick;
        let id = c.id;
        let mut line = row()
            .key(format!("cmd-{id}"))
            .role("option")
            .label(c.title)
            .h(30.)
            .px(14.)
            .center_y()
            .radius(k.radius.sm)
            .fill(if active {
                k.c.layer_03
            } else {
                Color::TRANSPARENT
            })
            .hover(k.c.layer_02)
            .on_press(move |s: &mut State, tx: &mut Tx| run_command(s, id, tx))
            .child(
                text(c.title)
                    .font(k.ty.text_small)
                    .color(if active {
                        k.c.text_base
                    } else {
                        k.c.text_muted
                    })
                    .grow(1.),
            )
            .child(caption(s.binding(c.id, c.key), k.c.text_faint));
        if active {
            line = line.child(
                el().absolute(0., 7.)
                    .size(2., 16.)
                    .radius(1.)
                    .fill(k.c.text_accent),
            );
        }
        list = list.child(line)
    }
    if items.is_empty() {
        list = list.child(row().h(34.).px(14.).center_y().child(caption(
            "No matching command · :w :q /search also work",
            k.c.text_faint,
        )));
    }
    // Rows are 30pt plus 1pt gap, group headers 28pt; cap it so the panel never overflows.
    let groups = items
        .iter()
        .enumerate()
        .filter(|(i, c)| *i == 0 || items[i - 1].group != c.group)
        .count();
    let rows = if items.is_empty() {
        35.
    } else {
        items.len() as f32 * 31. + groups as f32 * 29.
    };
    let list_h = (rows + 8.).min(380.);
    let input = text_input(&s.cmd, k.ty.body)
        .single_line()
        .key("command")
        .label("Command")
        .w_full()
        .py(11.)
        .px(14.)
        .color(k.c.text_base)
        .placeholder("Search commands", k.c.text_faint)
        .on_edit(|s: &mut State| &mut s.cmd)
        .on_input_change(|s: &mut State, _| s.pick = 0)
        .on_key_preview(palette_key);
    let panel = col()
        .w(560.)
        .radius(k.radius.lg)
        .fill(k.c.bg_base)
        .border(1., k.c.border_muted)
        .padding(6.)
        .child(
            row()
                .w_full()
                .center_y()
                .child(input.grow(1.))
                .child(caption("esc", k.c.text_faint).pr(12.)),
        )
        .child(el().h(1.).w_full().fill(k.c.border_muted))
        .child(list.scroll(ScrollSpec::default()).h(list_h).pt(4.));
    col()
        .absolute(0., 0.)
        .w_full()
        .h_full()
        .fill(Color::BLACK.alpha(0.55))
        .on_press(|s: &mut State| s.palette = false)
        .items_center()
        .pt(110.)
        .child(panel.on_press(|_: &mut State| {}))
}

// ---------------------------------------------------------------- pages

fn editor(s: &State) -> El {
    let k = kit();
    let normal = !s.vim.insert;
    let head = row()
        .w_full()
        .h(40.)
        .px(8.)
        .gap(6.)
        .center_y()
        .child(
            field(&s.name, "Untitled")
                .key("name")
                .fill(Color::TRANSPARENT)
                .on_edit(|s: &mut State| &mut s.name)
                .on_input_change(|s: &mut State, _| {
                    s.save();
                }),
        )
        .child(
            field(&s.group, "Collection")
                .key("group")
                .w(160.)
                .min_w(160.)
                .grow(0.)
                .color(k.c.text_muted)
                .fill(Color::TRANSPARENT)
                .on_edit(|s: &mut State| &mut s.group)
                .on_input_change(|s: &mut State, _| {
                    s.save();
                }),
        );
    let code = CodeEditor::new(&s.editor)
        .key("editor")
        .label("Request editor")
        .language("bash")
        .placeholder("curl https://api.example.com/users | jq '.[0]'")
        .wrap_anywhere(true)
        .plain()
        .padding(12., 10.)
        .highlight_active_line(true)
        .auto_close_pairs(false)
        .caret_style(if normal {
            CaretStyle::new().width(8.).radius(1.)
        } else {
            CaretStyle::new()
        })
        .caret_blink(!normal)
        .on_edit(|s: &mut State| &mut s.editor)
        .on_change(|s: &mut State, _: &mut Tx| {
            s.save();
        })
        .on_focus_change(|s: &mut State, focused: bool, _: &mut Tx| {
            if focused {
                s.pane = Pane::Editor
            }
        })
        .on_key(editor_key)
        .build(code_kit());
    let mut pane = col()
        .min_w(0.)
        .min_h(0.)
        .radius(k.radius.md)
        .fill(k.c.bg_base)
        .child(head)
        .child(el().h(1.).w_full().fill(k.c.border_muted))
        .child(
            col()
                .w_full()
                .grow(1.)
                .min_h(0.)
                .child(code.w_full())
                .scroll(ScrollSpec::default()),
        );
    if let Ok(p) = curlman_core::dsl::parse(&s.editor.text, None)
        && !p.warnings.is_empty()
    {
        pane = pane.child(
            row()
                .w_full()
                .px(12.)
                .py(8.)
                .fill(paint(0xf5a742).alpha(0.08))
                .child(
                    caption(
                        format!("Warning · {}", p.warnings.join(", ")),
                        paint(0xf5a742),
                    )
                    .wrap(),
                ),
        )
    }
    pane
}

fn requests_page(s: &State) -> El {
    if let Some(draft) = &s.builder {
        return builder::view(s, draft);
    }
    let k = kit();
    let gap = || el().radius(2.).hover(k.c.border_base);
    col()
        .w_full()
        .h(0.)
        .grow(1.)
        .px(10.)
        .child(
            outline(requests::list(s), s.pane == Pane::List)
                .h(0.)
                .grow(s.height),
        )
        .child(gap().w_full().h(6.).on_drag(|s: &mut State, d, _| {
            if d.data == 0. {
                d.data = s.height
            }
            s.height = (d.data + d.dy / 800.).clamp(0.15, 0.65)
        }))
        .child(
            row()
                .w_full()
                .h(0.)
                .grow(1. - s.height)
                .child(
                    outline(editor(s), s.pane == Pane::Editor)
                        .w(0.)
                        .grow(s.width),
                )
                .child(gap().w(6.).h_full().on_drag(|s: &mut State, d, _| {
                    if d.data == 0. {
                        d.data = s.width
                    }
                    s.width = (d.data + d.dx / 1200.).clamp(0.25, 0.7)
                }))
                .child(
                    outline(response::pane(s), s.pane == Pane::Response)
                        .w(0.)
                        .grow(1. - s.width),
                ),
        )
}

/// The focused pane gets a quiet outline; the others none.
fn outline(pane: El, focused: bool) -> El {
    let k = kit();
    pane.radius(k.radius.md).border(
        1.,
        if focused {
            k.c.border_strong
        } else {
            Color::TRANSPARENT
        },
    )
}

fn section(title: &str, body: El) -> El {
    let k = kit();
    col()
        .w_full()
        .gap(10.)
        .child(
            text(title.to_owned())
                .font(k.ty.text_small_medium)
                .color(k.c.text_muted),
        )
        .child(body)
}

fn environments_page(s: &State) -> El {
    let k = kit();
    let mut profiles = row().gap(4.).center_y().flex_wrap();
    for name in s.d.profiles.keys() {
        let active = *name == s.d.active;
        let n = name.clone();
        profiles = profiles.child(
            row()
                .key(format!("env-profile-{name}"))
                .role("radio")
                .label(name.clone())
                .checked(active)
                .h(28.)
                .px(12.)
                .center()
                .radius(k.radius.sm)
                .fill(if active {
                    k.c.layer_03
                } else {
                    Color::TRANSPARENT
                })
                .hover(k.c.layer_02)
                .on_press(move |s: &mut State, tx: &mut Tx| {
                    s.switch_profile(&n, tx);
                })
                .child(
                    text(name.clone())
                        .font(if active {
                            k.ty.text_small_medium
                        } else {
                            k.ty.text_small
                        })
                        .color(if active {
                            k.c.text_base
                        } else {
                            k.c.text_muted
                        }),
                ),
        );
    }
    profiles = profiles
        .child(
            field(&s.profile, "New environment")
                .key("env-new")
                .w(180.)
                .min_w(180.)
                .grow(0.)
                .on_edit(|s: &mut State| &mut s.profile)
                .on_key_preview(field_key)
                .on_submit(create_env),
        )
        .child(
            rune_kit::Button::new("Create")
                .control_size(rune_kit::ControlSize::Small)
                .on_press(create_env)
                .build(k)
                .key("env-create")
                .focusable(true),
        );
    let mut vars = col().w_full();
    for (i, key) in s.d.keys.iter().enumerate() {
        let id = (s.d.active.clone(), key.clone());
        let secret = s.d.secrets.contains(key);
        let Some(draft) = s.variable_values.get(&id) else {
            continue;
        };
        let (edit_id, change_id, focus_id, submit_id) = (id.clone(), id.clone(), id.clone(), id);
        let placeholder = if secret {
            "••••••"
        } else {
            "Value"
        };
        let value = text_input(&draft.edit, k.ty.text_small)
            .single_line()
            .key(format!("env-value-{key}"))
            .label(format!("Value for {key}"))
            .w(0.)
            .grow(1.)
            .py(6.)
            .color(k.c.text_base)
            .placeholder(placeholder.to_owned(), k.c.text_faint)
            .on_edit_opt(rune::edit_access_opt(move |s: &mut State| {
                s.variable_values
                    .get_mut(&edit_id)
                    .map(|draft| &mut draft.edit)
            }))
            .on_input_change(move |s: &mut State, _| {
                if let Some(draft) = s.variable_values.get_mut(&change_id) {
                    draft.dirty = true;
                }
            })
            .on_focus_change(move |s: &mut State, focused, _| {
                if focused {
                    s.variable_pick = Some(focus_id.1.clone());
                } else {
                    s.commit_variable(&focus_id);
                }
            })
            .on_key_preview(field_key)
            .on_submit(move |s: &mut State, tx| {
                if s.commit_variable(&submit_id) {
                    tx.blur();
                }
            });
        let selected = s.variable_pick.as_ref() == Some(key);
        vars = vars.child(
            row()
                .key(format!("var-{i}"))
                .w_full()
                .h(32.)
                .px(12.)
                .gap(16.)
                .center_y()
                .fill(if selected {
                    k.c.layer_03
                } else if i % 2 == 0 {
                    k.c.layer_01
                } else {
                    Color::TRANSPARENT
                })
                .child(
                    text(format!("${{{key}}}"))
                        .font(k.ty.mono)
                        .color(paint(0x7699fe))
                        .w(220.)
                        .min_w(220.)
                        .truncate(),
                )
                .child(if secret { value.secure() } else { value })
                .child(row().w(56.).min_w(56.).center_y().child(if secret {
                    caption("keyring", k.c.text_faint)
                } else {
                    el()
                }))
                .child(
                    el().absolute(0., 6.)
                        .size(2., 20.)
                        .radius(1.)
                        .fill(if selected {
                            k.c.text_accent
                        } else {
                            Color::TRANSPARENT
                        }),
                ),
        )
    }
    if s.d.keys.is_empty() {
        vars = vars.child(caption(
            "No variables yet · reference them as ${NAME} in requests",
            k.c.text_faint,
        ));
    }
    let val = field(&s.value, "Value")
        .key("env-value")
        .on_edit(|s: &mut State| &mut s.value)
        .on_key_preview(field_key)
        .on_submit(set_var);
    let editor = row()
        .w_full()
        .gap(8.)
        .center_y()
        .child(
            field(&s.key, "Key")
                .key("env-key")
                .w(220.)
                .min_w(220.)
                .grow(0.)
                .on_edit(|s: &mut State| &mut s.key)
                .on_key_preview(field_key)
                .on_submit(|_: &mut State, tx: &mut Tx| tx.focus("env-value", true)),
        )
        .child(if s.secret || s.d.secrets.contains(&s.key.text) {
            val.secure()
        } else {
            val
        })
        .child(
            rune_kit::Checkbox::new(s.secret)
                .label("Store in keyring")
                .on_toggle(|s: &mut State| {
                    s.secret = !s.secret;
                    s.value.set_secure(s.secret)
                })
                .build(k),
        )
        .child(
            rune_kit::Button::new("Add variable")
                .control_size(rune_kit::ControlSize::Small)
                .on_press(set_var)
                .build(k),
        );
    let root = row()
        .w_full()
        .gap(8.)
        .center_y()
        .child(
            field(&s.path, "Directory")
                .on_edit(|s: &mut State| &mut s.path)
                .on_key_preview(field_key),
        )
        .child(button("Apply", |s| {
            let p = s.path.text.clone();
            s.update(|d| {
                let path = std::fs::canonicalize(p)?;
                ensure!(path.is_dir(), "choose a directory");
                d.root = Some(path);
                Ok(())
            });
        }));
    let variables = if s.d.profiles.contains_key(&s.d.active) {
        section(
            &format!("VARIABLES · {}", s.d.active),
            col()
                .w_full()
                .gap(10.)
                .child(vars.radius(k.radius.sm))
                .child(editor),
        )
    } else {
        let message = if s.d.profiles.is_empty() {
            "Create an environment to set variable values."
        } else {
            "Select or create an environment to set variable values."
        };
        let mut details = col()
            .w_full()
            .gap(8.)
            .child(caption(message, k.c.text_muted));
        let count = s.d.keys.len();
        if count > 0 {
            let keys = if count == 1 {
                "1 variable key is shared across environments.".to_owned()
            } else {
                format!("{count} variable keys are shared across environments.")
            };
            details = details.child(caption(keys, k.c.text_faint));
        }
        section("NO ACTIVE ENVIRONMENT", details)
    };
    page(
        col()
            .w_full()
            .max_w(860.)
            .gap(28.)
            .child(section("ENVIRONMENT", profiles))
            .child(variables)
            .child(section(
                "FILE ACCESS ROOT · @file and -T read only inside this folder",
                root,
            )),
    )
}

/// "12s ago", "5m ago", "3h ago", "2d ago" from a Unix timestamp.
fn ago(stamp: &str) -> String {
    let Ok(then) = stamp.parse::<u64>() else {
        return stamp.to_owned();
    };
    let now = SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map_or(then, |d| d.as_secs());
    let d = now.saturating_sub(then);
    match d {
        0..60 => format!("{d}s ago"),
        60..3600 => format!("{}m ago", d / 60),
        3600..86400 => format!("{}h ago", d / 3600),
        _ => format!("{}d ago", d / 86400),
    }
}

fn history_page(s: &State) -> El {
    let k = kit();
    let mut list = col().w_full();
    // Newest first, as the store keeps it.
    for (i, line) in s.d.history.iter().enumerate() {
        let parts: Vec<&str> = line.split("   ").map(str::trim).collect();
        let (stamp, status, rest) = match parts.as_slice() {
            [stamp, status, rest @ ..] => (*stamp, *status, rest.to_vec()),
            _ => ("", "", vec![line.as_str()]),
        };
        let color = match status.parse::<u16>() {
            Ok(200..400) => paint(0x9ee77a),
            Ok(_) | Err(_) if !status.is_empty() => paint(0xef6c6c),
            _ => k.c.text_muted,
        };
        let selected = i == s.hist;
        let mut row_el = row()
            .key(format!("hist-{i}"))
            .w_full()
            .h(32.)
            .px(12.)
            .gap(16.)
            .center_y()
            .fill(if selected {
                k.c.layer_03
            } else if i % 2 == 0 {
                k.c.layer_01
            } else {
                Color::TRANSPARENT
            })
            .hover(k.c.layer_02)
            .on_press(move |s: &mut State| s.hist = i)
            .child(caption(ago(stamp), k.c.text_muted).w(70.))
            .child(
                text(status.to_owned())
                    .font(k.ty.text_small_medium)
                    .color(color)
                    .w(56.),
            );
        let (metrics, target) = match rest.as_slice() {
            [ms, bytes, target] => (format!("{ms}  ·  {bytes}"), *target),
            [target] => (String::new(), *target),
            other => (String::new(), other.last().copied().unwrap_or("")),
        };
        row_el = row_el
            .child(
                text(metrics)
                    .font(k.ty.mono)
                    .color(k.c.text_muted)
                    .w(170.)
                    .truncate(),
            )
            .child(
                text(target.to_owned())
                    .font(k.ty.text_small)
                    .color(k.c.text_base)
                    .grow(1.)
                    .truncate(),
            );
        if selected {
            row_el = row_el.child(
                el().absolute(0., 6.)
                    .size(2., 20.)
                    .radius(1.)
                    .fill(k.c.text_accent),
            );
        }
        list = list.child(row_el)
    }
    if s.d.history.is_empty() {
        list = list.child(caption("Nothing sent yet", k.c.text_faint));
    }
    page(
        col()
            .w_full()
            .max_w(1100.)
            .gap(10.)
            .child(
                row()
                    .w_full()
                    .center_y()
                    .child(
                        text("HISTORY")
                            .font(k.ty.text_small_medium)
                            .color(k.c.text_muted)
                            .grow(1.),
                    )
                    .child(button("Clear history", |s| s.command("ClearHistory"))),
            )
            .child(flows::history(s))
            .child(list.radius(k.radius.sm)),
    )
}

fn page(content: El) -> El {
    let k = kit();
    col().w_full().h(0.).grow(1.).px(10.).child(
        col()
            .w_full()
            .h_full()
            .radius(k.radius.md)
            .fill(k.c.bg_base)
            .items_center()
            .child(content.px(28.).py(24.))
            .scroll(ScrollSpec::default()),
    )
}

fn view(s: &State, cx: &mut Cx<State>) -> El {
    cx.press_on_return();
    let k = kit();
    let body = match s.page {
        Page::Requests => requests_page(s),
        Page::Environments => environments_page(s),
        Page::History => history_page(s),
        Page::Flows => flows::page(s),
    };
    let mut root = col()
        .w_full()
        .h_full()
        .fill(k.c.bg_deep)
        .child(header(s).key("header"))
        .child(body.key(match s.page {
            Page::Requests if s.builder.is_some() => "page-flow-builder",
            Page::Requests => "page-requests",
            Page::Environments => "page-environments",
            Page::History => "page-history",
            Page::Flows => "page-flows",
        }))
        .child(footer(s).key("footer"));
    if s.palette {
        root = root.child(palette(s).key("palette"))
    }
    root
}

// WSL exposes the Windows GPU through /dev/dxg. Rune's Linux backend
// still needs a Vulkan ICD. Leave explicit backend and driver choices alone.
#[cfg(target_os = "linux")]
fn wsl_without_vulkan() -> bool {
    use std::{env, path::PathBuf};
    if env::var_os("WSL_DISTRO_NAME").is_none()
        || [
            "RUNE_CPU_FIRST",
            "RUNE_GPU_BACKEND",
            "VK_DRIVER_FILES",
            "VK_ICD_FILENAMES",
            "VK_ADD_DRIVER_FILES",
        ]
        .iter()
        .any(|key| env::var_os(key).is_some())
    {
        return false;
    }
    let mut roots = vec![PathBuf::from("/etc"), PathBuf::from("/usr/local/etc")];
    for (key, default) in [
        ("XDG_DATA_DIRS", "/usr/local/share:/usr/share"),
        ("XDG_CONFIG_DIRS", "/etc/xdg"),
    ] {
        roots.extend(env::split_paths(
            &env::var_os(key).unwrap_or_else(|| default.into()),
        ));
    }
    if let Some(home) = env::var_os("HOME") {
        for (key, default) in [
            ("XDG_DATA_HOME", ".local/share"),
            ("XDG_CONFIG_HOME", ".config"),
        ] {
            roots.push(
                env::var_os(key)
                    .map(PathBuf::from)
                    .unwrap_or_else(|| PathBuf::from(&home).join(default)),
            );
        }
    }
    !roots.iter().any(|dir| {
        dir.join("vulkan/icd.d")
            .read_dir()
            .into_iter()
            .flatten()
            .flatten()
            .any(|entry| entry.path().extension().is_some_and(|ext| ext == "json"))
    })
}

pub fn launch() {
    let app = rune::App::new(AppSpec {
        min_size: Some((980., 650.)),
        fonts: rune_theme_opencode::FONTS,
        families: rune_theme_opencode::FAMILIES,
        setup: Some(|_, wake| {
            thread::spawn(move || {
                loop {
                    thread::sleep(Duration::from_millis(350));
                    wake()
                }
            });
        }),
        poll: Some(poll),
        on_key: Some(app_key),
        ..AppSpec::new("Curlman", (1240., 820.), init, view)
    });
    #[cfg(target_os = "linux")]
    let app = if wsl_without_vulkan() {
        eprintln!(
            "Curlman: WSL has no Vulkan driver configured. Using CPU rendering. See README for GPU setup."
        );
        app.cpu_first(rune::CpuFirst::Only)
    } else {
        app
    };
    app.run()
}
