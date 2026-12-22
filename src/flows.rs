use super::*;
use curlman_core::flow::{
    self, Flow, OccurrenceId, OccurrenceSummary, Outcome, Progress, Run, RunControl, RunSummary,
    Step,
};
use std::collections::{BTreeMap, BTreeSet};

const OK: u32 = 0x9ee77a;
const WARNING: u32 = 0xf5a742;
const ERROR: u32 = 0xef6c6c;
const ACTIVE: u32 = 0x7699fe;

#[derive(Default)]
pub(super) struct FlowUi {
    selected: Option<u64>,
    step: usize,
    member: usize,
    detail_focus: bool,
    results: bool,
    edit: Edit,
    name: TextEdit,
    iterations: TextEdit,
    concurrency: TextEdit,
    edit_base: Option<Flow>,
    search: TextEdit,
    run: Option<Box<Run>>,
    active: Option<Active>,
    occurrence: usize,
    response_tab: usize,
    history: Option<(u64, usize)>,
    validation_stamp: Option<(u64, Option<SystemTime>)>,
    validation: Option<Result<Vec<String>, String>>,
}

#[derive(Clone, Copy, Default, PartialEq, Eq)]
enum Edit {
    #[default]
    None,
    Settings,
    Environment,
    AddStep,
    AddMember,
    AddToFlow(u64),
    Delete,
}

struct Active {
    id: u64,
    name: String,
    total: usize,
    control: Arc<RunControl>,
    events: mpsc::Receiver<Event>,
    live: BTreeMap<OccurrenceId, OccurrenceSummary>,
    cancelled_blocks: BTreeSet<(usize, usize)>,
}

enum Event {
    Occurrence(OccurrenceSummary),
    Done(Option<Box<Run>>, Option<String>),
}

fn selected(s: &State) -> Option<&Flow> {
    s.d.flows
        .iter()
        .find(|flow| Some(flow.id) == s.flow.selected)
        .or_else(|| s.d.flows.first())
}

pub(super) fn select(s: &mut State, id: u64) {
    s.flow.selected = Some(id);
    s.flow.step = 0;
    s.flow.member = 0;
    s.flow.detail_focus = false;
    s.flow.results = s.flow.active.as_ref().is_some_and(|r| r.id == id);
    s.flow.occurrence = 0;
    s.flow.edit = Edit::None;
}

pub(super) fn add_request(s: &mut State, id: u64) {
    s.page = Page::Flows;
    s.flow.results = false;
    s.flow.edit = Edit::AddToFlow(id);
}

fn new_flow(s: &mut State, tx: &mut Tx) {
    s.flow.edit = Edit::None;
    builder::open(s, None);
    sync_focus(s, tx);
}

fn edit(s: &mut State, mode: Edit, tx: &mut Tx) {
    s.flow.edit = mode;
    s.flow.edit_base = selected(s).cloned();
    match mode {
        Edit::Settings => {
            let flow = s.flow.edit_base.clone().unwrap_or_default();
            s.flow.name = TextEdit::new(&flow.name);
            s.flow.iterations = TextEdit::new(flow.iterations.to_string());
            s.flow.concurrency = TextEdit::new(flow.concurrency.to_string());
            tx.focus("flow-name", true);
        }
        Edit::AddStep | Edit::AddMember => {
            s.flow.search = TextEdit::default();
            tx.focus("flow-request-search", true);
        }
        _ => {}
    }
}

pub(super) fn escape(s: &mut State, tx: &mut Tx) -> bool {
    if s.flow.edit == Edit::None {
        return false;
    }
    s.flow.edit = Edit::None;
    s.flow.edit_base = None;
    tx.blur();
    true
}

// Position-based edits must apply to the same flow version displayed in the pane.
fn update_flow(s: &mut State, original: Flow, f: impl FnOnce(&mut Flow)) -> bool {
    s.update(|d| {
        let current = d
            .flows
            .iter_mut()
            .find(|flow| flow.id == original.id)
            .context("Flow was deleted")?;
        ensure!(
            *current == original,
            "Flow changed externally · review the updated flow"
        );
        f(current);
        Ok(())
    })
}

fn save_settings(s: &mut State, tx: &mut Tx) {
    let name = s.flow.name.text.trim().to_owned();
    if name.is_empty() {
        s.notice = "Enter a flow name".into();
        return;
    }
    let count = |value: &TextEdit| value.text.trim().parse::<usize>().ok().filter(|n| *n > 0);
    let Some(iterations) = count(&s.flow.iterations) else {
        s.notice = "Iterations must be a positive integer".into();
        return;
    };
    let Some(concurrency) = count(&s.flow.concurrency) else {
        s.notice = "Concurrent iterations must be a positive integer".into();
        return;
    };
    if let Some(flow) = s.flow.edit_base.clone()
        && update_flow(s, flow, |flow| {
            flow.name = name;
            flow.iterations = iterations;
            flow.concurrency = concurrency;
        })
    {
        escape(s, tx);
    }
}

fn settings_key(s: &mut State, key: &KeyEvent, tx: &mut Tx) -> bool {
    match key.key {
        Key::Escape => escape(s, tx),
        Key::Enter => {
            save_settings(s, tx);
            true
        }
        _ => false,
    }
}

fn pick_request(s: &mut State, request: u64, tx: &mut Tx) {
    let Some(flow) = s.flow.edit_base.clone() else {
        return;
    };
    let mode = s.flow.edit;
    let at = s.flow.step.min(flow.steps.len().saturating_sub(1));
    if update_flow(s, flow, |flow| {
        if mode == Edit::AddMember
            && let Some(step) = flow.steps.get_mut(at)
        {
            step.requests.push(request);
        } else {
            let at = (at + 1).min(flow.steps.len());
            flow.steps.insert(
                at,
                Step {
                    requests: vec![request],
                    ..Step::default()
                },
            );
        }
    }) {
        let len = selected(s).map_or(0, |flow| flow.steps.len());
        if mode == Edit::AddMember {
            s.flow.member = selected(s)
                .and_then(|f| f.steps.get(at))
                .map_or(0, |step| step.requests.len().saturating_sub(1));
        } else {
            s.flow.step = (at + 1).min(len.saturating_sub(1));
            s.flow.member = 0;
        }
        s.flow.detail_focus = true;
        escape(s, tx);
        tx.scroll_into_view(step_key(s.flow.step));
    }
}

#[derive(Clone, Copy)]
enum Change {
    Earlier,
    Later,
    Duplicate,
    Remove,
    Merge,
    Split,
    ToggleFailure,
    MemberEarlier,
    MemberLater,
    MemberDuplicate,
    MemberRemove,
}

impl Change {
    fn apply(self, steps: &mut Vec<Step>, at: &mut usize, member: &mut usize) {
        let i = *at;
        let j = *member;
        match self {
            Self::Earlier if i > 0 => {
                steps.swap(i, i - 1);
                *at -= 1;
            }
            Self::Later if i + 1 < steps.len() => {
                steps.swap(i, i + 1);
                *at += 1;
            }
            Self::Duplicate => {
                steps.insert(i + 1, steps[i].clone());
                *at += 1;
            }
            Self::Remove => {
                steps.remove(i);
            }
            Self::Merge if i + 1 < steps.len() => {
                let next = steps.remove(i + 1);
                steps[i].requests.extend(next.requests);
                // The merged block keeps the stricter policy of its two source steps.
                steps[i].continue_on_error &= next.continue_on_error;
            }
            Self::Split => {
                let step = steps.remove(i);
                steps.splice(
                    i..i,
                    step.requests.into_iter().map(|request| Step {
                        requests: vec![request],
                        continue_on_error: step.continue_on_error,
                    }),
                );
                *at += j;
                *member = 0;
            }
            Self::ToggleFailure => steps[i].continue_on_error = !steps[i].continue_on_error,
            Self::MemberEarlier if j > 0 => {
                steps[i].requests.swap(j, j - 1);
                *member -= 1;
            }
            Self::MemberLater if j + 1 < steps[i].requests.len() => {
                steps[i].requests.swap(j, j + 1);
                *member += 1;
            }
            Self::MemberDuplicate if j < steps[i].requests.len() => {
                let id = steps[i].requests[j];
                steps[i].requests.insert(j + 1, id);
                *member += 1;
            }
            Self::MemberRemove if j < steps[i].requests.len() => {
                steps[i].requests.remove(j);
                if steps[i].requests.is_empty() {
                    steps.remove(i);
                }
            }
            _ => {}
        }
        *at = (*at).min(steps.len().saturating_sub(1));
        *member = (*member).min(
            steps
                .get(*at)
                .map_or(0, |step| step.requests.len().saturating_sub(1)),
        );
    }
}

fn change_step(s: &mut State, change: Change) {
    let Some(flow) = selected(s).cloned().filter(|flow| !flow.steps.is_empty()) else {
        return;
    };
    let mut at = s.flow.step.min(flow.steps.len() - 1);
    let mut member = s
        .flow
        .member
        .min(flow.steps[at].requests.len().saturating_sub(1));
    if update_flow(s, flow, |flow| {
        change.apply(&mut flow.steps, &mut at, &mut member)
    }) {
        s.flow.step = at;
        s.flow.member = member;
    }
}

fn step_key(at: usize) -> String {
    format!("flow-step-{at}")
}

pub(super) fn key(s: &mut State, key: &str, tx: &mut Tx) -> bool {
    if s.flow.edit != Edit::None {
        return false;
    }
    match key {
        "n" => new_flow(s, tx),
        "h" | "l" => s.flow.detail_focus = key == "l",
        "a" if selected(s).is_some() => {
            s.flow.results = false;
            edit(s, Edit::AddStep, tx);
        }
        "enter" if !s.flow.detail_focus => s.flow.detail_focus = true,
        "j" | "k" if !s.flow.detail_focus && !s.d.flows.is_empty() => {
            let i = selected(s)
                .and_then(|flow| s.d.flows.iter().position(|f| f.id == flow.id))
                .unwrap_or(0);
            let i = if key == "j" {
                (i + 1).min(s.d.flows.len() - 1)
            } else {
                i.saturating_sub(1)
            };
            let id = s.d.flows[i].id;
            select(s, id);
            tx.scroll_into_view(format!("flow-{id}"));
        }
        "j" | "k" if s.flow.results => {
            let len = result_count(s);
            s.flow.occurrence = if key == "j" {
                (s.flow.occurrence + 1).min(len.saturating_sub(1))
            } else {
                s.flow.occurrence.saturating_sub(1)
            };
            tx.scroll_into_view(format!("flow-result-{}", s.flow.occurrence));
        }
        "j" | "k" => {
            let len = selected(s).map_or(0, |flow| flow.steps.len());
            s.flow.step = if key == "j" {
                (s.flow.step + 1).min(len.saturating_sub(1))
            } else {
                s.flow.step.saturating_sub(1)
            };
            s.flow.member = 0;
            tx.scroll_into_view(step_key(s.flow.step));
        }
        _ => return false,
    }
    true
}

fn report(tx: &mpsc::Sender<Event>, progress: Progress) {
    if let Progress::RequestStarted(item) | Progress::RequestFinished(item) = progress {
        let _ = tx.send(Event::Occurrence(item));
    }
}

pub(super) fn run(s: &mut State) {
    let Some(flow) = selected(s).cloned() else {
        return;
    };
    if s.flow.active.is_some() {
        s.notice = "A flow is already running".into();
        return;
    }
    match flow::validate(&flow, &s.d) {
        Ok(_) => {}
        Err(error) => {
            s.notice = format!("{error:#}");
            return;
        }
    }
    let id = flow.id;
    let name = flow.name.clone();
    let total = flow
        .steps
        .iter()
        .map(|step| step.requests.len())
        .sum::<usize>()
        .saturating_mul(flow.iterations);
    let control = Arc::new(RunControl::default());
    let worker = control.clone();
    let (tx, events) = mpsc::channel();
    thread::spawn(move || {
        let result = flow::run_controlled(&flow, None, &worker, |progress| report(&tx, progress));
        let (run, error) = match result {
            Ok(run) => (Some(Box::new(run)), None),
            Err(error) => (None, Some(format!("{error:#}"))),
        };
        let _ = tx.send(Event::Done(run, error));
    });
    s.flow.active = Some(Active {
        id,
        name,
        total,
        control,
        events,
        live: BTreeMap::new(),
        cancelled_blocks: BTreeSet::new(),
    });
    s.flow.results = true;
    s.flow.detail_focus = true;
    s.flow.occurrence = 0;
    s.flow.edit = Edit::None;
    s.notice.clear();
}

fn restart(s: &mut State, resume: bool) {
    if s.flow.active.is_some() {
        return;
    }
    let Some(mut run) = s.flow.run.take() else {
        return;
    };
    let id = run.summary.flow_id;
    let name = run.summary.flow_name.clone();
    let control = Arc::new(RunControl::default());
    let worker = control.clone();
    let (tx, events) = mpsc::channel();
    thread::spawn(move || {
        let report = |progress| report(&tx, progress);
        let result = if resume {
            run.resume_controlled(&worker, report)
        } else {
            run.retry_controlled(&worker, report)
        };
        let _ = tx.send(Event::Done(
            Some(run),
            result.err().map(|error| format!("{error:#}")),
        ));
    });
    s.flow.active = Some(Active {
        id,
        name,
        total: 0,
        control,
        events,
        live: BTreeMap::new(),
        cancelled_blocks: BTreeSet::new(),
    });
    s.flow.occurrence = 0;
    s.notice.clear();
}

pub(super) fn cancel(s: &mut State) {
    if let Some(active) = &s.flow.active {
        active.control.cancel_all();
    }
}

pub(super) fn poll(s: &mut State) -> bool {
    let stamp = selected(s).map(|flow| (flow.id, s.modified));
    let mut dirty = s.flow.validation_stamp != stamp;
    if dirty {
        s.flow.validation = selected(s)
            .map(|flow| flow::validate(flow, &s.d).map_err(|error| format!("{error:#}")));
        s.flow.validation_stamp = stamp;
    }
    let Some(active) = &mut s.flow.active else {
        return dirty;
    };
    let mut done = None;
    loop {
        match active.events.try_recv() {
            Ok(Event::Occurrence(item)) => {
                active.live.insert(item.id, item);
            }
            Ok(Event::Done(run, error)) => {
                done = Some((run, error));
            }
            Err(mpsc::TryRecvError::Disconnected) => {
                if done.is_none() {
                    done = Some((None, Some("Flow worker ended unexpectedly".into())));
                }
                break;
            }
            Err(mpsc::TryRecvError::Empty) => break,
        }
        dirty = true;
    }
    if let Some((run, error)) = done {
        if let Some(run) = run {
            s.flow.run = Some(run);
        }
        if let Some(error) = error {
            s.notice = error;
        }
        s.flow.active = None;
        dirty = true;
    }
    dirty
}

pub(super) fn progress(s: &State) -> Option<String> {
    let active = s.flow.active.as_ref()?;
    let running = active
        .live
        .values()
        .filter(|item| item.outcome == Outcome::Running)
        .count();
    let finished = active.live.len() - running;
    let status = if active.control.is_cancelled() {
        "cancelling"
    } else {
        "running"
    };
    let count = if active.total == 0 {
        finished.to_string()
    } else {
        format!("{finished}/{}", active.total)
    };
    Some(format!(
        "{} · {status} · {count} finished · {running} active",
        active.name
    ))
}

fn active(s: &State) -> Option<&Active> {
    let id = selected(s)?.id;
    s.flow.active.as_ref().filter(|run| run.id == id)
}

fn completed(s: &State) -> Option<&Run> {
    let id = selected(s)?.id;
    s.flow
        .run
        .as_deref()
        .filter(|run| run.summary.flow_id == id)
}

fn result_count(s: &State) -> usize {
    active(s)
        .map(|run| run.live.len())
        .or_else(|| completed(s).map(|run| run.results.len()))
        .unwrap_or(0)
}

fn panel() -> El {
    let k = kit();
    col()
        .min_w(0.)
        .min_h(0.)
        .fill(k.c.bg_base)
        .radius(k.radius.md)
}

fn line() -> El {
    el().w_full().h(1.).fill(kit().c.border_muted)
}

fn title(name: &str) -> El {
    text(name.to_owned())
        .font(kit().ty.text_small_medium)
        .color(kit().c.text_base)
}

fn action(label: &str, handler: impl Fn(&mut State, &mut Tx) + 'static) -> El {
    rune_kit::Button::new(label)
        .control_size(rune_kit::ControlSize::Small)
        .on_press(handler)
        .build(kit())
}

fn tab(label: &str, active: bool, handler: impl Fn(&mut State) + 'static) -> El {
    let k = kit();
    col()
        .role("tab")
        .label(label.to_owned())
        .focusable(true)
        .focus_selected(active)
        .h_full()
        .px(9.)
        .on_press(handler)
        .child(el().grow(1.))
        .child(caption(
            label,
            if active {
                k.c.text_base
            } else {
                k.c.text_muted
            },
        ))
        .child(el().grow(1.))
        .child(el().h(2.).w_full().radius(1.).fill(if active {
            k.c.text_base
        } else {
            Color::TRANSPARENT
        }))
}

fn choice(label: String, current: bool) -> El {
    let k = kit();
    row()
        .role("button")
        .label(label.clone())
        .focusable(true)
        .focus_selected(current)
        .center_y()
        .w_full()
        .h(34.)
        .gap(10.)
        .px(10.)
        .radius(k.radius.sm)
        .fill(if current {
            k.c.layer_03
        } else {
            Color::TRANSPARENT
        })
        .hover(k.c.layer_02)
        .child(
            caption(
                label,
                if current {
                    k.c.text_base
                } else {
                    k.c.text_muted
                },
            )
            .truncate()
            .w(0.)
            .grow(1.),
        )
}

fn library(s: &State, id: Option<u64>) -> El {
    let k = kit();
    let mut rows = col().w_full().padding(6.).gap(2.);
    for flow in &s.d.flows {
        let flow_id = flow.id;
        let active = id == Some(flow_id);
        let count = flow.steps.len();
        let status = if s.flow.active.as_ref().is_some_and(|run| run.id == flow_id) {
            "Running".to_owned()
        } else if flow.local_only {
            "Local".to_owned()
        } else {
            count.to_string()
        };
        rows = rows.child(
            choice(flow.name.clone(), active)
                .key(format!("flow-{flow_id}"))
                .on_press(move |s: &mut State| select(s, flow_id))
                .child(caption(
                    status,
                    if active {
                        k.c.text_base
                    } else {
                        k.c.text_faint
                    },
                )),
        );
        if s.d.pending_flow_deletions.contains(&flow_id) {
            rows = rows.child(
                col()
                    .gap(4.)
                    .padding(6.)
                    .w_full()
                    .fill(paint(WARNING).alpha(0.08))
                    .child(caption("Agent requested deletion", paint(WARNING)).wrap())
                    .child(
                        row()
                            .flex_wrap()
                            .gap(6.)
                            .child(button("Keep", move |s| {
                                s.update(|d| d.review_flow_delete(flow_id, false));
                            }))
                            .child(button("Delete", move |s| {
                                s.update(|d| d.review_flow_delete(flow_id, true));
                            })),
                    ),
            );
        }
    }
    if s.d.flows.is_empty() {
        rows = rows.child(caption("No saved flows", k.c.text_faint).padding(6.));
    }
    panel()
        .child(
            row()
                .h(42.)
                .w_full()
                .px(10.)
                .center_y()
                .gap(8.)
                .child(title("Flows").grow(1.))
                .child(action("New", new_flow)),
        )
        .child(line())
        .child(rows.scroll(ScrollSpec::default()).min_h(0.).grow(1.))
}

fn settings(s: &State) -> El {
    let k = kit();
    col()
        .gap(8.)
        .w_full()
        .padding(12.)
        .fill(k.c.layer_01)
        .radius(k.radius.sm)
        .child(
            row()
                .gap(10.)
                .center_y()
                .child(caption("Name", k.c.text_muted).w(140.))
                .child(
                    field(&s.flow.name, "Flow name")
                        .key("flow-name")
                        .on_edit(|s: &mut State| &mut s.flow.name)
                        .on_key_preview(settings_key),
                ),
        )
        .child(
            row()
                .gap(10.)
                .center_y()
                .child(caption("Iterations", k.c.text_muted).w(140.))
                .child(
                    field(&s.flow.iterations, "Iterations")
                        .key("flow-iterations")
                        .on_edit(|s: &mut State| &mut s.flow.iterations)
                        .on_key_preview(settings_key),
                ),
        )
        .child(
            row()
                .gap(10.)
                .center_y()
                .child(caption("Concurrent iterations", k.c.text_muted).w(140.))
                .child(
                    field(&s.flow.concurrency, "Concurrent iterations")
                        .key("flow-concurrency")
                        .on_edit(|s: &mut State| &mut s.flow.concurrency)
                        .on_key_preview(settings_key),
                ),
        )
        .child(
            row()
                .gap(6.)
                .child(action("Save", save_settings))
                .child(action("Cancel", |s, tx| {
                    escape(s, tx);
                })),
        )
}

fn environment(s: &State, flow: &Flow) -> El {
    let k = kit();
    let mut options = col().gap(2.).w_full();
    for name in std::iter::once(None).chain(s.d.profiles.keys().cloned().map(Some)) {
        let active = name == flow.environment;
        let label = name
            .clone()
            .unwrap_or_else(|| "Use active environment".into());
        options = options.child(choice(label, active).on_press(
            move |s: &mut State, tx: &mut Tx| {
                if let Some(flow) = s.flow.edit_base.clone()
                    && update_flow(s, flow, |f| f.environment = name.clone())
                {
                    escape(s, tx);
                }
            },
        ));
    }
    col()
        .padding(8.)
        .gap(6.)
        .w_full()
        .radius(k.radius.sm)
        .fill(k.c.layer_01)
        .child(title("Pinned environment"))
        .child(options)
        .child(action("Cancel", |s, tx| {
            escape(s, tx);
        }))
}

fn request_text(s: &State, id: u64) -> (String, bool) {
    s.d.requests.iter().find(|r| r.id == id).map_or_else(
        || (format!("Missing request  #{id}"), false),
        |r| (format!("{} / {}  #{}", r.collection, r.name, id), true),
    )
}

fn matching_requests(s: &State) -> impl Iterator<Item = &store::Request> {
    let query = s.flow.search.text.trim().to_lowercase();
    s.d.requests.iter().filter(move |r| {
        query.is_empty()
            || format!("{} / {} #{}", r.collection, r.name, r.id)
                .to_lowercase()
                .contains(&query)
    })
}

fn picker_key(s: &mut State, key: &KeyEvent, tx: &mut Tx) -> bool {
    match key.key {
        Key::Escape => escape(s, tx),
        Key::Enter => {
            let id = matching_requests(s).next().map(|request| request.id);
            if let Some(id) = id {
                pick_request(s, id, tx);
            }
            true
        }
        _ => false,
    }
}

fn request_picker(s: &State) -> El {
    let k = kit();
    let mut list = col().w_full();
    for request in matching_requests(s) {
        let id = request.id;
        list = list.child(
            choice(request_text(s, id).0, false)
                .on_press(move |s: &mut State, tx: &mut Tx| pick_request(s, id, tx)),
        );
    }
    col()
        .w_full()
        .padding(8.)
        .gap(6.)
        .radius(k.radius.sm)
        .fill(k.c.layer_01)
        .child(
            row()
                .gap(6.)
                .child(
                    field(&s.flow.search, "Search saved requests")
                        .key("flow-request-search")
                        .on_edit(|s: &mut State| &mut s.flow.search)
                        .on_key_preview(picker_key),
                )
                .child(action("Cancel", |s, tx| {
                    escape(s, tx);
                })),
        )
        .child(list.scroll(ScrollSpec::default()).h(110.))
}

fn flow_picker(s: &State, request: u64) -> El {
    let k = kit();
    let mut list = col().w_full();
    for flow in &s.d.flows {
        let id = flow.id;
        list = list.child(
            choice(flow.name.clone(), false).on_press(move |s: &mut State| {
                let Some(flow) = s.d.flows.iter().find(|flow| flow.id == id).cloned() else {
                    return;
                };
                if update_flow(s, flow, |f| {
                    f.steps.push(Step {
                        requests: vec![request],
                        ..Step::default()
                    })
                }) {
                    select(s, id);
                    s.flow.results = false;
                    s.flow.step = selected(s).map_or(0, |flow| flow.steps.len().saturating_sub(1));
                    s.flow.detail_focus = true;
                }
            }),
        );
    }
    col()
        .w_full()
        .padding(12.)
        .gap(8.)
        .child(title("Add request to flow"))
        .child(caption(request_text(s, request).0, k.c.text_muted))
        .child(list)
        .child(
            row()
                .gap(6.)
                .child(action("New flow", new_flow))
                .child(action("Cancel", |s, tx| {
                    escape(s, tx);
                })),
        )
}

fn step_list(s: &State, flow: &Flow) -> El {
    let k = kit();
    let current = s.flow.step.min(flow.steps.len().saturating_sub(1));
    let mut steps = col().gap(8.).w_full();
    let mut summaries = HashMap::new();
    for (i, step) in flow.steps.iter().enumerate() {
        let selected = i == current;
        let count = step.requests.len();
        let suffix = if count > 1 {
            format!(" · Parallel group · {count} requests")
        } else {
            String::new()
        };
        let policy = if step.continue_on_error {
            "Continue on failure"
        } else {
            "Stop on failure"
        };
        let mut block = col()
            .key(step_key(i))
            .w_full()
            .gap(2.)
            .padding(6.)
            .radius(k.radius.sm)
            .fill(k.c.layer_01)
            .border(
                1.,
                if selected && s.flow.detail_focus {
                    k.c.border_strong
                } else {
                    k.c.border_muted
                },
            )
            .child(
                choice(format!("Step {}{suffix}", i + 1), selected)
                    .on_press(move |s: &mut State| {
                        s.flow.step = i;
                        s.flow.member = 0;
                        s.flow.detail_focus = true;
                        s.flow.edit = Edit::None;
                    })
                    .child(caption(policy, k.c.text_faint)),
            );
        for (j, id) in step.requests.iter().copied().enumerate() {
            let request = summaries.entry(id).or_insert_with(|| {
                s.d.requests
                    .iter()
                    .find(|request| request.id == id)
                    .map(|request| (request, requests::summarize(&request.source)))
            });
            let (label, name, method, url, color) = match request {
                Some((request, summary)) => (
                    format!("{} / {} · #{}", request.collection, request.name, id),
                    request.name.as_str(),
                    summary.method.as_str(),
                    if summary.url.is_empty() {
                        "Incomplete request"
                    } else {
                        &summary.url
                    },
                    k.c.text_base,
                ),
                None => (
                    format!("Missing request #{id}"),
                    "",
                    "",
                    "Missing request",
                    paint(ERROR),
                ),
            };
            let member_active = selected && count > 1 && j == s.flow.member.min(count - 1);
            let mut member = row()
                .role("button")
                .label(label)
                .focusable(true)
                .key(format!("flow-member-{i}-{j}"))
                .w_full()
                .h(31.)
                .center_y()
                .px(10.)
                .gap(9.)
                .radius(k.radius.sm)
                .fill(if member_active {
                    k.c.layer_03
                } else {
                    Color::TRANSPARENT
                })
                .hover(k.c.layer_02)
                .on_press(move |s: &mut State| {
                    s.flow.step = i;
                    s.flow.member = j;
                    s.flow.detail_focus = true;
                    s.flow.edit = Edit::None;
                });
            if count > 1 {
                member =
                    member.child(caption(format!("{}.{}", i + 1, j + 1), k.c.text_faint).w(38.));
            }
            if !method.is_empty() {
                member = member.child(
                    caption(method, paint(requests::method_color(method)))
                        .w(47.)
                        .truncate(),
                );
            }
            member = member.child(
                text(url.to_owned())
                    .font(k.ty.mono)
                    .color(color)
                    .truncate_middle()
                    .w(0.)
                    .grow(1.),
            );
            if !name.is_empty() {
                member = member.child(caption(name, k.c.text_muted).max_w(112.).truncate());
            }
            member = member.child(caption(format!("#{id}"), k.c.text_faint));
            block = block.child(member);
        }
        if selected {
            let mut controls = row().gap(5.).flex_wrap().padding(4.);
            for (label, accessibility, change, visible) in [
                ("↑", "Move step up", Change::Earlier, i > 0),
                (
                    "↓",
                    "Move step down",
                    Change::Later,
                    i + 1 < flow.steps.len(),
                ),
                ("Duplicate", "Duplicate step", Change::Duplicate, true),
                ("Remove", "Remove step", Change::Remove, true),
                (
                    "Group with next",
                    "Group with next step",
                    Change::Merge,
                    i + 1 < flow.steps.len(),
                ),
                (
                    "Split group",
                    "Split parallel group",
                    Change::Split,
                    count > 1,
                ),
                if step.continue_on_error {
                    (
                        "Stop on failure",
                        "Stop on failure",
                        Change::ToggleFailure,
                        true,
                    )
                } else {
                    (
                        "Continue on failure",
                        "Continue on failure",
                        Change::ToggleFailure,
                        true,
                    )
                },
            ] {
                if visible {
                    controls = controls
                        .child(button(label, move |s| change_step(s, change)).label(accessibility));
                }
            }
            block = block
                .child(controls.child(action("Add member", |s, tx| edit(s, Edit::AddMember, tx))));
            if count > 1 {
                let member = s.flow.member.min(count - 1);
                let mut controls = row().gap(5.).flex_wrap().px(4.).pb(4.).center_y().child(
                    caption(format!("Member {}.{}", i + 1, member + 1), k.c.text_muted).pr(4.),
                );
                for (label, accessibility, change, visible) in [
                    ("↑", "Move member up", Change::MemberEarlier, member > 0),
                    (
                        "↓",
                        "Move member down",
                        Change::MemberLater,
                        member + 1 < count,
                    ),
                    (
                        "Duplicate",
                        "Duplicate member",
                        Change::MemberDuplicate,
                        true,
                    ),
                    ("Remove", "Remove member", Change::MemberRemove, true),
                ] {
                    if visible {
                        controls = controls.child(
                            button(label, move |s| change_step(s, change)).label(accessibility),
                        );
                    }
                }
                block = block.child(controls);
            }
            if s.flow.edit == Edit::AddMember {
                block = block.child(request_picker(s));
            }
        }
        steps = steps.child(block);
    }
    if flow.steps.is_empty() {
        steps = steps.child(caption(
            "Add a saved request to start this flow.",
            k.c.text_faint,
        ));
    }
    steps
}

fn plan(s: &State, flow: &Flow) -> El {
    let k = kit();
    let environment_label = match &flow.environment {
        Some(name) if s.d.profiles.contains_key(name) => format!("Pinned · {name}"),
        Some(name) => format!("Missing environment · {name}"),
        None if s.d.active.is_empty() => "Environment · none active".into(),
        None => format!("Active environment · {}", s.d.active),
    };
    let mut form = col()
        .w_full()
        .padding(12.)
        .gap(10.)
        .child(
            row()
                .gap(6.)
                .flex_wrap()
                .center_y()
                .child(action("Edit settings", |s, tx| edit(s, Edit::Settings, tx)))
                .child(action("Open builder", |s, tx| {
                    let id = selected(s).map(|flow| flow.id);
                    builder::open(s, id);
                    sync_focus(s, tx);
                }))
                .child(action(&environment_label, |s, tx| {
                    edit(s, Edit::Environment, tx)
                }))
                .child(
                    choice(
                        if flow.local_only {
                            "Local-only · on".into()
                        } else {
                            "Local-only · off".into()
                        },
                        flow.local_only,
                    )
                    .w(123.)
                    .role("switch")
                    .checked(flow.local_only)
                    .on_press(|s: &mut State| {
                        if let Some(flow) = selected(s).cloned() {
                            update_flow(s, flow, |flow| flow.local_only = !flow.local_only);
                        }
                    }),
                )
                .child(button("Duplicate flow", |s| {
                    if let Some(mut flow) = selected(s).cloned() {
                        flow.name.push_str(" copy");
                        let mut id = 0;
                        if s.update(|d| {
                            id = d.add_flow(flow);
                            Ok(())
                        }) {
                            select(s, id);
                        }
                    }
                }))
                .child(action("Delete flow", |s, tx| edit(s, Edit::Delete, tx))),
        )
        .child(caption(
            format!(
                "{} iterations · {} concurrent",
                flow.iterations, flow.concurrency
            ),
            k.c.text_muted,
        ));
    form = match s.flow.edit {
        Edit::Settings => form.child(settings(s)),
        Edit::Environment => form.child(environment(s, flow)),
        Edit::Delete => form.child(
            row()
                .gap(6.)
                .center_y()
                .flex_wrap()
                .child(caption(format!("Delete {}?", flow.name), paint(WARNING)))
                .child(action("Delete", |s, tx| {
                    let Some(original) = s.flow.edit_base.clone() else {
                        return;
                    };
                    if s.update(|d| {
                        ensure!(
                            d.flows.contains(&original),
                            "Flow changed externally · review the updated flow"
                        );
                        d.flows.retain(|flow| flow.id != original.id);
                        d.pending_flow_deletions.remove(&original.id);
                        Ok(())
                    }) {
                        s.flow.selected = None;
                        escape(s, tx);
                    }
                }))
                .child(action("Cancel", |s, tx| {
                    escape(s, tx);
                })),
        ),
        _ => form,
    };
    if s.flow.validation_stamp.is_some_and(|(id, _)| id == flow.id) && !flow.steps.is_empty() {
        match &s.flow.validation {
            Some(Ok(warnings)) => {
                for warning in warnings {
                    form = form.child(caption(warning, paint(WARNING)).wrap());
                }
            }
            Some(Err(error)) => form = form.child(caption(error, paint(ERROR)).wrap()),
            None => {}
        }
    }
    form =
        form.child(step_list(s, flow))
            .child(row().child(
                action("Add step", |s, tx| edit(s, Edit::AddStep, tx)).key("flow-add-step"),
            ));
    if s.flow.edit == Edit::AddStep {
        form = form.child(request_picker(s));
    }
    form.scroll(ScrollSpec::default())
        .w_full()
        .min_h(0.)
        .grow(1.)
}

fn outcome(state: Outcome) -> (&'static str, Color) {
    match state {
        Outcome::Running => ("Running", paint(ACTIVE)),
        Outcome::Succeeded => ("Succeeded", paint(OK)),
        Outcome::Failed => ("Failed", paint(ERROR)),
        Outcome::Cancelled => ("Cancelled", paint(WARNING)),
        Outcome::Paused => ("Paused", paint(WARNING)),
    }
}

fn location(item: &OccurrenceSummary) -> String {
    format!(
        "Iteration {} · {}.{} · {} / {}  #{}",
        item.id.iteration + 1,
        item.id.step + 1,
        item.id.position + 1,
        item.collection,
        item.name,
        item.request_id
    )
}

fn result_row(item: &OccurrenceSummary, current: bool, elapsed: f64) -> El {
    let k = kit();
    let (state, color) = outcome(item.outcome);
    let status = item
        .status
        .map_or_else(|| state.to_owned(), |code| format!("{code} · {state}"));
    let before = (item.started_ms / elapsed.max(1.)).clamp(0., 1.) as f32;
    let span = ((item.elapsed_ms / elapsed.max(1.)) as f32).clamp(0.015, (1. - before).max(0.015));
    let location = location(item);
    choice(location.clone(), current)
        .label(format!("{location} · {status} · {:.1} ms", item.elapsed_ms))
        .child(
            row()
                .w(80.)
                .h(4.)
                .radius(2.)
                .fill(k.c.layer_03)
                .child(el().grow(before))
                .child(el().grow(span).h_full().radius(2.).fill(color))
                .child(el().grow((1. - span - before).max(0.))),
        )
        .child(caption(status, color).w(106.).truncate())
        .child(
            caption(format!("{:.1} ms", item.elapsed_ms), k.c.text_muted)
                .w(72.)
                .truncate(),
        )
}

fn summary(run: &RunSummary) -> El {
    let k = kit();
    let stats = &run.stats;
    let (state, color) = outcome(run.outcome);
    let statuses = stats
        .statuses
        .iter()
        .map(|(code, count)| format!("{code} × {count}"))
        .collect::<Vec<_>>()
        .join(" · ");
    let environment = run.environment.as_deref().unwrap_or("none");
    col()
        .gap(4.)
        .w_full()
        .child(
            row()
                .gap(9.)
                .flex_wrap()
                .center_y()
                .child(caption(state, color))
                .child(
                    caption(
                        format!(
                            "Attempt {} · {:.0} ms · Environment {environment}",
                            run.attempt, run.elapsed_ms
                        ),
                        k.c.text_muted,
                    )
                    .wrap(),
                ),
        )
        .child(
            caption(
                format!(
                    "{} requests · {} succeeded · {} failed · {} cancelled · {} B · {:.1} req/s",
                    stats.total,
                    stats.succeeded,
                    stats.failed,
                    stats.cancelled,
                    stats.bytes,
                    stats.requests_per_second
                ),
                k.c.text_base,
            )
            .wrap(),
        )
        .child(
            caption(
                format!(
                    "Min {:.1} · Avg {:.1} · p50 {:.1} · p95 {:.1} · p99 {:.1} · Max {:.1} ms",
                    stats.min_ms,
                    stats.avg_ms,
                    stats.p50_ms,
                    stats.p95_ms,
                    stats.p99_ms,
                    stats.max_ms
                ),
                k.c.text_muted,
            )
            .wrap(),
        )
        .child(if statuses.is_empty() {
            el()
        } else {
            caption(statuses, k.c.text_muted).wrap()
        })
}

fn response(item: &flow::OccurrenceResult, selected_tab: usize) -> El {
    let k = kit();
    let timings = || {
        let mut view = col().gap(4.).w_full();
        for (phase, ms) in &item.summary.timings {
            view = view.child(caption(format!("{phase}  {ms:.2} ms"), k.c.text_base));
        }
        view
    };
    let mut detail = col()
        .gap(6.)
        .w_full()
        .min_w(0.)
        .padding(8.)
        .border(1., k.c.border_muted)
        .radius(k.radius.sm)
        .child(title(&location(&item.summary)).wrap());
    if let Some(error) = &item.error {
        detail = detail.child(
            caption(error, paint(ERROR))
                .wrap_anywhere()
                .selectable(true),
        );
    }
    let Some(r) = &item.response else {
        if item.truncated {
            detail = detail.child(caption(
                "Response preview no longer retained",
                paint(WARNING),
            ));
        }
        return detail.child(timings());
    };
    let tabs = [
        "Body",
        "Headers",
        "Raw",
        "Sent",
        "Cookies",
        "Redirects",
        "Timings",
        "Connection",
        "Log",
    ];
    let mut strip = row().h(32.);
    for (i, label) in tabs.iter().enumerate() {
        strip = strip.child(self::tab(label, selected_tab == i, move |s| {
            s.flow.response_tab = i
        }));
    }
    let (formatted_body, _) = super::response::formatted(&r.output, &r.headers);
    let body = match selected_tab {
        0 => &formatted_body,
        1 => &r.headers,
        2 => &r.raw,
        3 => &r.sent,
        4 => &r.cookies,
        5 => &r.redirects,
        7 => &r.connection,
        8 => &r.diagnostics,
        _ => "",
    };
    let body_view = if selected_tab == 6 {
        timings()
    } else if body.is_empty() {
        caption("Empty", k.c.text_faint)
    } else {
        text(body.to_owned())
            .font(k.ty.mono)
            .color(k.c.text_base)
            .wrap_anywhere()
            .selectable(true)
    };
    detail
        .child(caption(
            format!("HTTP {} · {:.2} ms · {} bytes", r.status, r.total, r.bytes),
            k.c.text_muted,
        ))
        .child(if item.truncated {
            caption("Response preview truncated", paint(WARNING))
        } else {
            el()
        })
        .child(strip)
        .child(line())
        .child(body_view)
}

fn running_results(s: &State, active: &Active) -> El {
    let k = kit();
    let mut view = col()
        .w_full()
        .gap(10.)
        .child(caption(progress(s).unwrap_or_default(), k.c.text_muted));
    let mut groups = row().gap(6.).flex_wrap();
    let blocks = active
        .live
        .values()
        .filter(|item| item.parallel && item.outcome == Outcome::Running)
        .map(|item| (item.id.iteration, item.id.step))
        .collect::<BTreeSet<_>>();
    for (iteration, step) in blocks {
        if active.cancelled_blocks.contains(&(iteration, step)) {
            groups = groups.child(caption(
                format!(
                    "Cancelling group · Iteration {} · Step {}",
                    iteration + 1,
                    step + 1
                ),
                paint(WARNING),
            ));
        } else {
            groups = groups.child(
                button(
                    &format!(
                        "Cancel group · Iteration {} · Step {}",
                        iteration + 1,
                        step + 1
                    ),
                    move |s| {
                        if let Some(active) = &mut s.flow.active
                            && active.control.cancel_block(iteration, step)
                        {
                            active.cancelled_blocks.insert((iteration, step));
                        }
                    },
                )
                .key(format!("flow-cancel-group-{iteration}-{step}")),
            );
        }
    }
    view = view.child(groups);
    let elapsed = active
        .live
        .values()
        .map(|item| item.started_ms + item.elapsed_ms)
        .fold(1., f64::max);
    for (i, item) in active.live.values().enumerate() {
        view = view.child(
            result_row(item, false, elapsed)
                .key(format!("flow-result-{i}"))
                .role("row")
                .focusable(false),
        );
    }
    view.scroll(ScrollSpec::default()).min_h(0.).grow(1.)
}

fn results(s: &State) -> El {
    let k = kit();
    let view = col().w_full().min_h(0.).grow(1.).padding(12.).gap(10.);
    if let Some(active) = active(s) {
        return view
            .key("flow-live-content")
            .child(running_results(s, active));
    }
    let Some(run) = completed(s) else {
        return view
            .key("flow-no-results")
            .child(caption("No results for this flow.", k.c.text_faint));
    };
    let mut view = view
        .key("flow-results-content")
        .child(summary(&run.summary));
    let mut controls = row().gap(6.).flex_wrap();
    if run.can_retry() {
        controls = controls.child(button("Retry failed steps", |s| restart(s, false)));
    }
    if run.can_resume() {
        controls = controls.child(button("Resume run", |s| restart(s, true)));
    }
    view = view.child(controls.child(button("Clear results", |s| s.flow.run = None)));
    let current = s.flow.occurrence.min(run.results.len().saturating_sub(1));
    let mut timeline = col().gap(4.).w_full();
    for warning in &run.summary.warnings {
        timeline = timeline.child(caption(warning, paint(WARNING)).wrap());
    }
    for (i, item) in run.results.iter().enumerate() {
        timeline = timeline.child(
            result_row(&item.summary, i == current, run.summary.elapsed_ms)
                .key(format!("flow-result-{i}"))
                .on_press(move |s: &mut State| {
                    s.flow.occurrence = i;
                    s.flow.detail_focus = true;
                }),
        );
    }
    view = view.child(
        timeline
            .scroll(ScrollSpec::default())
            .h(0.)
            .min_h(0.)
            .grow(0.4),
    );
    if let Some(item) = run.results.get(current) {
        view = view.child(
            response(item, s.flow.response_tab)
                .key(format!(
                    "flow-inspect-{}-{}-{current}-{}",
                    run.summary.id, run.summary.attempt, s.flow.response_tab
                ))
                .scroll(ScrollSpec::default())
                .h(0.)
                .min_h(0.)
                .grow(0.6),
        );
    }
    view
}

pub(super) fn page(s: &State) -> El {
    let k = kit();
    let flow = selected(s);
    let sidebar = library(s, flow.map(|flow| flow.id));
    let detail = match s.flow.edit {
        Edit::AddToFlow(id) => panel().child(
            flow_picker(s, id)
                .scroll(ScrollSpec::default())
                .min_h(0.)
                .grow(1.),
        ),
        _ => {
            if let Some(flow) = flow {
                panel()
                    .child(
                        row()
                            .w_full()
                            .h(42.)
                            .px(10.)
                            .gap(6.)
                            .center_y()
                            .child(title(&flow.name).truncate().w(0.).grow(1.))
                            .child(
                                row()
                                    .h_full()
                                    .role("tablist")
                                    .label("Flow details")
                                    .child(
                                        tab("Plan", !s.flow.results, |s| {
                                            s.flow.results = false;
                                            s.flow.edit = Edit::None;
                                        })
                                        .key("flow-plan"),
                                    )
                                    .child(
                                        tab("Results", s.flow.results, |s| {
                                            s.flow.results = true;
                                            s.flow.edit = Edit::None;
                                        })
                                        .key("flow-results"),
                                    ),
                            )
                            .child(if active(s).is_some() {
                                button("Cancel run", cancel).key("flow-cancel-run")
                            } else {
                                button("Run flow", run).key("flow-run")
                            }),
                    )
                    .child(line())
                    .child(if s.flow.results {
                        results(s)
                    } else {
                        plan(s, flow).key("flow-plan-content")
                    })
            } else {
                panel()
                    .center()
                    .gap(8.)
                    .child(
                        caption(
                            "Save requests into a flow to run them in order or in parallel.",
                            k.c.text_muted,
                        )
                        .wrap(),
                    )
                    .child(action("New flow", new_flow))
            }
        }
    };
    row()
        .w_full()
        .h(0.)
        .min_h(0.)
        .grow(1.)
        .px(10.)
        .gap(6.)
        .child(
            outline(sidebar, !s.flow.detail_focus)
                .w(0.)
                .min_w(144.)
                .grow(0.24)
                .h_full(),
        )
        .child(
            outline(detail, s.flow.detail_focus)
                .w(0.)
                .min_w(0.)
                .grow(0.76)
                .h_full(),
        )
}

pub(super) fn history(s: &State) -> El {
    let k = kit();
    let mut list = col().w_full().gap(6.);
    if s.d.flow_history.is_empty() {
        return list;
    }
    list = list.child(title("Flow runs").px(10.));
    for run in &s.d.flow_history {
        let key = (run.id, run.attempt);
        let expanded = s.flow.history == Some(key);
        let (state, color) = outcome(run.outcome);
        let mut group = col()
            .w_full()
            .padding(6.)
            .gap(4.)
            .radius(k.radius.sm)
            .fill(k.c.layer_01)
            .child(
                choice(
                    format!(
                        "{} {} · Attempt {}",
                        if expanded { "▾" } else { "▸" },
                        run.flow_name,
                        run.attempt
                    ),
                    expanded,
                )
                .key(format!("flow-history-{}-{}", run.id, run.attempt))
                .expanded(expanded)
                .on_press(move |s: &mut State| {
                    s.flow.history = if expanded { None } else { Some(key) }
                })
                .child(caption(
                    ago(&(run.started_at / 1000).to_string()),
                    k.c.text_faint,
                ))
                .child(caption(state, color))
                .child(caption(
                    format!("{} requests · {:.0} ms", run.stats.total, run.elapsed_ms),
                    k.c.text_muted,
                )),
            );
        if expanded {
            group = group.child(summary(run).px(10.));
            for warning in &run.warnings {
                group = group.child(caption(warning, paint(WARNING)).px(10.).wrap());
            }
            for item in &run.occurrences {
                let (state, color) = outcome(item.outcome);
                group = group.child(
                    row()
                        .w_full()
                        .gap(10.)
                        .px(10.)
                        .center_y()
                        .h(25.)
                        .child(
                            caption(location(item), k.c.text_muted)
                                .truncate()
                                .w(0.)
                                .grow(1.),
                        )
                        .child(caption(
                            item.status.map_or_else(
                                || state.to_owned(),
                                |code| format!("{code} · {state}"),
                            ),
                            color,
                        ))
                        .child(caption(
                            format!("{:.0} ms", item.elapsed_ms),
                            k.c.text_muted,
                        )),
                );
            }
        }
        list = list.child(group);
    }
    list
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn grouping_preserves_positions_and_stricter_failure_policy() {
        let mut steps = vec![
            Step {
                requests: vec![4],
                continue_on_error: true,
            },
            Step {
                requests: vec![9, 4],
                continue_on_error: false,
            },
        ];
        let (mut step, mut member) = (0, 0);
        Change::Merge.apply(&mut steps, &mut step, &mut member);
        assert_eq!(steps[0].requests, vec![4, 9, 4]);
        assert!(!steps[0].continue_on_error);

        member = 2;
        Change::MemberEarlier.apply(&mut steps, &mut step, &mut member);
        Change::Split.apply(&mut steps, &mut step, &mut member);
        assert_eq!(
            steps.iter().map(|s| s.requests[0]).collect::<Vec<_>>(),
            vec![4, 4, 9]
        );
        assert_eq!((step, member), (1, 0));
    }
}
