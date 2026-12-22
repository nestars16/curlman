use super::*;
use curlman_core::flow::{self, Flow, Step};

#[derive(Clone, Default)]
struct Draft {
    steps: Vec<Step>,
    focus: usize,
    parallel: Option<Parallel>,
}

#[derive(Clone, Copy)]
enum Parallel {
    Empty,
    At(usize),
}

pub(super) struct Builder {
    original: Option<Flow>,
    return_page: Page,
    return_pane: Pane,
    draft: Draft,
    undo: Vec<Draft>,
    name: TextEdit,
    naming: bool,
}

impl Builder {
    fn change(&mut self, f: impl FnOnce(&mut Draft)) {
        self.undo.push(self.draft.clone());
        f(&mut self.draft);
    }

    fn reorder(&mut self, direction: isize) {
        let from = self.draft.focus;
        let Some(to) = from.checked_add_signed(direction) else {
            return;
        };
        if to >= self.draft.steps.len() {
            return;
        }
        self.change(|d| {
            d.steps.swap(from, to);
            d.focus = to;
            if let Some(Parallel::At(i)) = d.parallel {
                d.parallel = Some(Parallel::At(if i == from {
                    to
                } else if i == to {
                    from
                } else {
                    i
                }));
            }
        });
    }

    fn remove(&mut self, step: usize, member: Option<usize>) {
        let Some(picked) = self.draft.steps.get(step) else {
            return;
        };
        if let Some(member) = member
            && picked.requests.len() > 1
        {
            self.change(|d| {
                d.steps[step].requests.remove(member);
                d.focus = step;
            });
            return;
        }
        self.change(|d| {
            d.steps.remove(step);
            d.focus = step.min(d.steps.len().saturating_sub(1));
            if let Some(Parallel::At(i)) = d.parallel {
                d.parallel = Some(if i == step {
                    Parallel::Empty
                } else {
                    Parallel::At(if i > step { i - 1 } else { i })
                });
            }
        });
    }

    pub(super) fn counts(&self) -> String {
        let steps = self.draft.steps.len();
        let requests: usize = self
            .draft
            .steps
            .iter()
            .map(|step| step.requests.len())
            .sum();
        format!(
            "{steps} step{} · {requests} request{}",
            if steps == 1 { "" } else { "s" },
            if requests == 1 { "" } else { "s" }
        )
    }

    pub(super) fn positions(&self) -> HashMap<u64, Vec<String>> {
        let mut positions: HashMap<u64, Vec<String>> = HashMap::new();
        for (i, step) in self.draft.steps.iter().enumerate() {
            for (j, request) in step.requests.iter().enumerate() {
                positions
                    .entry(*request)
                    .or_default()
                    .push(if step.requests.len() > 1 {
                        format!("{}.{}", i + 1, j + 1)
                    } else {
                        (i + 1).to_string()
                    });
            }
        }
        positions
    }
}

pub(super) fn open(s: &mut State, id: Option<u64>) {
    if s.builder.is_some() {
        s.page = Page::Requests;
        s.pane = Pane::List;
        return;
    }
    if s.id != 0 && !s.save() {
        return;
    }
    let original = match id {
        Some(id) => {
            let Some(flow) = s.d.flows.iter().find(|f| f.id == id) else {
                s.notice = "That flow no longer exists".into();
                return;
            };
            Some(flow.clone())
        }
        None => None,
    };
    let mut draft = Draft::default();
    let mut name = TextEdit::default();
    if let Some(flow) = &original {
        draft.steps = flow.steps.clone();
        draft.focus = flow.steps.len().saturating_sub(1);
        name = TextEdit::new(&flow.name);
    }
    s.builder = Some(Builder {
        original,
        return_page: s.page,
        return_pane: s.pane,
        draft,
        undo: Vec::new(),
        name,
        naming: false,
    });
    s.page = Page::Requests;
    s.pane = Pane::List;
    s.leader = false;
    s.notice.clear();
}

pub(super) fn name_is_open(s: &State) -> bool {
    s.builder.as_ref().is_some_and(|b| b.naming)
}

pub(super) fn pick_request(s: &mut State, id: u64) {
    if name_is_open(s) || !s.d.requests.iter().any(|r| r.id == id) {
        return;
    }
    if s.id != id {
        if s.id != 0 && !s.save() {
            return;
        }
        s.select(id);
    }
    let Some(b) = &mut s.builder else {
        return;
    };
    b.change(|d| {
        if let Some(Parallel::At(step)) = d.parallel {
            d.steps[step].requests.push(id);
            d.focus = step;
        } else {
            d.focus = d.steps.len();
            d.steps.push(Step {
                requests: vec![id],
                ..Step::default()
            });
            if matches!(d.parallel, Some(Parallel::Empty)) {
                d.parallel = Some(Parallel::At(d.focus));
            }
        }
    });
    s.notice.clear();
}

fn toggle_parallel(s: &mut State) {
    if let Some(b) = &mut s.builder
        && !b.naming
    {
        b.change(|d| {
            d.parallel = if d.parallel.is_some() {
                None
            } else {
                Some(Parallel::Empty)
            };
        });
    }
}

fn finish(s: &mut State, tx: &mut Tx) {
    let Some(b) = &mut s.builder else {
        return;
    };
    if b.draft.steps.is_empty() {
        s.notice = "Add at least one request".into();
        return;
    }
    b.naming = true;
    s.notice.clear();
    tx.focus("flow-builder-name", true);
}

fn save_flow(s: &mut State, tx: &mut Tx, run: bool) {
    let Some(b) = &s.builder else {
        return;
    };
    let original = b.original.clone();
    let mut flow = original.clone().unwrap_or_default();
    flow.name = b.name.text.trim().to_owned();
    flow.steps = b.draft.steps.clone();
    let mut id = flow.id;
    let mut warnings = Vec::new();
    if s.update(|d| {
        warnings = flow::validate(&flow, d)?;
        if let Some(original) = original {
            let stored = d
                .flows
                .iter_mut()
                .find(|f| f.id == id)
                .context("flow deleted externally")?;
            ensure!(*stored == original, "flow changed externally");
            *stored = flow;
        } else {
            id = d.add_flow(flow);
        }
        Ok(())
    }) {
        s.builder = None;
        s.page = Page::Flows;
        flows::select(s, id);
        s.notice = if warnings.is_empty() {
            "Flow saved".into()
        } else {
            warnings.join(" · ")
        };
        if run {
            flows::run(s);
        }
        tx.blur();
    } else {
        tx.focus("flow-builder-name", true);
    }
}

fn cancel(s: &mut State, tx: &mut Tx) {
    if let Some(b) = s.builder.take() {
        s.page = b.return_page;
        s.pane = b.return_pane;
        s.notice.clear();
        sync_focus(s, tx);
    }
}

fn undo(s: &mut State) {
    if let Some(b) = &mut s.builder
        && let Some(draft) = b.undo.pop()
    {
        b.draft = draft;
    }
}

pub(super) fn scroll_step(s: &State, tx: &mut Tx) {
    if let Some(b) = &s.builder {
        tx.scroll_into_view(format!("flow-builder-step-{}", b.draft.focus));
    }
}

pub(super) fn key(s: &mut State, ev: &KeyEvent, tx: &mut Tx) -> bool {
    if matches!(ev.key, Key::Escape) {
        cancel(s, tx);
        return true;
    }
    if name_is_open(s) {
        return false;
    }
    match &ev.key {
        Key::Command('s') => finish(s, tx),
        Key::Enter => {
            pick_request(s, s.id);
            scroll_step(s, tx);
        }
        Key::Text(t) if ev.mods.shift && matches!(t.as_str(), "K" | "J" | "k" | "j") => {
            let direction = if t.eq_ignore_ascii_case("k") { -1 } else { 1 };
            s.builder.as_mut().unwrap().reorder(direction);
            scroll_step(s, tx);
        }
        Key::Text(t) => match t.as_str() {
            " " => {
                pick_request(s, s.id);
                scroll_step(s, tx);
            }
            "p" if s.builder.as_ref().unwrap().draft.parallel.is_none() => toggle_parallel(s),
            "n" if s.builder.as_ref().unwrap().draft.parallel.is_some() => toggle_parallel(s),
            "f" => finish(s, tx),
            "h" | "l" => {
                let d = &mut s.builder.as_mut().unwrap().draft;
                d.focus = if t == "h" {
                    d.focus.saturating_sub(1)
                } else {
                    (d.focus + 1).min(d.steps.len().saturating_sub(1))
                };
                scroll_step(s, tx);
            }
            "u" => {
                undo(s);
                scroll_step(s, tx);
            }
            "d" => {
                let b = s.builder.as_mut().unwrap();
                b.remove(b.draft.focus, None);
                scroll_step(s, tx);
            }
            key @ ("j" | "k" | "g" | "G") => return list_key(s, key, tx),
            _ => return false,
        },
        Key::Down => return list_key(s, "j", tx),
        Key::Up => return list_key(s, "k", tx),
        _ => return false,
    }
    true
}

fn name_key(s: &mut State, ev: &KeyEvent, tx: &mut Tx) -> bool {
    match ev.key {
        Key::Enter if ev.mods.cmd => save_flow(s, tx, true),
        Key::Enter | Key::Command('s') => save_flow(s, tx, false),
        Key::Escape => cancel(s, tx),
        _ => return false,
    }
    true
}

fn action(label: &str, key: &str, enabled: bool, f: impl Fn(&mut State, &mut Tx) + 'static) -> El {
    rune_kit::Button::new(label)
        .control_size(rune_kit::ControlSize::Small)
        .disabled(!enabled)
        .press_on_return(true)
        .on_press(f)
        .build(kit())
        .key(key)
}

fn steps(s: &State, b: &Builder) -> El {
    let k = kit();
    let mut list = col().w_full().gap(8.);
    if b.draft.steps.is_empty() {
        list = list.child(caption("Select a request to add the first step", k.c.text_faint).py(6.));
    }
    for (i, step) in b.draft.steps.iter().enumerate() {
        let parallel_open = matches!(b.draft.parallel, Some(Parallel::At(at)) if at == i);
        let parallel = step.requests.len() > 1 || parallel_open;
        let label = format!(
            "Step {}{}",
            i + 1,
            if parallel { " · Parallel" } else { "" }
        );
        let mut item = col()
            .key(format!("flow-builder-step-{i}"))
            .w_full()
            .gap(4.)
            .px(8.)
            .py(6.)
            .radius(k.radius.sm)
            .fill(if b.draft.focus == i {
                k.c.layer_02
            } else {
                k.c.layer_01
            })
            .on_press(move |s: &mut State| {
                if let Some(b) = &mut s.builder {
                    b.draft.focus = i;
                }
            })
            .child(
                row()
                    .w_full()
                    .center_y()
                    .gap(4.)
                    .child(caption(label, k.c.text_base).grow(1.))
                    .child(
                        action(
                            "↑",
                            &format!("flow-builder-step-up-{i}"),
                            i > 0 && !b.naming,
                            move |s, tx| {
                                let b = s.builder.as_mut().unwrap();
                                b.draft.focus = i;
                                b.reorder(-1);
                                scroll_step(s, tx);
                            },
                        )
                        .label(format!("Move step {} up", i + 1)),
                    )
                    .child(
                        action(
                            "↓",
                            &format!("flow-builder-step-down-{i}"),
                            i + 1 < b.draft.steps.len() && !b.naming,
                            move |s, tx| {
                                let b = s.builder.as_mut().unwrap();
                                b.draft.focus = i;
                                b.reorder(1);
                                scroll_step(s, tx);
                            },
                        )
                        .label(format!("Move step {} down", i + 1)),
                    )
                    .child(
                        action(
                            "Remove",
                            &format!("flow-builder-step-remove-{i}"),
                            !b.naming,
                            move |s, tx| {
                                s.builder.as_mut().unwrap().remove(i, None);
                                scroll_step(s, tx);
                            },
                        )
                        .label(format!("Remove step {}", i + 1)),
                    ),
            );
        for (j, id) in step.requests.iter().enumerate() {
            let label =
                s.d.requests
                    .iter()
                    .find(|r| r.id == *id)
                    .map(|r| r.name.clone())
                    .unwrap_or_else(|| format!("Missing request #{id}"));
            let mut member = row().w_full().h(26.).center_y().gap(8.).px(4.);
            if parallel {
                member = member.child(caption(format!("{}.{}", i + 1, j + 1), k.c.text_accent));
            }
            member = member.child(caption(label, k.c.text_muted).w(0.).grow(1.).truncate());
            if step.requests.len() > 1 {
                member = member.child(
                    action(
                        "×",
                        &format!("flow-builder-member-remove-{i}-{j}"),
                        !b.naming,
                        move |s, tx| {
                            s.builder.as_mut().unwrap().remove(i, Some(j));
                            scroll_step(s, tx);
                        },
                    )
                    .label(format!("Remove member {}.{}", i + 1, j + 1)),
                );
            }
            item = item.child(member);
        }
        list = list.child(item);
    }
    list
}

pub(super) fn view(s: &State, b: &Builder) -> El {
    let k = kit();
    let editing = b.original.is_some();
    let title = if editing { "Edit flow" } else { "Create flow" };
    let mut toolbar = row()
        .w_full()
        .center_y()
        .gap(8.)
        .child(text(title).font(k.ty.body_medium).color(k.c.text_base));
    if b.naming {
        toolbar = toolbar
            .child(el().grow(1.))
            .child(
                field(&b.name, "Flow name")
                    .key("flow-builder-name")
                    .min_w(170.)
                    .max_w(280.)
                    .on_edit(|s: &mut State| &mut s.builder.as_mut().unwrap().name)
                    .on_key_preview(name_key),
            )
            .child(action("Edit steps", "flow-builder-back", true, |s, tx| {
                s.builder.as_mut().unwrap().naming = false;
                s.notice.clear();
                tx.blur();
            }))
            .child(action("Save flow", "flow-builder-save", true, |s, tx| {
                save_flow(s, tx, false)
            }))
            .child(action(
                "Save and run",
                "flow-builder-save-run",
                true,
                |s, tx| save_flow(s, tx, true),
            ));
    } else {
        let (next, describe) = if b.draft.parallel.is_some() {
            ("Next step", "Selections join the open parallel step")
        } else {
            ("Start parallel step", "Each selection adds a step")
        };
        toolbar = toolbar
            .child(caption(describe, k.c.text_muted).w(0.).grow(1.).truncate())
            .child(action(next, "flow-builder-parallel", true, |s, tx| {
                toggle_parallel(s);
                tx.blur();
            }))
            .child(action(
                "Undo",
                "flow-builder-undo",
                !b.undo.is_empty(),
                |s, tx| {
                    undo(s);
                    tx.blur();
                },
            ))
            .child(action(
                "Finish",
                "flow-builder-finish",
                !b.draft.steps.is_empty(),
                finish,
            ));
    }
    col()
        .w_full()
        .h(0.)
        .grow(1.)
        .px(10.)
        .gap(8.)
        .child(
            toolbar
                .px(12.)
                .h(48.)
                .radius(k.radius.md)
                .fill(k.c.bg_base)
                .child(action("Cancel", "flow-builder-cancel", true, cancel)),
        )
        .child(
            row()
                .w_full()
                .h(0.)
                .grow(1.)
                .gap(8.)
                .child(outline(requests::list(s), true).w(0.).grow(1.4))
                .child(
                    col()
                        .w(0.)
                        .grow(1.)
                        .h_full()
                        .min_h(0.)
                        .gap(8.)
                        .padding(10.)
                        .radius(k.radius.md)
                        .fill(k.c.bg_base)
                        .child(caption("Flow steps", k.c.text_base))
                        .child(
                            steps(s, b)
                                .key("flow-builder-steps")
                                .min_h(0.)
                                .grow(1.)
                                .scroll(ScrollSpec::default()),
                        ),
                ),
        )
}
