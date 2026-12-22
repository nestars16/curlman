use crate::{
    dsl::{self, Vars},
    store::{self, Data, Request},
    transfer::{self, Response},
};
use anyhow::{Context, Result, ensure};
use serde::{Deserialize, Serialize};
use std::{
    collections::{BTreeMap, BTreeSet, VecDeque},
    path::{Path, PathBuf},
    sync::{
        Arc, Mutex,
        atomic::{AtomicBool, Ordering},
    },
    thread,
    time::{Instant, SystemTime, UNIX_EPOCH},
};

#[derive(Clone, Debug, Default, Eq, PartialEq, Deserialize, Serialize)]
#[serde(default)]
pub struct Step {
    pub requests: Vec<u64>,
    pub continue_on_error: bool,
}

#[derive(Clone, Debug, Eq, PartialEq, Deserialize, Serialize)]
#[serde(default)]
pub struct Flow {
    pub id: u64,
    pub name: String,
    pub steps: Vec<Step>,
    pub environment: Option<String>,
    pub local_only: bool,
    pub iterations: usize,
    pub concurrency: usize,
}

impl Default for Flow {
    fn default() -> Self {
        Self {
            id: 0,
            name: String::new(),
            steps: Vec::new(),
            environment: None,
            local_only: false,
            iterations: 1,
            concurrency: 1,
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum Outcome {
    Running,
    Succeeded,
    Failed,
    Cancelled,
    Paused,
}

/// Coordinates of a request in a flow, using zero-based indices.
#[derive(Clone, Copy, Debug, Eq, Ord, PartialEq, PartialOrd, Deserialize, Serialize)]
pub struct OccurrenceId {
    pub iteration: usize,
    pub step: usize,
    pub position: usize,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct OccurrenceSummary {
    pub id: OccurrenceId,
    pub attempt: usize,
    pub request_id: u64,
    #[serde(default)]
    pub parallel: bool,
    pub collection: String,
    pub name: String,
    pub started_ms: f64,
    pub elapsed_ms: f64,
    #[serde(default)]
    pub timings: Vec<(String, f64)>,
    pub status: Option<u32>,
    pub bytes: usize,
    pub outcome: Outcome,
}

#[derive(Debug, Serialize)]
pub struct OccurrenceResult {
    pub summary: OccurrenceSummary,
    pub response: Option<Response>,
    pub error: Option<String>,
    pub truncated: bool,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct Stats {
    pub total: usize,
    pub succeeded: usize,
    pub failed: usize,
    pub cancelled: usize,
    pub bytes: usize,
    pub statuses: BTreeMap<u32, usize>,
    pub min_ms: f64,
    pub max_ms: f64,
    pub avg_ms: f64,
    pub p50_ms: f64,
    pub p95_ms: f64,
    pub p99_ms: f64,
    pub requests_per_second: f64,
}

/// Persisted run metadata. Occurrences include all attempts in chronological order.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct RunSummary {
    pub id: u64,
    pub flow_id: u64,
    pub flow_name: String,
    pub environment: Option<String>,
    #[serde(default = "one")]
    pub iterations: usize,
    #[serde(default = "one")]
    pub concurrency: usize,
    #[serde(default)]
    pub local_only: bool,
    pub started_at: u64,
    pub elapsed_ms: f64,
    pub outcome: Outcome,
    pub attempt: usize,
    pub stats: Stats,
    pub occurrences: Vec<OccurrenceSummary>,
    pub warnings: Vec<String>,
}

#[derive(Clone, Debug)]
pub enum Progress {
    RequestStarted(OccurrenceSummary),
    RequestFinished(OccurrenceSummary),
    Finished(RunSummary),
}

type BlockId = (usize, usize);

#[derive(Default)]
pub struct RunControl {
    cancelled: AtomicBool,
    active: Mutex<BTreeMap<BlockId, ActiveCancellation>>,
}

struct ActiveCancellation {
    signal: Arc<AtomicBool>,
    parallel: bool,
}

impl RunControl {
    pub fn is_cancelled(&self) -> bool {
        self.cancelled.load(Ordering::Relaxed)
    }

    pub fn cancel_all(&self) {
        let active = self.active.lock().unwrap();
        self.cancelled.store(true, Ordering::Relaxed);
        for block in active.values() {
            block.signal.store(true, Ordering::Relaxed);
        }
    }

    /// Signal all members of a currently active parallel block.
    pub fn cancel_block(&self, iteration: usize, step: usize) -> bool {
        let active = self.active.lock().unwrap();
        if let Some(block) = active
            .get(&(iteration, step))
            .filter(|block| block.parallel)
        {
            block.signal.store(true, Ordering::Relaxed);
            true
        } else {
            false
        }
    }

    fn register(&self, id: BlockId, parallel: bool) -> RegisteredBlock<'_> {
        let mut active = self.active.lock().unwrap();
        let signal = Arc::new(AtomicBool::new(self.is_cancelled()));
        active.insert(
            id,
            ActiveCancellation {
                signal: Arc::clone(&signal),
                parallel,
            },
        );
        RegisteredBlock {
            control: self,
            id,
            signal,
        }
    }
}

struct RegisteredBlock<'a> {
    control: &'a RunControl,
    id: BlockId,
    signal: Arc<AtomicBool>,
}

impl Drop for RegisteredBlock<'_> {
    fn drop(&mut self) {
        self.control.active.lock().unwrap().remove(&self.id);
    }
}

enum Control<'a> {
    External(&'a AtomicBool),
    Managed(&'a RunControl),
}

impl Control<'_> {
    fn signal(&self) -> &AtomicBool {
        match self {
            Self::External(cancel) => cancel,
            Self::Managed(control) => &control.cancelled,
        }
    }

    fn register(&self, id: BlockId, parallel: bool) -> Option<RegisteredBlock<'_>> {
        match self {
            Self::External(_) => None,
            Self::Managed(control) => Some(control.register(id, parallel)),
        }
    }
}

pub struct Run {
    pub summary: RunSummary,
    /// Latest response for each position, with previews retained only in memory.
    pub results: Vec<OccurrenceResult>,
    execution: Execution,
    iterations: Vec<Iteration>,
}

struct Execution {
    flow: Flow,
    requests: BTreeMap<u64, Request>,
    vars: Vars,
    unavailable_secrets: BTreeMap<String, anyhow::Error>,
    environment: Option<String>,
    workspace: PathBuf,
    root: PathBuf,
}

#[derive(Clone, Copy, Default, PartialEq, Eq)]
enum Phase {
    #[default]
    Ready,
    Blocked,
    Cancelled,
    Complete,
}

#[derive(Default)]
struct Iteration {
    next: usize,
    phase: Phase,
    vars: Vars,
}

/// Checks a definition against the live request catalog and returns assignment warnings.
pub fn validate(flow: &Flow, data: &Data) -> Result<Vec<String>> {
    let requests = flow_requests(flow, data)?;
    Ok(assignment_warnings(flow, &requests))
}

fn flow_requests<'a>(flow: &Flow, data: &'a Data) -> Result<BTreeMap<u64, &'a Request>> {
    ensure!(!flow.name.trim().is_empty(), "flow name is required");
    ensure!(!flow.steps.is_empty(), "flow requires at least one step");
    ensure!(flow.iterations > 0, "iterations must be positive");
    ensure!(
        flow.concurrency > 0,
        "concurrent iterations must be positive"
    );
    if let Some(environment) = &flow.environment {
        ensure!(
            data.profiles.contains_key(environment),
            "unknown environment {environment}"
        );
    }
    let catalog: BTreeMap<_, _> = data
        .requests
        .iter()
        .map(|request| (request.id, request))
        .collect();
    let mut requests = BTreeMap::new();
    for (index, step) in flow.steps.iter().enumerate() {
        ensure!(
            !step.requests.is_empty(),
            "step {} requires at least one request",
            index + 1
        );
        for id in &step.requests {
            let request = catalog
                .get(id)
                .with_context(|| format!("step {} references missing request #{id}", index + 1))?;
            requests.insert(*id, *request);
        }
    }
    Ok(requests)
}

fn assignment_warnings(flow: &Flow, requests: &BTreeMap<u64, &Request>) -> Vec<String> {
    let assignments: BTreeMap<_, _> = requests
        .iter()
        .map(|(id, req)| {
            (
                *id,
                dsl::parse(&req.source, None)
                    .ok()
                    .and_then(|plan| plan.assign),
            )
        })
        .collect();
    let mut warnings = Vec::new();
    for (index, step) in flow.steps.iter().enumerate() {
        let mut counts = BTreeMap::new();
        for key in step
            .requests
            .iter()
            .filter_map(|id| assignments[id].as_ref())
        {
            *counts.entry(key).or_insert(0) += 1;
        }
        for (key, count) in counts {
            if count > 1 {
                warnings.push(format!(
                    "Step {} has {count} parallel writes to {key}; the last successful writer wins",
                    index + 1
                ));
            }
        }
    }
    if !flow.local_only && flow.iterations.min(flow.concurrency) > 1 {
        let keys: BTreeSet<_> = assignments.values().filter_map(Option::as_deref).collect();
        if !keys.is_empty() {
            warnings.push(format!(
                "Concurrent iterations share the environment and can overwrite {}",
                keys.into_iter().collect::<Vec<_>>().join(", ")
            ));
        }
    }
    warnings
}

/// Execute a flow from the workspace. A pinned environment takes precedence over
/// the caller's environment, which defaults to the workspace's active environment.
pub fn run(
    flow: &Flow,
    environment: Option<&str>,
    cancel: &AtomicBool,
    progress: impl Fn(Progress) + Sync,
) -> Result<Run> {
    run_at(
        Path::new("."),
        flow,
        environment,
        Control::External(cancel),
        progress,
    )
}

pub fn run_controlled(
    flow: &Flow,
    environment: Option<&str>,
    control: &RunControl,
    progress: impl Fn(Progress) + Sync,
) -> Result<Run> {
    run_at(
        Path::new("."),
        flow,
        environment,
        Control::Managed(control),
        progress,
    )
}

fn run_at(
    workspace: &Path,
    flow: &Flow,
    environment: Option<&str>,
    control: Control<'_>,
    progress: impl Fn(Progress) + Sync,
) -> Result<Run> {
    let workspace = workspace.canonicalize()?;
    let data = store::read_at(&workspace)?;
    let requests = flow_requests(flow, &data)?;
    let warnings = assignment_warnings(flow, &requests);
    let environment = flow
        .environment
        .as_deref()
        .or(environment)
        .unwrap_or(&data.active);
    ensure!(
        environment.is_empty() || data.profiles.contains_key(environment),
        "unknown environment {environment}"
    );
    let mut vars = data.profiles.get(environment).cloned().unwrap_or_default();
    let mut unavailable_secrets = BTreeMap::new();
    for key in &data.secrets {
        let reference = format!("${{{key}}}");
        if requests.values().any(|req| req.source.contains(&reference)) {
            match data.secret(environment, key) {
                Ok(value) => {
                    vars.insert(key.clone(), value);
                }
                Err(error) => {
                    unavailable_secrets.insert(key.clone(), error);
                }
            }
        }
    }

    let root = data.directory_at(&workspace)?;
    let mut iterations = Vec::new();
    iterations
        .try_reserve_exact(flow.iterations)
        .context("too many iterations")?;
    iterations.resize_with(flow.iterations, Iteration::default);
    let started_at = SystemTime::now()
        .duration_since(UNIX_EPOCH)?
        .as_millis()
        .try_into()?;
    let mut id = 0;
    store::change_at(&workspace, |data| {
        id = data.allocate_id();
        Ok(())
    })?;
    let environment = (!environment.is_empty()).then(|| environment.to_owned());
    let mut run = Run {
        summary: RunSummary {
            id,
            flow_id: flow.id,
            flow_name: flow.name.clone(),
            environment: environment.clone(),
            iterations: flow.iterations,
            concurrency: flow.concurrency,
            local_only: flow.local_only,
            started_at,
            elapsed_ms: 0.,
            outcome: Outcome::Running,
            attempt: 0,
            stats: Stats::default(),
            occurrences: Vec::new(),
            warnings,
        },
        results: Vec::new(),
        execution: Execution {
            flow: flow.clone(),
            requests: requests
                .into_iter()
                .map(|(id, req)| (id, req.clone()))
                .collect(),
            vars,
            unavailable_secrets,
            environment,
            workspace,
            root,
        },
        iterations,
    };
    run.execute(false, control, &progress)?;
    Ok(run)
}

impl Run {
    pub fn can_retry(&self) -> bool {
        self.iterations.iter().any(|it| it.phase == Phase::Blocked)
    }

    pub fn can_resume(&self) -> bool {
        self.iterations.iter().any(|it| it.phase != Phase::Complete)
    }

    /// Retry each blocked iteration's current step, pausing before any later step.
    pub fn retry(&mut self, cancel: &AtomicBool, progress: impl Fn(Progress) + Sync) -> Result<()> {
        self.execute(true, Control::External(cancel), &progress)
    }

    pub fn retry_controlled(
        &mut self,
        control: &RunControl,
        progress: impl Fn(Progress) + Sync,
    ) -> Result<()> {
        self.execute(true, Control::Managed(control), &progress)
    }

    /// Run incomplete iterations from their first unfinished step.
    pub fn resume(
        &mut self,
        cancel: &AtomicBool,
        progress: impl Fn(Progress) + Sync,
    ) -> Result<()> {
        self.execute(false, Control::External(cancel), &progress)
    }

    pub fn resume_controlled(
        &mut self,
        control: &RunControl,
        progress: impl Fn(Progress) + Sync,
    ) -> Result<()> {
        self.execute(false, Control::Managed(control), &progress)
    }

    fn execute(
        &mut self,
        retry: bool,
        control: Control<'_>,
        progress: &(impl Fn(Progress) + Sync),
    ) -> Result<()> {
        let eligible = |iteration: &Iteration| {
            if retry {
                iteration.phase == Phase::Blocked
            } else {
                iteration.phase != Phase::Complete
            }
        };
        let remaining = self.iterations.iter().filter(|it| eligible(it)).count();
        ensure!(
            remaining > 0,
            "{}",
            if retry {
                "no failed step to retry"
            } else {
                "no unfinished step to resume"
            }
        );
        let workers = remaining.min(self.execution.flow.concurrency);
        self.summary.attempt += 1;
        let worker = Worker {
            execution: &self.execution,
            control,
            progress,
            attempt: self.summary.attempt,
            start: Instant::now(),
            offset: self.summary.elapsed_ms,
            reports: Mutex::new(Reports::with_latest(std::mem::take(&mut self.results))),
        };
        let work = Mutex::new(
            self.iterations
                .iter_mut()
                .enumerate()
                .filter(|(_, it)| eligible(it)),
        );
        let execute = || {
            loop {
                let next = work.lock().unwrap().next();
                let Some((index, state)) = next else { break };
                worker.iteration(index, state, retry);
            }
        };
        thread::scope(|scope| {
            // If the OS cannot start another work thread, the remaining workers can take its jobs.
            for _ in 1..workers {
                if thread::Builder::new().spawn_scoped(scope, execute).is_err() {
                    break;
                }
            }
            execute();
        });
        self.summary.elapsed_ms += millis(worker.start);
        let mut reports = worker.reports.into_inner().unwrap();
        reports
            .timeline
            .sort_by(|a, b| a.started_ms.total_cmp(&b.started_ms).then(a.id.cmp(&b.id)));
        self.summary.occurrences.extend(reports.timeline);
        self.results = reports.latest.into_values().collect();
        self.summary.outcome = if self
            .iterations
            .iter()
            .any(|it| it.phase == Phase::Cancelled)
        {
            Outcome::Cancelled
        } else if self.iterations.iter().any(|it| it.phase == Phase::Blocked) {
            Outcome::Failed
        } else if self.iterations.iter().any(|it| it.phase == Phase::Ready) {
            Outcome::Paused
        } else if self
            .results
            .iter()
            .any(|r| r.summary.outcome == Outcome::Cancelled)
        {
            Outcome::Cancelled
        } else if self
            .results
            .iter()
            .any(|r| r.summary.outcome == Outcome::Failed)
        {
            Outcome::Failed
        } else {
            Outcome::Succeeded
        };
        self.summary.stats = Stats::calculate(&self.summary.occurrences, self.summary.elapsed_ms);
        store::change_at(&self.execution.workspace, |data| {
            data.record_flow(self.summary.clone());
            Ok(())
        })?;
        progress(Progress::Finished(self.summary.clone()));
        Ok(())
    }
}

struct Worker<'a, F> {
    execution: &'a Execution,
    control: Control<'a>,
    progress: &'a F,
    attempt: usize,
    start: Instant,
    offset: f64,
    reports: Mutex<Reports>,
}

impl<F: Fn(Progress) + Sync> Worker<'_, F> {
    fn iteration(&self, index: usize, iteration: &mut Iteration, retry: bool) {
        let flow = &self.execution.flow;
        while iteration.next < flow.steps.len() {
            let run_cancel = self.control.signal();
            if run_cancel.load(Ordering::Relaxed) {
                iteration.phase = Phase::Cancelled;
                return;
            }
            let step_index = iteration.next;
            let step = &flow.steps[step_index];
            let parallel = step.requests.len() > 1;
            let block = self.control.register((index, step_index), parallel);
            let cancel = block.as_ref().map_or(run_cancel, |block| &block.signal);
            let mut vars = self.execution.vars.clone();
            vars.extend(iteration.vars.clone());
            let assignments = Mutex::new(Vars::new());
            let execute = |position, id| {
                self.request(
                    OccurrenceId {
                        iteration: index,
                        step: step_index,
                        position,
                    },
                    &self.execution.requests[&id],
                    &vars,
                    &assignments,
                    cancel,
                    parallel,
                )
            };
            let batch = if !parallel {
                vec![execute(0, step.requests[0])]
            } else {
                thread::scope(|scope| {
                    let threads: Vec<_> = step
                        .requests
                        .iter()
                        .copied()
                        .enumerate()
                        .map(|(position, id)| {
                            thread::Builder::new()
                                .spawn_scoped(scope, move || execute(position, id))
                        })
                        .collect();
                    threads
                        .into_iter()
                        .enumerate()
                        .map(|(position, thread)| match thread {
                            Ok(thread) => thread.join().unwrap(),
                            Err(err) => {
                                let id = OccurrenceId {
                                    iteration: index,
                                    step: step_index,
                                    position,
                                };
                                let req = &self.execution.requests[&step.requests[position]];
                                let mut summary = self.start_request(id, req, parallel);
                                summary.outcome = Outcome::Failed;
                                self.finish_request(OccurrenceResult {
                                    summary,
                                    error: Some(format!("Cannot start request: {err}")),
                                    response: None,
                                    truncated: false,
                                })
                            }
                        })
                        .collect()
                })
            };
            if batch.contains(&Outcome::Cancelled)
                && (run_cancel.load(Ordering::Relaxed) || !step.continue_on_error)
            {
                iteration.phase = Phase::Cancelled;
                return;
            }
            if batch.contains(&Outcome::Failed) && !step.continue_on_error {
                iteration.phase = Phase::Blocked;
                return;
            }
            iteration.vars.extend(assignments.into_inner().unwrap());
            iteration.next += 1;
            if retry {
                break;
            }
        }
        iteration.phase = if iteration.next == flow.steps.len() {
            iteration.vars.clear();
            Phase::Complete
        } else {
            Phase::Ready
        };
    }

    fn start_request(&self, id: OccurrenceId, req: &Request, parallel: bool) -> OccurrenceSummary {
        let summary = OccurrenceSummary {
            id,
            attempt: self.attempt,
            request_id: req.id,
            parallel,
            collection: req.collection.clone(),
            name: req.name.clone(),
            started_ms: self.offset + millis(self.start),
            elapsed_ms: 0.,
            timings: Vec::new(),
            status: None,
            bytes: 0,
            outcome: Outcome::Running,
        };
        (self.progress)(Progress::RequestStarted(summary.clone()));
        summary
    }

    fn request(
        &self,
        id: OccurrenceId,
        req: &Request,
        vars: &Vars,
        assignments: &Mutex<Vars>,
        cancel: &AtomicBool,
        parallel: bool,
    ) -> Outcome {
        let start = Instant::now();
        let mut summary = self.start_request(id, req, parallel);
        let execution = self.execution;
        let mut response = None;
        let result = (|| -> Result<()> {
            ensure!(!cancel.load(Ordering::Relaxed), "cancelled");
            let plan = dsl::parse(&req.source, Some(vars)).map_err(|error| {
                if let Some(undefined) = error.downcast_ref::<dsl::UndefinedVariable>()
                    && let Some(error) = execution.unavailable_secrets.get(&undefined.0)
                {
                    anyhow::anyhow!("{error:#}")
                } else {
                    error
                }
            })?;
            ensure!(
                plan.assign.is_none()
                    || execution.flow.local_only
                    || execution.environment.is_some(),
                "select an environment before assigning"
            );
            let res = response.insert(transfer::send_flow(&plan, &execution.root, cancel)?);
            summary.status = (res.status != 0).then_some(res.status);
            summary.bytes = res.bytes;
            summary.timings.clone_from(&res.timings);
            ensure!(!cancel.load(Ordering::Relaxed), "cancelled");
            ensure!(
                transfer::can_assign(res),
                "{}",
                res.filter_error
                    .clone()
                    .unwrap_or_else(|| format!("HTTP {}", res.status))
            );
            if let Some(key) = plan.assign {
                let value = res.output.trim_end();
                let mut assignments = assignments.lock().unwrap();
                ensure!(!cancel.load(Ordering::Relaxed), "cancelled");
                if !execution.flow.local_only {
                    let profile = execution
                        .environment
                        .as_deref()
                        .context("select an environment before assigning")?;
                    store::change_at(&execution.workspace, |data| {
                        data.set(profile, &key, value, true)
                    })?;
                    res.diagnostics
                        .push_str(&format!("\nSaved {key} to keyring"));
                }
                assignments.insert(key, value.to_owned());
            }
            Ok(())
        })();
        summary.elapsed_ms = millis(start);
        summary.outcome = match &result {
            Ok(()) => Outcome::Succeeded,
            Err(_) if cancel.load(Ordering::Relaxed) => Outcome::Cancelled,
            Err(_) => Outcome::Failed,
        };
        let mut error = result.err().map(|err| format!("{err:#}"));
        let truncated = clip_result(response.as_mut(), error.as_mut());
        self.finish_request(OccurrenceResult {
            summary,
            response,
            error,
            truncated,
        })
    }

    fn finish_request(&self, result: OccurrenceResult) -> Outcome {
        let summary = result.summary.clone();
        let outcome = summary.outcome;
        self.reports.lock().unwrap().record(result);
        (self.progress)(Progress::RequestFinished(summary));
        outcome
    }
}

fn millis(start: Instant) -> f64 {
    start.elapsed().as_secs_f64() * 1000.
}

fn one() -> usize {
    1
}

const PREVIEW_BUDGET: usize = 8 * 1024 * 1024;

#[derive(Default)]
struct Reports {
    timeline: Vec<OccurrenceSummary>,
    latest: BTreeMap<OccurrenceId, OccurrenceResult>,
    previews: VecDeque<(OccurrenceId, usize)>,
    preview_bytes: usize,
}

impl Reports {
    fn with_latest(mut results: Vec<OccurrenceResult>) -> Self {
        results.sort_by(|a, b| {
            (a.summary.started_ms + a.summary.elapsed_ms)
                .total_cmp(&(b.summary.started_ms + b.summary.elapsed_ms))
        });
        let mut reports = Self::default();
        for result in results {
            reports.insert_latest(result);
        }
        reports
    }

    fn record(&mut self, result: OccurrenceResult) {
        self.timeline.push(result.summary.clone());
        self.insert_latest(result);
    }

    fn insert_latest(&mut self, result: OccurrenceResult) {
        let id = result.summary.id;
        let size = preview_size(&result);
        if self
            .latest
            .insert(id, result)
            .is_some_and(|old| preview_size(&old) != 0)
            && let Some(index) = self.previews.iter().position(|(key, _)| *key == id)
            && let Some((_, size)) = self.previews.remove(index)
        {
            self.preview_bytes -= size;
        }
        if size != 0 {
            self.previews.push_back((id, size));
            self.preview_bytes += size;
        }
        while self.preview_bytes > PREVIEW_BUDGET {
            let (id, size) = self.previews.pop_front().unwrap();
            let result = self.latest.get_mut(&id).unwrap();
            result.response = None;
            result.error = None;
            result.truncated = true;
            self.preview_bytes -= size;
        }
    }
}

fn preview_size(result: &OccurrenceResult) -> usize {
    let response_bytes = result.response.as_ref().map_or(0, |res| {
        [
            &res.raw,
            &res.output,
            &res.headers,
            &res.sent,
            &res.cookies,
            &res.redirects,
            &res.connection,
            &res.diagnostics,
        ]
        .iter()
        .map(|s| s.capacity())
        .sum::<usize>()
            + res.filter_error.as_ref().map_or(0, String::capacity)
    });
    response_bytes + result.error.as_ref().map_or(0, String::capacity)
}

fn clip_result(response: Option<&mut Response>, error: Option<&mut String>) -> bool {
    // The uncut output has already been used for assignments and any output file.
    const PREVIEW_LIMIT: usize = 64 * 1024;
    fn clip(text: &mut String) -> bool {
        if text.len() <= PREVIEW_LIMIT {
            return false;
        }
        text.truncate(text.floor_char_boundary(PREVIEW_LIMIT));
        text.shrink_to_fit();
        true
    }
    let mut truncated = error.is_some_and(clip);
    if let Some(res) = response {
        truncated |= res.filter_error.as_mut().is_some_and(clip);
        for text in [
            &mut res.raw,
            &mut res.output,
            &mut res.headers,
            &mut res.sent,
            &mut res.cookies,
            &mut res.redirects,
            &mut res.connection,
            &mut res.diagnostics,
        ] {
            truncated |= clip(text);
        }
    }
    truncated
}

impl Stats {
    fn calculate(occurrences: &[OccurrenceSummary], elapsed_ms: f64) -> Self {
        let mut stats = Self::default();
        let mut timings = Vec::with_capacity(occurrences.len());
        for result in occurrences {
            match result.outcome {
                Outcome::Succeeded => stats.succeeded += 1,
                Outcome::Failed => stats.failed += 1,
                Outcome::Cancelled => stats.cancelled += 1,
                _ => continue,
            }
            stats.total += 1;
            stats.bytes = stats.bytes.saturating_add(result.bytes);
            timings.push(result.elapsed_ms);
            if let Some(status) = result.status {
                *stats.statuses.entry(status).or_insert(0) += 1;
            }
        }
        if !timings.is_empty() {
            timings.sort_unstable_by(f64::total_cmp);
            let count = timings.len();
            let percentile =
                |fraction: f64| timings[((count as f64 * fraction).ceil() as usize) - 1];
            stats.min_ms = timings[0];
            stats.max_ms = timings[count - 1];
            stats.avg_ms = timings.iter().sum::<f64>() / count as f64;
            stats.p50_ms = percentile(0.5);
            stats.p95_ms = percentile(0.95);
            stats.p99_ms = percentile(0.99);
        }
        if elapsed_ms > 0. {
            stats.requests_per_second = stats.total as f64 * 1000. / elapsed_ms;
        }
        stats
    }
}

#[cfg(test)]
mod tests;
