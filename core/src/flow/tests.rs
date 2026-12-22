use super::*;
use std::{
    io::{BufRead, BufReader, Write},
    net::{SocketAddr, TcpListener, TcpStream},
    sync::Barrier,
    time::Duration,
};

fn request(data: &mut Data, url: SocketAddr, path: &str, suffix: &str) -> u64 {
    data.add(
        "Fixtures",
        path,
        &format!("GET http://{url}{path} --noproxy '*' --max-time 3 {suffix}"),
        "test",
    )
}

fn receive(listener: &TcpListener) -> (String, TcpStream) {
    let (mut stream, _) = listener.accept().unwrap();
    stream
        .set_read_timeout(Some(Duration::from_secs(3)))
        .unwrap();
    let mut reader = BufReader::new(&mut stream);
    let mut line = String::new();
    reader.read_line(&mut line).unwrap();
    let path = line.split_ascii_whitespace().nth(1).unwrap().to_owned();
    while line != "\r\n" {
        line.clear();
        assert_ne!(reader.read_line(&mut line).unwrap(), 0);
    }
    (path, stream)
}

fn reply(mut stream: TcpStream, status: u32, body: &str) {
    write!(
        stream,
        "HTTP/1.1 {status} Fixture\r\nContent-Length: {}\r\nConnection: close\r\n\r\n{body}",
        body.len()
    )
    .unwrap();
}

fn step(requests: &[u64]) -> Step {
    Step {
        requests: requests.to_vec(),
        ..Step::default()
    }
}

#[test]
fn validates_live_references_and_warns_for_parallel_duplicates() {
    let mut data: Data = serde_json::from_str(r#"{"next": 2, "history": ["legacy"]}"#).unwrap();
    assert!(data.flows.is_empty());
    assert!(data.flow_history.is_empty());
    let request = data.add("Examples", "Assign", "GET example.test => TOKEN", "test");
    let mut flow = Flow {
        name: "Group".into(),
        steps: vec![step(&[request, request])],
        ..Flow::default()
    };
    let warnings = validate(&flow, &data).unwrap();
    assert_eq!(warnings.len(), 1);
    assert!(warnings[0].contains("TOKEN"));
    let flow_id = data.add_flow(flow.clone());
    assert!(flow_id > request);
    data.requests.clear();
    assert!(
        validate(&flow, &data)
            .unwrap_err()
            .to_string()
            .contains("missing request")
    );
    flow.steps[0].requests.clear();
    assert!(validate(&flow, &data).is_err());
    assert_eq!(data.flows[0].steps[0].requests, [request, request]);
    assert!(data.review_flow_delete(flow_id, true).is_err());
    data.pending_flow_deletions.insert(flow_id);
    data.review_flow_delete(flow_id, false).unwrap();
    assert_eq!(data.flows.len(), 1);
    data.pending_flow_deletions.insert(flow_id);
    data.review_flow_delete(flow_id, true).unwrap();
    assert!(data.flows.is_empty());
}

#[test]
fn simultaneous_iterations_isolate_assignments_and_preserve_duplicate_positions() {
    let workspace = tempfile::tempdir().unwrap();
    let server = TcpListener::bind("127.0.0.1:0").unwrap();
    let url = server.local_addr().unwrap();
    let id = store::change_at(workspace.path(), |data| {
        let assign = request(data, url, "/assign", "=> TOKEN");
        let check = request(data, url, "/check/${TOKEN}", "");
        data.add_flow(Flow {
            name: "Local variables".into(),
            steps: vec![step(&[assign]), step(&[check, check])],
            local_only: true,
            iterations: 2,
            concurrency: 2,
            ..Flow::default()
        });
        Ok(())
    })
    .unwrap()
    .flows[0]
        .clone();
    let server = thread::spawn(move || {
        // Require both iterations to enter the first step before either response.
        let requests = [receive(&server), receive(&server)];
        for ((path, connection), token) in requests.into_iter().zip(["alfa", "bravo"]) {
            assert_eq!(path, "/assign");
            reply(connection, 200, token);
        }
        // Require all four occurrences, including duplicates, before responding.
        let responses: Vec<_> = (0..4).map(|_| receive(&server)).collect();
        for (path, stream) in responses {
            reply(stream, 200, &path);
        }
    });
    let cancel = AtomicBool::new(false);
    let run = run_at(
        workspace.path(),
        &id,
        None,
        Control::External(&cancel),
        |_| {},
    )
    .unwrap();
    assert_eq!(run.summary.outcome, Outcome::Succeeded);
    assert_eq!(run.summary.stats.total, 6);
    assert_eq!(run.summary.stats.statuses[&200], 6);
    assert!(run.summary.stats.requests_per_second > 0.);
    assert!(run.summary.stats.p99_ms >= run.summary.stats.p50_ms);
    server.join().unwrap();
    let mut tokens = Vec::new();
    for (index, results) in run.results.as_chunks::<3>().0.iter().enumerate() {
        let token = &results[0].response.as_ref().unwrap().output;
        tokens.push(token);
        for (position, result) in results[1..].iter().enumerate() {
            assert_eq!(
                result.summary.id,
                OccurrenceId {
                    iteration: index,
                    step: 1,
                    position
                }
            );
            assert_eq!(
                result.response.as_ref().unwrap().output,
                format!("/check/{token}")
            );
            assert_eq!(result.summary.timings.len(), 5);
        }
    }
    assert_ne!(tokens[0], tokens[1]);
    let data = store::read_at(workspace.path()).unwrap();
    assert!(data.history.is_empty());
    assert!(data.keys.is_empty());
    assert_eq!(data.flow_history.len(), 1);
    assert_eq!(data.flow_history[0].id, run.summary.id);
}

#[test]
fn retry_then_resume_keep_context_and_persist_one_redacted_history_group() {
    let workspace = tempfile::tempdir().unwrap();
    let listener = TcpListener::bind("127.0.0.1:0").unwrap();
    let url = listener.local_addr().unwrap();
    let data = store::change_at(workspace.path(), |data| {
        data.profile("Pinned")?;
        data.set("Pinned", "PREFIX", "initial", false)?;
        data.profile("Active")?;
        data.set("Active", "PREFIX", "other", false)?;
        let setup = request(data, url, "/setup", "=> TOKEN");
        let flaky = request(data, url, "/flaky/${PREFIX}/${TOKEN}", "--fail");
        let sibling = request(data, url, "/sibling", "");
        let final_id = request(data, url, "/verify/${PREFIX}/${TOKEN}", "");
        data.add_flow(Flow {
            name: "Recovery".into(),
            local_only: true,
            environment: Some("Pinned".into()),
            steps: vec![step(&[setup]), step(&[flaky, sibling]), step(&[final_id])],
            ..Flow::default()
        });
        Ok(())
    })
    .unwrap();
    let token = "ephemeral-token-value";
    let server = thread::spawn(move || {
        let (path, connection) = receive(&listener);
        assert_eq!(path, "/setup");
        reply(connection, 200, token);
        for flaky_status in [503, 200] {
            let pair = [receive(&listener), receive(&listener)];
            for (path, connection) in pair {
                if path == "/sibling" {
                    reply(connection, 200, "sibling body");
                } else {
                    assert_eq!(path, format!("/flaky/initial/{token}"));
                    reply(connection, flaky_status, "flaky body");
                }
            }
        }
        let (path, connection) = receive(&listener);
        assert_eq!(path, format!("/verify/initial/{token}"));
        reply(connection, 200, "verified");
    });
    let control = RunControl::default();
    let mut run = run_at(
        workspace.path(),
        &data.flows[0],
        Some("Active"),
        Control::Managed(&control),
        |_| {},
    )
    .unwrap();
    assert_eq!(run.summary.outcome, Outcome::Failed);
    assert_eq!(run.summary.environment.as_deref(), Some("Pinned"));
    assert_eq!(run.results.len(), 3);
    assert_eq!(run.results[1].summary.status, Some(503));
    assert_eq!(run.results[2].summary.outcome, Outcome::Succeeded);
    assert!(run.can_retry());
    store::change_at(workspace.path(), |data| {
        data.set("Pinned", "PREFIX", "changed", false)
    })
    .unwrap();
    run.retry_controlled(&RunControl::default(), |_| {})
        .unwrap();
    assert_eq!(run.summary.outcome, Outcome::Paused);
    assert!(!run.can_retry());
    assert!(run.can_resume());
    assert_eq!(run.results[0].summary.attempt, 1);
    assert_eq!(run.results[1].summary.attempt, 2);
    run.resume_controlled(&RunControl::default(), |_| {})
        .unwrap();
    assert_eq!(run.summary.outcome, Outcome::Succeeded);
    assert!(!run.can_resume());
    assert_eq!(run.results.len(), 4);
    assert_eq!(run.summary.stats.total, 6);
    assert_eq!(run.summary.stats.failed, 1);
    assert_eq!(run.summary.occurrences.len(), 6);
    assert_eq!(run.summary.attempt, 3);
    server.join().unwrap();
    let data = store::read_at(workspace.path()).unwrap();
    assert_eq!(data.flow_history.len(), 1);
    assert_eq!(data.flow_history[0].id, run.summary.id);
    assert_eq!(data.flow_history[0].attempt, 3);
    assert!(!data.keys.contains("TOKEN"));
    let history = serde_json::to_string(&data.flow_history).unwrap();
    assert!(!history.contains(token));
    assert!(!history.contains("sibling body"));
}

#[test]
fn cancelling_one_block_allows_other_iterations_and_continue_on_error() {
    let workspace = tempfile::tempdir().unwrap();
    let listener = TcpListener::bind("127.0.0.1:0").unwrap();
    let url = listener.local_addr().unwrap();
    let mut flow = store::change_at(workspace.path(), |data| {
        let parallel = request(data, url, "/parallel", "");
        let later = request(data, url, "/later", "");
        data.add_flow(Flow {
            name: "Cancel a block".into(),
            steps: vec![
                Step {
                    continue_on_error: true,
                    ..step(&[parallel, parallel])
                },
                step(&[later]),
            ],
            iterations: 2,
            concurrency: 2,
            ..Flow::default()
        });
        Ok(())
    })
    .unwrap()
    .flows[0]
        .clone();
    let server = thread::spawn(move || {
        for _ in 0..7 {
            let (_, connection) = receive(&listener);
            reply(connection, 200, "ok");
        }
    });
    let barrier = Barrier::new(2);
    let control = RunControl::default();
    let cancel_first_block = |control: &RunControl, event| {
        if let Progress::RequestStarted(item) = event
            && item.id.iteration == 0
            && item.parallel
        {
            if item.id.position == 0 {
                assert!(control.cancel_block(item.id.iteration, item.id.step));
            }
            barrier.wait();
        }
    };
    let run = run_at(
        workspace.path(),
        &flow,
        None,
        Control::Managed(&control),
        |event| cancel_first_block(&control, event),
    )
    .unwrap();
    assert_eq!(run.summary.outcome, Outcome::Cancelled);
    assert_eq!(run.summary.stats.cancelled, 2);
    assert_eq!(run.results[2].summary.outcome, Outcome::Succeeded);
    assert_eq!(run.summary.stats.succeeded, 4);
    assert!(!run.can_resume());
    assert!(!control.is_cancelled());
    assert!(!control.cancel_block(0, 0));

    flow.iterations = 1;
    flow.steps[0].continue_on_error = false;
    let control = RunControl::default();
    let mut run = run_at(
        workspace.path(),
        &flow,
        None,
        Control::Managed(&control),
        |event| cancel_first_block(&control, event),
    )
    .unwrap();
    assert_eq!(run.summary.outcome, Outcome::Cancelled);
    assert_eq!(run.results.len(), 2);
    assert!(run.can_resume());
    assert!(!run.can_retry());
    run.resume_controlled(&RunControl::default(), |_| {})
        .unwrap();
    assert_eq!(run.summary.outcome, Outcome::Succeeded);
    assert_eq!(run.summary.stats.cancelled, 2);
    assert_eq!(run.summary.stats.succeeded, 3);
    server.join().unwrap();

    let control = RunControl::default();
    let run = run_at(
        workspace.path(),
        &flow,
        None,
        Control::Managed(&control),
        |event| {
            if matches!(event, Progress::RequestStarted(_)) {
                control.cancel_all();
            }
        },
    )
    .unwrap();
    assert_eq!(run.summary.outcome, Outcome::Cancelled);
    assert!(control.is_cancelled());
    assert!(run.can_resume());
    assert!(run.results.iter().all(|result| result.summary.id.step == 0));
}

#[test]
fn preview_cache_evicts_payloads_but_retains_every_occurrence() {
    let mut reports = Reports::default();
    let count = 130;
    for iteration in 0..count {
        let body = "λ".repeat(48 * 1024);
        let mut response = Response {
            raw: body.clone(),
            output: body,
            ..Default::default()
        };
        let truncated = clip_result(Some(&mut response), None);
        assert!(truncated);
        reports.record(OccurrenceResult {
            summary: OccurrenceSummary {
                id: OccurrenceId {
                    iteration,
                    step: 0,
                    position: 0,
                },
                attempt: 1,
                request_id: 1,
                parallel: false,
                collection: "Tests".into(),
                name: "Large body".into(),
                started_ms: 0.,
                elapsed_ms: 1.,
                timings: Vec::new(),
                status: Some(200),
                bytes: 96 * 1024,
                outcome: Outcome::Succeeded,
            },
            response: Some(response),
            error: None,
            truncated,
        });
        assert!(reports.preview_bytes <= PREVIEW_BUDGET);
    }
    assert_eq!(reports.latest.len(), count);
    assert_eq!(reports.timeline.len(), count);
    assert!(
        reports
            .latest
            .first_key_value()
            .unwrap()
            .1
            .response
            .is_none()
    );
    assert!(
        reports
            .latest
            .last_key_value()
            .unwrap()
            .1
            .response
            .is_some()
    );
}
