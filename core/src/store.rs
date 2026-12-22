use crate::{
    dsl::{Vars, key},
    flow::{Flow, RunSummary},
};
use anyhow::{Context, Result, ensure};
use serde::{Deserialize, Serialize};
use std::{
    collections::{BTreeMap, BTreeSet},
    fs,
    io::Write,
    path::{Path, PathBuf},
};
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct Request {
    pub id: u64,
    pub collection: String,
    pub name: String,
    pub source: String,
    pub created_by: String,
}
#[derive(Clone, Default, Debug, Serialize, Deserialize)]
#[serde(default)]
pub struct Data {
    pub next: u64,
    pub requests: Vec<Request>,
    pub delete_requests: BTreeSet<String>,
    pub keys: BTreeSet<String>,
    pub secrets: BTreeSet<String>,
    pub profiles: BTreeMap<String, Vars>,
    pub active: String,
    pub history: Vec<String>,
    pub flows: Vec<Flow>,
    pub flow_history: Vec<RunSummary>,
    pub pending_flow_deletions: BTreeSet<u64>,
    pub root: Option<PathBuf>,
    pub bindings: Vars,
}
impl Data {
    pub fn add(&mut self, collection: &str, name: &str, source: &str, by: &str) -> u64 {
        let id = self.allocate_id();
        self.requests.push(Request {
            id,
            collection: collection.into(),
            name: name.into(),
            source: source.into(),
            created_by: by.into(),
        });
        id
    }
    pub fn add_flow(&mut self, mut flow: Flow) -> u64 {
        let id = self.allocate_id();
        flow.id = id;
        self.flows.push(flow);
        id
    }
    pub fn review_flow_delete(&mut self, id: u64, approve: bool) -> Result<()> {
        ensure!(
            self.pending_flow_deletions.remove(&id),
            "no pending deletion"
        );
        if approve {
            self.flows.retain(|flow| flow.id != id);
        }
        Ok(())
    }
    pub(crate) fn allocate_id(&mut self) -> u64 {
        self.next += 1;
        self.next
    }
    pub(crate) fn record_flow(&mut self, summary: RunSummary) {
        self.flow_history.retain(|run| run.id != summary.id);
        self.flow_history.insert(0, summary);
        self.flow_history.truncate(500);
    }
    pub fn profile(&mut self, name: &str) -> Result<()> {
        ensure!(!name.trim().is_empty(), "name required");
        self.profiles.entry(name.into()).or_default();
        self.active = name.into();
        Ok(())
    }
    pub fn review_delete(&mut self, collection: &str, approve: bool) -> Result<()> {
        ensure!(
            self.delete_requests.remove(collection),
            "no pending deletion"
        );
        if approve {
            self.requests.retain(|r| r.collection != collection);
        }
        Ok(())
    }
    pub fn record(&mut self, line: String) {
        self.history.insert(0, line);
        self.history.truncate(500)
    }
    fn entry(&self, profile: &str, k: &str) -> Result<keyring::Entry> {
        let id = serde_json::to_string(&(std::env::current_dir()?, profile, k))?;
        Ok(keyring::Entry::new("curlman", &id)?)
    }
    pub fn set(&mut self, profile: &str, k: &str, v: &str, secret: bool) -> Result<()> {
        ensure!(
            key(k) && self.profiles.contains_key(profile),
            "select a profile and enter a valid key"
        );
        if secret || self.secrets.contains(k) {
            for (name, values) in &self.profiles {
                if name != profile
                    && let Some(old) = values.get(k)
                {
                    self.entry(name, k)?.set_password(old)?;
                }
            }
            self.entry(profile, k)?.set_password(v)?;
            self.secrets.insert(k.into());
            for values in self.profiles.values_mut() {
                values.remove(k);
            }
        } else {
            self.profiles
                .get_mut(profile)
                .unwrap()
                .insert(k.into(), v.into());
        }
        self.keys.insert(k.into());
        Ok(())
    }
    pub fn resolve(&self, profile: &str, src: &str) -> Result<Vars> {
        let mut vars = self.profiles.get(profile).cloned().unwrap_or_default();
        for k in &self.secrets {
            if src.contains(&format!("${{{k}}}")) {
                vars.insert(k.clone(), self.secret(profile, k)?);
            }
        }
        Ok(vars)
    }
    pub(crate) fn secret(&self, profile: &str, k: &str) -> Result<String> {
        self.entry(profile, k)?
            .get_password()
            .with_context(|| format!("keyring: {k}"))
    }
    pub fn directory(&self) -> Result<PathBuf> {
        self.directory_at(Path::new("."))
    }
    pub(crate) fn directory_at(&self, workspace: &Path) -> Result<PathBuf> {
        let path = self.root.as_deref().unwrap_or(Path::new("."));
        Ok(workspace.join(path).canonicalize()?)
    }
}
pub const FILE: &str = ".curlman.json";
pub fn read() -> Result<Data> {
    read_at(Path::new("."))
}
pub(crate) fn read_at(workspace: &Path) -> Result<Data> {
    let data = workspace.join(FILE);
    if data.try_exists()? {
        return Ok(serde_json::from_slice(&fs::read(data)?)?);
    }
    let mut d = Data::default();
    let legacy = workspace.join(".curlman");
    if legacy.is_file() {
        for part in fs::read_to_string(legacy)?
            .split("===")
            .map(str::trim)
            .filter(|x| !x.is_empty())
        {
            let (name, src) = if part.starts_with("curl") {
                ("", part)
            } else {
                part.split_once('\n').unwrap_or(("", part))
            };
            d.add(
                "Imported",
                if name.is_empty() { "Request" } else { name },
                src,
                "interface",
            );
        }
    }
    Ok(d)
}
pub fn change(f: impl FnOnce(&mut Data) -> Result<()>) -> Result<Data> {
    change_at(Path::new("."), f)
}
pub(crate) fn change_at(workspace: &Path, f: impl FnOnce(&mut Data) -> Result<()>) -> Result<Data> {
    let lock = fs::OpenOptions::new()
        .create(true)
        .truncate(false)
        .read(true)
        .write(true)
        .open(workspace.join(".curlman.lock"))?;
    fs2::FileExt::lock_exclusive(&lock)?;
    let mut d = read_at(workspace)?;
    f(&mut d)?;
    let mut file = tempfile::NamedTempFile::new_in(workspace)?;
    serde_json::to_writer_pretty(&mut file, &d)?;
    file.flush()?;
    file.persist(workspace.join(FILE))?;
    Ok(d)
}
