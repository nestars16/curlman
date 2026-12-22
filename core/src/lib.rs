pub mod dsl;
mod filter;
pub mod flow;
pub mod store;
pub mod transfer;

pub fn validate(plan: &dsl::Plan) -> anyhow::Result<()> {
    anyhow::ensure!(
        plan.urls.len() == 1,
        "use separate requests for multiple URLs"
    );
    for stage in &plan.filters {
        filter::check(stage)?
    }
    Ok(())
}
