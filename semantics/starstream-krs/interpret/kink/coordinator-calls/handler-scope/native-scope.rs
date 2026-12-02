pub(super) async fn observe_raw(inputs: &Value) -> Result<Value> {
    ensure!(inputs["workspace"] == true, "expected a coordinator workspace");
    let (_, graph) = load_fixture(inputs, Path::new(".")).map_err(|error| anyhow!("{error}"))?;
    let graph = graph.map_err(|errors| anyhow!("native coordinator fixture resolution: {errors:?}"))?;
    let invocations: Vec<Invocation> = serde_json::from_value(inputs["invocations"].clone())?;
    let mut raw = Vec::new();
    for invocation in &invocations {
        let (execution, identities) = execute(&graph, invocation).await?;
        let projected = project(&execution, &identities)?;
        raw.push(json!({
            "entry": invocation.entry, "export": invocation.export, "arguments": invocation.arguments,
            "entry_statement": execution.transaction.statement.entry,
            "steps": execution.transaction.trace,
            "histories": execution.traces,
            "projected": projected,
        }));
    }
    Ok(json!(raw))
}
