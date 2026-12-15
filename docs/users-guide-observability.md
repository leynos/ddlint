# Observability adapter

The optional `observability` Cargo feature supplies a `tracing` and `metrics`
adapter for the parser. See the
[parser observability guide](parser-observability.md) for export and alerting
guidance. The library never initializes host subscribers or recorders.

Enable the supplied adapter in the application dependency:

<!-- tested-example: users-guide-observability-dependency -->
```toml
[dependencies]
ddlint = { path = "../ddlint", features = ["observability"] }
```

Initialize the application's tracing subscriber and metrics recorder, then
construct one `TelemetryObserver` and reuse it for parser calls:

<!-- tested-example: users-guide-observability-runner -->
```rust,no_run
use ddlint::{TelemetryObserver, parse_with_observer};

fn parse_sources(sources: &[&str]) {
    // Configure application telemetry before constructing the observer.
    let observer = TelemetryObserver::new();
    for source in sources {
        let _parsed = parse_with_observer(source, &observer);
    }
}
```
