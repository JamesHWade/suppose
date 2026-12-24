# Sandboxed Console execution and staged artifact handoff

Suppose integrates `posit-dev/mcp-console` as an optional, OS-sandboxed persistent R, Python, and SQL execution environment (preferred when `mcp.console` is installed, keeping Deputy's built-in R session as a fallback) paired with a runtime-agnostic portable analysis journal and a strictly controlled data-only artifact handoff into inquiry records. Exploratory code runs inside the Console workspace against read-only snapshot copies of current record data and can never directly mutate Suppose claims, commitments, or accepted records; any generated artifact (such as a `suppose_model_world` snapshot, `suppose_projection` comparison, or prepared CSV) crosses into Suppose only as validated data-only JSON/CSV staged for explicit human review.

## Considered Options

- **Keep exploratory execution strictly isolated with manual copy/upload only**: Rejected because forcing users to hand-export and re-upload `brms` or `projpred` outputs produced in the same conversation adds unnecessary friction without improving safety over validated data-only JSON staging.
- **Allow Console code to write `.rds` fits or mutate live Suppose records directly**: Rejected because it breaks ADR-0001's no-arbitrary-deserialization guarantee and violates Suppose's core rule that human review owns all record acceptance.
- **Remove Deputy's R bundle immediately before dogfooding**: Rejected while `mcp-console` binary installation and async streaming are validated across environments; keeping Deputy's R bundle as fallback keeps existing workflows uninterrupted.

## Consequences

- `record_analysis()` adopts a runtime-agnostic execution schema covering `mcp-console` and `deputy` across R, Python, and SQL while preserving portable JSON round-trips.
- Console code can write to its own temporary folder and to one folder that Suppose makes in the session `working_dir`. Suppose treats every file there as untrusted: it follows no link, and removes the folder with the conversation.
- Chat can offer a file from that folder with `stage_console_artifact`. Suppose checks the file and keeps a copy with the conversation, so later changes to the file have no effect. Only the person can add it, in the Record drawer, and what they add keeps the file's hash and the execution that was running when it last changed. A table of measurements goes through the form that imports any other table, so there is one place to review what its columns mean.
- Current record observations and predictors are mirrored read-only into a regenerated subfolder of the session `working_dir` so agents can inspect attached data immediately without mutating Suppose state.
- Core Suppose APIs, `R CMD check`, and bundled examples remain 100% runnable without `mcp.console` or the `mcp-console` binary installed.
