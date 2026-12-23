# Portable data-only model-world snapshots

Portable Suppose records store external models as data-only JSON snapshots of scenario predictions, structural commitments, and provenance (`model_hash`, `data_hash`) rather than serializing live fitted model objects (such as `brmsfit` or Stan objects). Reopening a record never executes arbitrary deserialization or requires the originating modeling runtime, while downstream live-fit operations such as `projpred` run in R on a caller-supplied fit and link their portable comparison artifacts back to the snapshot via `model_hash` and `data_hash`.

## Considered Options

- **Serialize the live `brmsfit` inside records**: Rejected because `.rds`/Stan objects break JSON portability, introduce unsafe arbitrary deserialization, bloat bundles, and couple reopening to matching Stan/brms toolchain versions.
- **Store a local file path (`fit_path`) inside records**: Rejected because local paths break across machines and weaken reproducibility compared to content hashes.

## Consequences

- `inspect_model()` and bundled teaching examples open anywhere without `brms` or Stan installed.
- Operations requiring the live posterior object (refitting, sensitivity reweighting, `projpred` projection predictive selection) accept the live fit in R and validate identity against retained snapshots via `model_hash` and `data_hash`.
- Schema 14 snapshots remain readable as-is; new model-world capabilities bump the schema version only when new fields are used.
