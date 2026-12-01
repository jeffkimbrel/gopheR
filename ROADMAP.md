# gopheR + GopherScout Roadmap

Consolidated ideas and planned features across the gopheR R package and GopherScout desktop app.
Amplicon-specific items that aren't yet implemented also live here alongside their design docs in `AMPLICON_PLANNING.md`.

---

## gopheR — Data / Schema

### Wildcard object type for universal spec entries

Some result keys (`note`) and file roles (`general`) apply to every object type. Currently each must be inserted per-type in `object_result_spec` and `object_file_type_spec`, and must be repeated whenever a new object type is added.

**Proposed:** add `object_type = '*'` as a reserved row in the `object_type` table. Validation logic checks the specific type AND `*`. FK still holds; no second table needed. GopherScout type dropdowns would need to filter out `*`.

---

### `consolidate_files()`

Move or copy files from scattered locations into a single organized directory, verify checksums, and update the database with new paths.

**Proposed signature:**
```r
consolidate_files(
  dest_dir,
  object_type   = NULL,   # filter by object type (e.g. "genome", "readset")
  file_role     = NULL,   # filter by file role (e.g. "patric_annotation")
  workflow_id   = NULL,   # scope to one workflow's output files
  mode          = c("copy", "move"),
  validate_only = FALSE,
  db_path       = NULL
)
```

**Intended behavior:**
1. Query matching rows from `object_file` and/or `workflow_file`
2. Compute source checksum if missing; warn and skip if source path doesn't exist
3. Copy/move to `dest_dir`, preserving structure as `dest_dir/{object_id}/{file_role}/filename`
4. Verify destination checksum matches source
5. `UPDATE` DB with new path and verified checksum

**Open design questions:**
- Flat vs. structured destination (flat risks name collisions across objects)
- Directory-type paths (e.g. PATRIC annotation folders): copy whole tree, checksum as manifest (sorted md5sum of all files inside)
- Conflict at destination: skip silently if checksum matches; error if checksum differs
- Whether to handle both `object_file` and `workflow_file` in one function or separately

---

### `split_den(study_id)`

Split a multi-study den into per-study dens.

---

### Full provenance graph via igraph/ggraph

Large-scale graph output from R using tools that can handle thousands of nodes.
GopherScout's built-in graph is intentionally capped at ~200 nodes for interactive use.

---

### Unit enforcement

Enforce that a given result key always uses the unit from `object_result_spec`.
Currently advisory — bundle-provided unit can override silently.

---

### Post-ingestion SQL dump

After ingestion, write a diffable SQL text dump to `archive/dens/` so git tracks readable history
instead of binary snapshots.

---

### AI-assisted bundle generation

Agent that reads a folder of bioinformatics tool outputs (coverage TSVs, CheckM tables, assembly stats)
and a plain-English description of what was run, then drafts a gopheR bundle for review.
Handles ID mapping, edge inference, and bulk row generation.

---

### `/prep-analysis` skill — provenance-aware data extraction

A Claude Code custom command (`.claude/commands/prep-analysis.md`) that ships alongside a den and generates reproducible scripts for extracting data from the actual bioinformatics files tracked in the database.

**What it does:**
- User describes an extraction goal in plain English ("give me all protein sequences for K02678 for the ARW1 MAGs")
- Agent queries the den to find matching objects and their file paths via `object_file`
- Proposes a strategy for confirmation, then generates a self-contained Python or bash script with real paths hardcoded from the database
- User copies the script to wherever the data lives and runs it

**Why scripts, not direct execution:**
Files may live on a remote server, HPC, or different filesystem than the den. A generated script is portable, reproducible, and auditable. The user can tweak it before running.

**What the skill document embeds:**
- Knowledge of common file roles and their formats (`kegg_annotation` TSV columns, `protein_fasta`, `gff`)
- Standard extraction patterns (seqkit for FASTA extraction, awk/python for TSV parsing)
- Header annotation conventions (prepend genome ID when merging sequences across objects)
- SQL patterns for traversing the provenance graph to find the right files

**Distinct from `/fill-bundle`:** fill-bundle ingests data in; prep-analysis extracts data out. Different mental model, separate skill.

**Uncertainty tiers — the skill must be explicit about what it knows and doesn't:**

- *Tier 1 — database-visible (agent checks before generating):* which objects have the required file roles registered, which don't. Always produce a coverage report first: "8 of 12 ARW1 MAGs have `kegg_annotation` files registered; the following 4 do not: ..."
- *Tier 2 — unknown until runtime (built into generated script):* whether the file exists at the registered path, whether column headers match the expected format, whether the target KO appears at all. Scripts always include header validation with a clear error on mismatch, and produce a per-object summary log (hits found, file not found, unexpected format) alongside the output.
- *Tier 3 — unknowable (stated explicitly):* file contents may have changed since ingestion; paths may be stale if files moved. The agent states this upfront.

**Self-validating scripts — use database ground truth as runtime assertions:**

Even when the exact output count can't be known ahead of time, the database provides anchors the script can assert against:
- Number of input files processed should equal the count of registered files for the object set
- Output should contain sequences from at most N objects (one locus tag per genome per KO, typically)
- If file checksums are registered, validate them before parsing — a mismatch means the file changed since ingestion

With richer provenance stored in gopheR (e.g., per-genome KO hit counts stored as result keys at annotation time), the assertions become exact: "output FASTA should contain exactly 16 sequences." This is a feedback loop — the more quantitative results are stored at ingest, the stronger the validation anchors available to prep-analysis scripts. Storing annotation statistics as results is therefore doubly valuable: browsable in GopherScout and usable as script assertions.

---

## gopheR — Amplicon

### `merge_abundances(primer_set_id, cluster_type, workflow_id = NULL)`

Deferred until core amplicon ingest has been validated on real data. (Core validated 2026-06-17; this function is next.)

**What it does:**
1. Find all `amplicon` objects with `object_subtype == primer_set_id`
2. For each amplicon, locate its abundance matrix TSV via `object_file(file_role = "abundance_matrix")`
3. Read each TSV; remap local ASV labels → `asv_id` via `amplicon_asv`
4. Join `asv_id` → `cluster_id` via `asv_cluster` for the given `cluster_type` (most recent workflow if `workflow_id = NULL`)
5. Sum abundance across ASVs that collapsed into the same cluster
6. Outer-join all study matrices on sample columns
7. Return merged tibble: rows = cluster_ids, columns = all sample readset IDs

**Dependencies that must work first:**
- `read_amplicon()` must have populated `amplicon_asv` with correct label → asv_id mappings
- `read_clustering()` must have populated `asv_cluster` with correct cluster assignments
- `workflow_file` must have valid paths to abundance TSVs that still exist on disk
- Sample column names in the TSVs must match readset object IDs (or `sample_map` was applied)

---

## GopherScout — UI / Features

### Amplicon browsing

`amplicon` objects appear in the Objects tab and graph as first-class objects. What's missing is visibility into the amplicon-specific tables (`asv`, `amplicon_asv`, `asv_taxonomy`):

- **ASV count** on `amplicon` detail panel — query `amplicon_asv` for count of ASVs in this amplicon
- **Taxonomy summary** — top taxa from `asv_taxonomy` for a given `amplicon`, grouped by rank
- **Cross-amplicon ASV overlap** — shared global `asv_id`s between two `amplicon` objects

Scope and design TBD; deferred until the R amplicon layer is stable across multiple datasets.

---

### Context menu / "send to" pattern

- Right-click a chart bar in Overview → "Send to Export" — resolves bar's category value into a filter token and navigates to Export with it pre-applied
- Extend to graph nodes (right-click → send all children to export) and detail panel relationship lists

---

### Canned views / `views` table

- Add a `views` table to the gopheR schema — rows define named visualizations (scatter plot, grouped bar, summary card) with fields, axes, and filters; GopherScout reads and renders them dynamically
- Scatter plots as the first view type — completeness vs. contamination is the obvious first use case
- Taxonomy string parsing in `color_by` should be generic — GTDB, RDP, SILVA, UNITE all have different conventions; an `extract:` field in the view definition keeps this open

---

### Remote database access

"Open from URL" — fetches a SQLite from a GitHub raw URL, caches for the session, enforces read-only mode.
Enables sharing a master database publicly without giving write access. No gopheR changes needed.

---

### Write mode (local databases only)

- Add/edit objects, workflows, results with validated forms; autocomplete against existing IDs and spec tables
- Auto-backup before writes; restore on transaction failure
- Would need gopheR's validation logic accessible as a shared library or duplicated in Rust

---

### Chat / LLM

- Chat tab — natural language interface; LLM receives schema (object types, edge types, result keys from `get_all_specs`) + `agent_context` from `den.yaml` as system context; generates SQL SELECT and runs it automatically (read-only, no approval needed); results rendered in the export table
- "Send to Export" button on chat results feeds object IDs into the Export tab for download
- Handles cross-lineage queries that filter tokens can't express ("MAGs from samples that also have metabolomics data")
- API key stored in `~/Library/Application Support/GopherScout/config.yaml`, entered once in Settings tab
- Anthropic API called directly from JS via `fetch()`; no Rust proxy needed
- Complementary to `/prep-analysis` skill: chat queries metadata, prep-analysis extracts file contents

---

### Settings tab

API keys, model selection, theme, default tab, table page size, backup location.

---

### Known issues & hardening (from 2026-12-01 code review, v0.11.2)

Found by reading the code; not all reproduced in the running app. File references are in the gopherscout repo.

**High priority**

- **Escape database values in HTML.** Labels, descriptions, paths, ids and result values are interpolated into `innerHTML` templates and `data-*`/`title` attributes without escaping (object/edge/people tables, detail panel, export table, legends, map popups). A quote in a value breaks the markup; a hostile `.den` can inject script. With `csp: null` and `withGlobalTauri: true`, injected script can call any Tauri command (`write_den_yaml`, `update_*`, `save_file`). Add an `esc()` helper, sanitize external-ID `url_pattern` schemes (`javascript:`), and set a real CSP. Becomes critical if "Remote database access" is built.
- **Null `created_by` breaks Objects search.** Inline edit can save NULL, then `obj.created_by.toLowerCase()` throws in `filterObjects` (`main.js` ~638, ~654) and the table stops filtering. The row also renders the text "null".
- **People dropdown can silently clear `created_by`.** The inline `<select>` only preselects an exact `person_id` match (`main.js` ~974-981); if the stored value doesn't match, or `get_people` failed, it defaults to "— none —" and Enter saves NULL. Add the current value as an option, skip the save when unchanged, and surface `get_people` errors.
- **Unreadable/invalid `den.yaml` is treated as an empty config.** `open_database` (`lib.rs` ~35-39) turns read and parse errors into `{}`; the next settings save (e.g. a zoom change) overwrites the user's file. Surface the error and refuse to write. `denSet` (`main.js` ~67-79) can also write a stub when the cache is null.

**Medium priority**

- **Set `busy_timeout` (~5 s) on every connection** (`db.rs` `Database::open`). With the default of 0, any read or write fails immediately with "database is locked" while gopheR (or another process) holds a write lock.
- **Open read commands with `SQLITE_OPEN_READ_ONLY`.** Every command currently opens read-write with `CREATE`, so a moved/renamed den silently becomes a new 0-byte file, and `get_people` then panics on `columns[0]` (`db.rs` ~513).
- **Safer backups before inline edits.** `backup_database` is a plain `fs::copy` of the main file (misses `-wal` contents if WAL is on) and names files to the second, so two backups can collide. Use SQLite's backup API or `VACUUM INTO`, with sub-second or unique names.
- **Atomic `den.yaml` writes** (write temp file, then rename). Also preserves comments and key order, which the JSON round-trip currently drops. Serialize concurrent `write_den_yaml` calls.
- **Restrict path arguments** to `save_file`, `read_den_yaml`, `write_den_yaml` and `open_database` (e.g. only the open den's sibling `den.yaml`).
- **Detail panel races.** Rapid row clicks can leave the panel showing the wrong object (no request token in `showObjectDetails`/`showWorkflowDetails`/`showEdgeDetails`).
- **Reset state on Close Den / open another.** `selectedObjectId`/`EdgeKey`/`WorkflowId`, integrity results, Leaflet instances and specs persist across dens; `loadAllSpecs` swallows errors so the previous den's specs can stay.
- **Nullable columns read into non-Option Rust types** (`GopherResult.value`, `workflow_id`, `created_by`): one NULL row can make `get_objects`/`get_object_details` fail entirely.
- **Inline edit loads People incorrectly.** Editing `created_by` before opening the People tab sets `allPeopleLoaded` without building the table, leaving that tab with no headers or "+ Add Person".
- **Performance on large dens.** Debounce Objects search (rebuilds the whole tbody per keystroke); fix O(N²) integrity checks (`allObjects.some` inside filters, per-object BFS with `queue.shift`); stop recomputing export rows inside the sort comparator; fix `expandSetsForExport` (`includes` inside a filter).

**Low priority**

- Edit commands ignore the affected-row count, so editing a nonexistent id reports success.
- Double-submit on inline edit (Enter then ✓, or Enter twice); the input isn't disabled while saving.
- TSV export only quotes values containing a tab; newlines and `"` corrupt the file.
- `querySelector` built from raw ids throws for ids containing `"` or `\`, so the row click does nothing.
- Leaflet mini-map is not destroyed when navigating from a mapped object to an unmapped one.
- Edge description lookup in `get_edge_details` ignores parent/child types (`LIMIT 1` by `edge_type`), unlike `get_all_specs`.
- Table view and detail view pick the "latest" result differently (`workflow.created_at` + INNER JOIN vs `workflow_date` + LEFT JOIN) and can disagree.
- `validate_gopher_schema` checks table names only; `result_table` silently falls back to `result`.
- `loadDatabase` updates globals before `loadAllResults`/`loadAllFiles`, so a failure leaves the UI half-loaded.
- Version numbers drift: only `tauri.conf.json` is bumped per release; `package.json` (0.9.6) and `Cargo.toml` (0.2.0) show in build logs. Consider making `Cargo.toml` the single source.
- `.app` bundle identifier (`com.gopherscout.app`) ends in `.app`; Tauri warns about it.
- README/DETAILS.md in gopheR still describe GopherScout as read-only (inline editing arrived in 0.11.0).

---

### GitHub Actions build pipeline

Automated cross-platform builds (macOS DMG, Windows MSI/EXE, Linux AppImage) triggered on version tags.
See `.github/workflows/` once wired up.

---

### Long-shot / future

- Mobile read-only app — Tauri supports iOS/Android
