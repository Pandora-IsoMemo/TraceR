# TraceR

<!-- badges: start -->
[![R-CMD-check](https://github.com/Pandora-IsoMemo/TraceR/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/Pandora-IsoMemo/TraceR/actions/workflows/R-CMD-check.yaml)
[![pkgdown](https://github.com/Pandora-IsoMemo/TraceR/actions/workflows/pkgdown.yaml/badge.svg)](https://github.com/Pandora-IsoMemo/TraceR/actions/workflows/pkgdown.yaml)
[![docker-publish](https://github.com/Pandora-IsoMemo/TraceR/actions/workflows/docker-publish.yml/badge.svg)](https://github.com/Pandora-IsoMemo/TraceR/actions/workflows/docker-publish.yml)
<!-- badges: end -->

TraceR is a Shiny application and R package for describing a directed network
as editable tables and visualizing them with DiagrammeR. A network can contain
hierarchically nested capsules. One network-wide table is the canonical record:
every node, edge, and capsule has a globally unique absolute ID such as
`Root.N1` or `Root.C1.N1`. The app displays one level at a time as a `Path` and
`Local ID` projection, and derives its graph from that same canonical table.

> **Development status:** TraceR is currently under active development. The internal data structure and import/export formats may change. Networks exported with development versions may not be compatible with later versions.

The R API uses canonical `tracer_network` inputs;
obsolete graph JSON import/export helpers and graph-only module inputs have been
removed. Use `createExampleTracerNetwork()` for the hierarchical example and
`mod_network_server(current_network = ...)` for visualization. Capsule deletion
uses `tracer_network_delete_plan()` and `remove_tracer_element()`.

## Get Started

For installation instructions, see the
[TraceR page in the Pandora applications guide](https://pandora-isomemo.github.io/docs/apps.html#tracer).

From a development checkout, use `devtools::load_all()` followed by
`startApplication(launch.browser = TRUE)`, as in
[inst/main.R](https://github.com/Pandora-IsoMemo/TraceR/blob/main/inst/main.R).

1. Click **Load Example** to load the research workflow.
2. Edit a cell in **Network Table** by double-clicking it and leaving the cell
   to commit the change. Add/delete rows or rename optional columns as needed.
3. Use the **Network Tree** to select a capsule and view its table or graph.
   The sidebar also lets you add, rename, delete, or collapse the selected
   capsule.
4. Open **Network Graph** to inspect the graph derived from the selected table.
   Enable **Show external connections** to show relevant links across the
   selected subnetwork boundary. Use **Graph settings** above the graph to open
   a side panel for labels, font sizes, node and capsule colors, and sizes
   without changing network data.
5. Use **Download Network** to retain the complete hierarchy as a ZIP archive.

Validation feedback preserves incomplete edits. IDs must be unique across the
network without regard to case, Type must be `node`, `edge`, or `capsule`, and
edge endpoints use absolute IDs. An edge belongs to the lowest common ancestor (LCA) of its endpoints' containing levels; links between a capsule and one of its descendants are not allowed. Unresolved references are warnings while editing.
Errors block Save and table JSON exchange; unresolved references prevent graph
rendering. Imports can offer to remove invalid edges for confirmation before
applying the imported data. Capsule collapsing performs additional preflight
checks and reports blocking issues without partially changing the network.

Graph appearance settings are session inputs, separate from the canonical
network. They apply across hierarchy levels and do not affect Save/Reset,
network ZIP, or table JSON data. Session downloads include matching app inputs.
External references retain their canonical node or capsule shapes, use neutral
gray fills and dashed borders, and connect through dashed directed edges.
Internal endpoints below the selected level are projected to their visible
capsules. These are graph-only references: they do not add canonical elements
or edges, and each edge remains stored once at its LCA owner. The graph legend
explains external references and connections; clicking a reference still
reports its canonical ID, but external capsules cannot be opened from the graph.

## Save and Exchange Data

**Save is a session-local checkpoint, not permanent storage or a download.**
**Reset** restores that checkpoint after confirmation. Save and Reset apply to
the complete network.
Loading or importing a replacement network asks before discarding unsaved work.
Closing or restarting the Shiny session loses its checkpoint.

| Option | What it retains |
|--------|-----------------|
| Network ZIP (`network.zip`) | The complete working network, including all capsule tables and hierarchy. |
| Unsigned table download (`data.json`) | The selected level and its descendants, including unsaved edits; included IDs are rebased to `Root`. Edges crossing the export boundary are omitted after confirmation. |
| Signed table download (`data-signed.json`) | The same subnetwork payload plus an experimental RSA-SHA256 signature. |
| Download Session (`.tracer`) | The complete working network, selected capsule path, and application inputs in an unsigned DataTools bundle; it does not include the saved checkpoint. |

The Network ZIP controls are in the sidebar. **Import Network** replaces the
working hierarchy after confirmation when necessary; **Import ZIP as new capsule**
adds an imported hierarchy beneath a new capsule at the selected level.

The table JSON download is labeled **Download** when no private key is loaded, or
**Download JSON** alongside **Download Signed JSON** when a key is available.
Table **Import** and **Import Session** are separate actions. Table JSON imports
insert the rebased subnetwork as a new capsule beneath the selected level;
existing network data is preserved, including unsaved edits. After accepting the
file in the import dialog, a valid subnetwork is inserted without an additional
confirmation. The new capsule ID is supplied in the table import controls.
Optional column names must match the network schema; mismatches
are rejected so the JSON can be corrected before retrying. Invalid imported
edges are listed and removed only after confirmation. Session imports restore
the full working hierarchy and application inputs. The saved checkpoint is
unchanged. Legacy graph JSON and graph-only sessions are unsupported.

Clipboard **Copy** uses canonical absolute IDs and data columns; the editable
`Path` and `Local ID` display columns are not copied as separate ID fields.
CSV export respects the current table filtering and sorting, while preserving
canonical absolute IDs and columns.

### Capsule operations

The tree navigates the network hierarchy. **Add into current**, **Rename
current**, and **Delete current capsule** manage the selected capsule. Deleting
a capsule removes its subtree and any edges affected by that deletion.

**Collapse current capsule** promotes its immediate contents one level, prefixes
promoted IDs with the capsule ID, updates internal edge references and
descendant paths, then removes the capsule. It does not recursively collapse
nested capsules. Every parent-level edge directly connected to the capsule is
removed, regardless of direction or connected element type; no replacement
edges are created. The capsule row and its metadata are removed. A persistent
report summarizes the promotion and lists each removed edge; the report is
capped at 320px and longer reports can be scrolled. Blocked operations leave
the network unchanged. The resulting changes remain unsaved until Save.

### Experimental Signatures

Signed JSON exchange is **for testing only**. Its format and verification behavior
may change; future versions may not verify or import files downloaded today.
Keep an unsigned JSON copy and do not rely on signed files as your only archive.

Signing uses the configured private key. Import requires verification with the
public key from the same key pair. Keys load independently; this does not make
local/server keypairs match. Public keys are not (yet) distributed, and private
keys will never be shared. Signed-download visibility is based on private-key
availability, not user-ID checks. Invalid or unverifiable signatures are rejected.
Signatures do not yet identify authors/downloaders.

## Guides and Reference

- [User guide](https://pandora-isomemo.github.io/TraceR/articles/using-tracer.html): editing, capsule navigation/collapse, validation, Save/Reset, ZIP, JSON, signatures, and session workflows.
- [Developer guide](https://pandora-isomemo.github.io/TraceR/articles/architecture.html): network/state ownership, capsule/ZIP operations, JSON/signature contracts, deployment, tests, and extension boundaries.
- [API reference](https://pandora-isomemo.github.io/TraceR/reference/index.html).
- Guide sources: [vignettes/using-tracer.Rmd](https://github.com/Pandora-IsoMemo/TraceR/blob/main/vignettes/using-tracer.Rmd) and [vignettes/architecture.Rmd](https://github.com/Pandora-IsoMemo/TraceR/blob/main/vignettes/architecture.Rmd).
- [Release notes](https://pandora-isomemo.github.io/TraceR/news/index.html) describe changes over time, not the complete current feature set.

The guides are also standard package vignettes: use `browseVignettes("TraceR")`
when they are included in the installed package. Stable internal IDs
independent of user IDs, permanent storage, templates, revision history, and
authenticated authorship remain future work. Networks are directed but are
not required to be acyclic.

## Development

The application server owns working and saved `tracer_network` values and the
selected absolute path. The Table module edits a selected-level projection of
the canonical table; the Network module derives its graph; and the sidebar
coordinates navigation and capsule actions.
See the developer guide before changing persistence or network state.

From the checkout, run:

```r
devtools::document()
devtools::build()
devtools::test()
devtools::check()
pkgdown::build_site()
```

The documentation site is built and published through the existing GitHub Actions
workflow. Keep examples independent of production keys, running apps, and remote
data. Treat [inst/scripts/tasks.md](https://github.com/Pandora-IsoMemo/TraceR/blob/main/inst/scripts/tasks.md) as a historical roadmap,
not current app documentation.

For local Docker testing, rebuild after source/dependency changes:

```bash
docker build -t tracer:latest .
docker run --rm -p 3838:3838 tracer:latest
```

Open `http://localhost:3838/`. Do not distribute production private keys in local
images or package artifacts.
