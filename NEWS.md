# TraceR (development version)

# TraceR 26.12.5

# Updates
- Network graph external connections (#43):
  - **Show external connections** optionally displays relevant boundary edges and references to their canonical external nodes or capsules.
  - External references retain node/capsule shapes, use neutral gray fills and dashed borders, and external directed edges are dashed.
  - Locally owned edges stay black whether external connections are shown or hidden.
  - Canonical edge ownership and network data are unchanged; external edges retain their canonical IDs and aggregate by displayed endpoints.
  - Visualization preferences persist with session inputs; invalid relevant external edges are omitted with explicit feedback.

# TraceR 26.12.4

## Updates
- Graph-based capsule navigation (#43):
  - Double-click a capsule in the **Network Graph** to open it, or single-click it and use the inline **Open <ID>** button.
  - Navigation uses the same flow as the **Network Tree**, including the unsaved-changes dialog, and keeps the tree, table, graph, and capsule controls in sync.
  - Events from outdated graph renders are ignored; dragging the graph does not trigger clicks.
  - Graph click messages now report canonical TraceR IDs for nodes and capsules.

# TraceR 26.12.3

## Updates
- Network graph appearance (#43):
  - Node, capsule, and edge labels and aggregated edge counts can be shown or hidden independently.
  - Configure font sizes, node/capsule fill and border colors, and element sizes.
  - Settings open in a side panel from the **Graph settings** button next to the label-format selector; colors use color pickers.
  - Reset appearance independently of network data.
  - Visualization settings persist with session inputs but are not included in network ZIP or table JSON exports.

# TraceR 26.12.2

## Updates
- Network edges (#42):
  - Cross-level edges are stored at the lowest common ancestor (LCA) of their endpoint levels; capsule-to-descendant edges are rejected.
  - Graphs project descendants onto their containing capsules and combine parallel projected edges with counts and underlying edge IDs.
- Import and export:
  - Table JSON exports the selected hierarchy as a self-contained, Root-rebased subnetwork and reports edges crossing its boundary.
  - JSON and ZIP imports preview recoverable invalid edges and require confirmation before removing them.
  - Valid table JSON imports insert a new capsule after acceptance in the import dialog, without an additional confirmation; existing unsaved edits are preserved.
  - CSV export follows the current table filtering and sorting; clipboard exports retain canonical absolute IDs.
- Maintenance:
  - Removed unused internal network replacement and issue-conversion helpers.
  - Removed an obsolete commented download example.

## Breaking changes
- Removed obsolete graph JSON import/export modules, graph-list conversion, graph signature verification, and the random graph example.
- Removed `mod_network_sidebar_ui()`; use `mod_sidebar_ui()`.
- `mod_network_server()` now requires `current_network`; removed `current_table`, `private_key`, and `public_key`.
- Removed `remove_tracer_capsule()`; use the shared deletion planner and `remove_tracer_element()`.
- Removed the unused `lifecycle` dependency and obsolete graph-operation example script.

# TraceR 26.12.1

## Updates
- Network model:
  - One canonical network table with absolute IDs (`Root.…`) replaces path-keyed child tables (#42); `Root` is reserved and IDs are compared case- and Unicode-insensitively.
  - Added `replace_tracer_network_level()`, `rename_tracer_element()`, `remove_tracer_element()` and `tracer_network_delete_plan()`.
- Capsules and navigation:
  - Sidebar capsule management (add, rename, collapse, delete) with confirmation dialogs; collapse and delete validate content and references first.
  - Selected-level table projections with network-wide Save/Reset.
- Import and sessions:
  - JSON import rebases imported and unresolved same-level IDs; ZIP capsule import rejects newly introduced errors; incompatible schemas are rejected.
  - Sessions with errors load for repair; "Navigate, keep edits" allows switching levels without Save or Reset.
- Editing:
  - Node renames update edge endpoints, edge renames change only the edge ID, and pre-existing duplicate IDs can be repaired row by row.
  - Cell edits keep filters, ordering and selection; Add row clears filters and scrolls to the new row; optional columns named `Local ID` or `Path` stay editable.
- Export:
  - Clipboard output uses canonical IDs.
  - CSV prefixes formula-like cells and headers with an apostrophe; JSON and the network keep original values.
  - Graph labels can show local IDs, absolute IDs, labels, or combinations.

## Breaking changes
- Records now need absolute IDs starting with `Root.`. JSON, ZIP and session files from earlier versions that store local IDs are not converted automatically. Edit the IDs in the file to the absolute form (for example `N1` becomes `Root.N1`, and `C1.N1` becomes `Root.C1.N1`) before importing; invalid files are rejected with the offending IDs listed.
- Imports whose optional column names differ from the network's are rejected instead of being renamed. Make the names consistent in the JSON first.
- The path-keyed network API and per-level table state were removed. Code using `tracer_network_path_map()`, `tracer_network_register_paths()`, `tracer_network_save_table()` or `tracer_network_reset_table()` must use the canonical network with `get_tracer_table()` and `set_tracer_table()`.
- Sessions saved with per-level tables are not restored; only sessions holding a single table or the canonical network are supported.

# TraceR 26.12.0

## Updates
- Simplified atomic capsule collapsing: promote contents and preserve internal edges, remove all edges connected to the collapsed capsule without generating replacements, and report removed edges (#42).

# TraceR 26.11.2

## Updates
- Added hierarchical capsule navigation, structural checkpoints, and whole-network ZIP import/export (#42).
- Added atomic capsule collapsing with ID/reference/path updates, boundary-edge handling, and a persistent scrollable operation report (#42).
- Added a three-step analysis workflow inside the example's Analyze data capsule.
- Moved network-table JSON download (signed and unsigned) and import from the sidebar to below the table in the Network Table tab.
- Added user and developer vignettes covering table editing, checkpoints, JSON/session exchange, and experimental signing.
- Updated README onboarding, organized the pkgdown guides/reference

## Bug Fixes
- Allow case-only capsule renames while still rejecting ID collisions with other parent-table rows.
- Rename node IDs and their matching edge endpoints atomically in the table editor; edge ID renames preserve endpoints, with explicit feedback for invalid renames and ambiguous node-ID repairs.

# TraceR 26.11.1

## New Features
- Added versioned network-table JSON import/export with RSA-SHA256 signatures and session-local Save/Reset (#41).
- Legacy graph JSON download controls are removed from the app; exported graph helpers remain for compatibility.
- Added lifecycle deprecation warnings for legacy graph JSON import/export, graph-list conversion, and random graph example APIs.

# TraceR 26.11.0

## New Features
- Added an editable Table tab backed by one `tracer_table` state (#40).
- Network graphs are now derived from the shared table, with validation feedback for invalid intermediate edits.
- Added a deterministic research workflow example and table-based session persistence.
- Added an Empty Network action.
- Graph JSON downloads remain available below the Network visualization; legacy graph JSON import is temporarily unavailable in the app.

# TraceR 26.10.2

## New Features
- Added conversion from TraceR tables to DiagrammeR-compatible node and edge tables for graph visualization. (#38)

# TraceR 26.10.1

## New Features
- Added a list-based `tracer_table` model and constructor for single-level networks, with five renameable optional columns and structured validation that supports incomplete editing states. (#39)

# TraceR 26.10.0

## Updates
- Extracted Network UI and server logic into a Shiny module to make future extensions easier (#37)
- Updated packaging, Git, and Docker exclusions.

# TraceR 26.08.0

## Updates
- Updated to most recent DataTools version

# TraceR 24.11.0

## Bug Fixes

- fix issue with zoom (#17)

# TraceR 24.09.0

## New Features

- check enviroment for download/import enviroment

# TraceR 24.09.0

## New Features

- option to sign the graph json file with a key pair
- option to download & import signed json
- deployment adjustments for shinyproxy

# TraceR 24.09.0

## Bug Fixes

- fix issue with zoom (#17)
- add logo as icon for the browser tab

# TraceR 24.07.0

## New Features

- option to import a graph from a json file from url, Pandora or file (#16)
- option to download all user inputs together with the graph as zip file (`.tracer`) (#16)
- option to import user inputs together with the graph from a zip file (`.tracer`) (#16)

# TraceR 24.06.1

## New Features

- adds possibility to download and upload graphs as json

# TraceR 24.04.1

## New Features

- add NEWS file
- add Pkgdown documentation workflow
- add R-cmd check workflow


# TraceR 23.11.1

## New Features

- first draft of TraceR

