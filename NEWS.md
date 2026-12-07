# TraceR (development version)

# TraceR 26.12.1

## Updates
- Replaced path-keyed child tables with one network-wide canonical table using absolute hierarchical IDs.
- Added selected-level table projections, network-wide Save/Reset, and capsule-aware JSON/ZIP import behavior.
- Clipboard output now uses canonical IDs, and imports reject incompatible table schemas.
- Graph labels can display local IDs, absolute IDs, labels, or combinations thereof.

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

