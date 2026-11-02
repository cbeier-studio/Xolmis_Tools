# Xolmis Taxonomy Editor

Xolmis Taxonomy Editor is a Windows desktop application for maintaining the bird taxonomy and related reference data used by [Xolmis Desktop](https://github.com/cbeier-studio/Xolmis) and [Xolmis Mobile](https://github.com/cbeier-studio/xolmis_mobile). It is part of the [Xolmis Tools](../README.md) repository.

This guide describes the current application, its architecture, and the conventions to follow when adding or changing functionality.

## What the application does

The editor uses a local SQLite database as the working source for:

- Taxa, ranks, parent/child relationships, scientific names, authorship, accepted status, and taxonomic metadata.
- Synonyms and vernacular names, including preferred names and language translations.
- Country checklists and taxon-to-country associations.
- Languages, taxonomic ranks and their translations, methods and their translations, and release packages / recorded taxon changes.

The desktop interface supports:

- Finding and filtering records, including quick filters and advanced criteria, and sorting records.
- Creating and editing taxa and ranks; splitting, lumping, and moving taxa in the hierarchy.
- Maintaining synonyms, vernacular names, translations, and country associations.
- Importing Clements/eBird checklist data, IOC names, and IUCN conservation categories.
- Batch operations for scientific-name formatting, synonym normalization, sort-number updates, subspecies vernacular names, and hierarchy rewriting.
- Exporting a country species list for Xolmis Mobile and JSON Lines data for the complete taxonomy, countries, languages, ranks, and methods.

Generating taxonomic update packages for Xolmis Desktop is not currently implemented.

## Technology and prerequisites

- Lazarus 4.0 or later and Free Pascal 3.2 or later.
- Win64 is the configured target platform.
- Lazarus component packages required by the project include LCL, SQLDB, SDFLaz, SynEdit, BGRABitmap controls, and the project-specific packages listed in [`taxaeditor.lpi`](taxaeditor.lpi).
- SQLite is accessed through SQLDB and the SQLite client library (`sqlite3.dll`).

## Build and run

1. Install Lazarus/FPC and the component packages listed in the project file.
2. Open [`taxaeditor.lpi`](taxaeditor.lpi) in Lazarus and build/run the project, or build from this directory with:

   ```text
   lazbuild taxaeditor.lpi
   ```

3. At startup the application loads its database settings from the application data directory. If no database is configured, it prompts for a database file or database creation. Keep a backup before importing data or applying batch operations.

The project contains a `tests` subproject. Build it with `lazbuild tests\taxaeditor_test.lpi` and run `tests\taxaeditor_test.exe` to open its FPCUnit GUI runner. Existing tests cover bird-name formatting helpers in `utils_taxonomy`.

## How the code is organized

The application is a Lazarus LCL program. [`taxaeditor.lpr`](taxaeditor.lpr) initializes the GUI and creates the shared taxonomy data module and main editor form.

| Area | Main units | Responsibility |
| --- | --- | --- |
| Application and UI | `taxaeditor.lpr`, `ufrm_taxaeditor.pp`, `udlg_*.pp`, `uedt_*.pp` | Startup, main editor actions, dialogs, and focused editors. Forms and their visual resources are stored as matching `.lfm` files. |
| Database and datasets | `udm_taxa.pp`, `data_core.pp`, `data_crud.pp`, `data_select.pp`, `data_getvalue.pp`, `data_setparam.pp`, `data_validations.pp` | Shared SQLDB connection, transactions, datasets and data sources; schema creation/upgrades; database operations, lookups, parameter mapping, and validation. |
| Domain models | `models_base.pp`, `models_taxon.pp`, `models_rank.pp`, `models_method.pp` | Records and repositories for taxa, synonyms, vernacular names, ranks, methods, and related translations. |
| Imports and exports | `io_clements.pp`, `io_ioc.pp`, `io_iucn.pp`, `io_json.pp` | Reading source checklists and conservation data, and writing JSON Lines output consumed by Xolmis applications. |
| Shared behavior | `data_types.pp`, `utils_global.pp`, `utils_conversions.pp`, `utils_dialogs.pp`, `utils_taxonomy.pp` | Search/filter definitions, database settings, shared conversions and dialogs, and taxonomy/name rules. |
| Tests | `tests/` | FPCUnit test project and focused unit tests. |

### Data flow

The main form (`TfrmTaxaEditor`) presents the workflows and invokes domain or I/O operations. The shared data module (`TdmTaxa`) owns the SQLDB connection, transaction, queries, and datasets used by data-aware controls. Database settings are loaded by `TDBParams`; schema creation and upgrades are centralized in `data_core.pp`.

For domain operations that need to be reused independently of a particular form, use the model/repository layer. `TXolmisRecord` provides common record behavior and `TXolmisRepository` defines the repository contract; concrete models and repositories implement table-specific mapping and persistence. `TCustomSearch` in `data_types.pp` represents reusable search, filter, and sort criteria.

## Adding or changing functionality

Use the following path as a starting point, and follow the nearest existing implementation:

1. **Define the data contract.** Identify affected tables, relationships, and downstream JSON fields. Keep database schema creation and upgrades in `data_core.pp`; do not rely on modifying only the checked-in database file.
2. **Implement domain behavior.** Put reusable record and persistence logic in the relevant `models_*.pp` unit and/or data-access unit. Keep UI event handlers focused on coordinating the user interaction.
3. **Wire the UI.** Add or update an action in `ufrm_taxaeditor.pp` and its form resource, or use a focused `udlg_*.pp` / `uedt_*.pp` editor when the workflow needs a dialog. Refresh or reposition affected datasets consistently with adjacent handlers.
4. **Handle external formats at the boundary.** Add import or export behavior to the relevant `io_*.pp` unit instead of embedding file parsing/serialization in a form. Check existing column names, encodings, delimiters, and output shape before changing a format; these are integration contracts.
5. **Test the behavior.** Add FPCUnit coverage for domain rules, parsing, or serialization where practical. Keep tests deterministic and avoid depending on a developer's active taxonomy database.
6. **Build and review.** Build the application (and the test project for test changes) with Lazarus/FPC. When editing Pascal source, follow [the repository's Pascal conventions](../.github/instructions/pascal-xolmis.instructions.md).

### Database and SQL conventions

- Use the shared SQLDB connection and transaction from `dmTaxa` for application database work.
- Use the existing model/repository and query helpers where applicable; do not duplicate persistence or search logic in form events.
- Bind SQL values through query parameters rather than concatenating user-provided values into SQL.
- Preserve the transaction behavior of surrounding code. Multi-record imports or hierarchy changes should be treated as one coherent operation and should report failures rather than leave the UI in a success state.
- Treat schema changes as compatibility changes: update schema creation and the upgrade path, consider existing databases, and verify the data module's datasets still match the new schema.

### Import and export formats

The current importers expect specific source formats: Clements/eBird and IOC data are semicolon-delimited files with a header row; the IUCN importer reads a comma-delimited file with a header row. Their field names and encoding handling are defined in their respective `io_*.pp` units. Check those implementations before preparing or modifying source files.

JSON exports are JSON Lines: each output line is one JSON object. Keep field names, null handling, ordering, and language-specific filenames compatible with the consuming Xolmis application.

## Useful starting points

- Main window and action wiring: [`ufrm_taxaeditor.pp`](ufrm_taxaeditor.pp)
- Shared database connection and datasets: [`udm_taxa.pp`](udm_taxa.pp)
- Schema creation and upgrades: [`data_core.pp`](data_core.pp)
- Taxon, synonym, and vernacular repositories: [`models_taxon.pp`](models_taxon.pp)
- Taxonomy formatting and hierarchy helpers: [`utils_taxonomy.pp`](utils_taxonomy.pp)
- JSON Lines exporters: [`io_json.pp`](io_json.pp)
- Existing unit-test examples: [`tests/test_birdnames.pp`](tests/test_birdnames.pp)
