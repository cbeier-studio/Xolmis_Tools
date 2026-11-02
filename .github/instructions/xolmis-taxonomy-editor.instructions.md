---
description: "Use when changing Xolmis Taxonomy Editor in taxonomy_editor, including taxonomy workflows, SQLite persistence, imports, exports, and tests."
name: "Xolmis Taxonomy Editor"
applyTo: "taxonomy_editor/**"
---
# Xolmis Taxonomy Editor

- Start with [`taxonomy_editor/README.md`](../../taxonomy_editor/README.md) for the application's domain, architecture, supported workflows, formats, and build/test commands. Use it as the detailed reference and keep it current when behavior changes.
- This is a Windows Lazarus LCL application using Free Pascal and SQLite through SQLDB. Follow the repository's [Pascal conventions](pascal-xolmis.instructions.md) and existing patterns in the nearest unit.
- Keep reusable domain and persistence behavior in the relevant `models_*.pp` and data-access units. Keep form event handlers focused on user interaction and delegate import/export work to the relevant `io_*.pp` unit.
- Use the shared connection, transaction, datasets, and query helpers from `dmTaxa` where applicable. Bind values as SQL parameters; do not concatenate user input into SQL.
- Treat taxonomy edits, hierarchy changes, imports, and schema upgrades as data-integrity-sensitive operations. Preserve surrounding transaction behavior, report failures explicitly, and avoid leaving partial or success-shaped results.
- For database schema changes, update both schema creation and the upgrade path in `data_core.pp`. Consider existing user databases; do not rely on changing only a checked-in database file.
- Treat imported source columns, delimiters, encodings, JSONL field names, null handling, ordering, and localized filenames as integration contracts. Inspect the relevant importer/exporter and its consumers before changing them.
- Keep generated JSON exports as JSON Lines (one JSON object per line), compatible with Xolmis Desktop and Xolmis Mobile.
- Do not describe taxonomy update-package generation as available: the README notes that it is not implemented.
- Add deterministic FPCUnit coverage for domain rules, parsing, or serialization when practical; tests must not depend on a developer's active taxonomy database.
- Build with `lazbuild taxaeditor.lpi`; for test changes, also build with `lazbuild tests\taxaeditor_test.lpi` and run the FPCUnit test executable when available.
