---
description: "Use when changing Xolmis Developer Tools in dev_tools, including its Lazarus forms, mock-data generator, configuration, or documentation."
name: "Xolmis Developer Tools"
applyTo: "dev_tools/**"
---
# Xolmis Developer Tools

- Treat [`dev_tools/README.md`](../../dev_tools/README.md) as the overview of the tools and their current availability. Keep it aligned with implemented behavior; the Installer Generator is planned, not implemented.
- This is a Free Pascal/Lazarus application. Follow the repository's [Pascal conventions](pascal-xolmis.instructions.md) and the nearest existing form or unit pattern.
- Keep UI event handlers focused on coordinating the workflow. Put reusable mock-data generation behavior in `dev_mock_generator.pp` and `dev_mock_functions.pp`, and keep generator types in `dev_mock_types.pp`.
- The mock-data generator is configuration-driven. Preserve the contracts in [`resources/generator-config-schema-readme.md`](../../dev_tools/resources/generator-config-schema-readme.md) and [`resources/generator-table-schema-readme.md`](../../dev_tools/resources/generator-table-schema-readme.md) when changing configuration loading, table schemas, relationships, generation rules, or exporters.
- Resolve configuration references relative to the configuration file as currently documented and implemented. Do not silently change output paths, table ordering, dependencies, or supported export formats.
- Keep generated mock data in the configured output directory. Treat files in `output/` as generated examples/artifacts; change their schemas or generator behavior rather than hand-editing outputs to implement a feature.
- Preserve the established behavior of each utility: code generation produces Pascal model and repository source; the log viewer filters entries by level and text; the settings editor works with Xolmis settings; and the docs tool invokes MkDocs to build or serve documentation. Check the relevant form and implementation before changing details.
- Do not claim a utility or workflow is implemented based only on a form or placeholder; verify its event wiring and implementation, then update the README if availability or behavior changes.
- When practical, validate generator changes with a representative configuration and inspect the generated files. Build the Lazarus project with `lazbuild XolmisDevTools.lpi` when the environment has the required compiler and packages.
