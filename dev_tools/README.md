# Xolmis Developer Tools

Xolmis Developer Tools is a collection of utilities for developing, configuring, and maintaining [Xolmis Desktop](https://github.com/cbeier-studio/Xolmis).

## Tools

- [x] **Code Generator**: Generates Pascal data-model classes and related methods, along with repository code for a specified table. Map the table fields and types, then review or copy the generated source from the code preview.
- [x] **Log Viewer**: Opens Xolmis log files and presents entries in a browsable list. Filter by severity (error, warning, info, or debug), search messages and details, and inspect an entry's full details.
- [x] **Settings Editor**: Opens Xolmis settings files and displays their sections and values in an editable grid, making it easier to review and update configuration.
- [x] **Data Generator**: Creates mock data for testing Xolmis database tables. It uses a JSON configuration to define table schemas, generation order, dependencies, repositories, and output files; see the [configuration specification](resources/generator-config-schema-readme.md) for details.
- [x] **Docs Generator**: Builds the user manual and technical documentation with MkDocs, or starts a local preview server to review documentation changes. Select the documentation directory and monitor the MkDocs output in the tool.
- [ ] **Installer Generator**: Planned tool for creating Xolmis distribution and installer packages.
