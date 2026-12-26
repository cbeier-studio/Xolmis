# Release notes

This section documents the changes, new features, and improvements introduced in each version of **Xolmis**. Release notes help users understand what has been added, modified, or planned for future updates.

## [Unreleased]

### New features

- Profile photos can be added, changed, and removed in the researcher editor.
- Scientific-name abbreviation searches using the first two or three letters of the genus and specific epithet.
- New fields added to Methods: allows species repetition, has time limit, has species limit, requires spatial data, and allows transport mode.
- New fields added to Surveys: transport mode, total paused time, total intervals, species limit, and discarded.
- New fields added to Sightings: detection modes, evidences, habitats, activities, and doubtful record.
- Added report profiles (column subsets) to the simple list report, selectable in the report settings dialog. Captures have Summary, Morphometry, Molt and breeding condition, and Samples and photos profiles.
- Added Summary, Detection and ecology, and Location and status report profiles to Sightings.
- Added report profiles to Surveys, Nests, and Researchers.
- Report settings dialog (page size, orientation and color theme) shown before generating XRS reports.

### Enhancements

- Maintenance tools moved to the Settings dialog.
- Open windows now immediately update when the application theme is changed, including restoring their colors and image lists in the light theme.
- Visual interface improved.
- Modules open faster.
- Database statistics are now updated after data import, avoiding very slow queries (e.g., Sightings) with outdated query planner statistics.
- The multi-selection dialog now uses "chips".
- Pre-loaded Methods revised to reduce ambiguity and confusion.
- Links to the Xolmis website updated.
- Taxon module interface redesigned.

### Removed

- Ambiguous fields removed from Sightings.

### Fixed

- Conversion of UTM coordinates now respects the selected northern or southern hemisphere in the coordinate converter.
- Date and time values no longer break in the middle of the value in simple list reports.
- Fixed issue with document grid and toolbar being disabled by the child dataset state.
- Document type icons centered in their grid cells.
- Illegible selected options in report settings combo boxes in dark mode fixed.
- Field not found error in the login dialog.
- Fixed range check error when clicking on child tabs in grid modules.

### Technical updates

- Updated **SQLite** to v3.55.0 (database engine).

## v0.1.0 (2026-09-19)

Initial release of Xolmis.

### New features

- **Database management**
    - Creation and management of database files.
    - User management per database, allowing multi-user environments.

- **Implemented modules**
    - **[Gazetteer](gazetteer.md)** – hierarchical catalog of toponyms.
    - **[Sampling plots](sampling-plots.md)** – definition of sampling areas.
    - **[Institutions](institutions.md)** – management of affiliated organizations.
    - **[Researchers](researchers.md)** – registry of people involved in projects and observations.
    - **[Projects](projects.md)** – with chronogram and budget control.
    - **[Permits](permits.md)** – management of research authorizations.
    - **[Botanical taxa](botanical-taxa.md)** – registry of plant taxa.
    - **[Taxa](taxa.md)** – registry of bird taxa.
    - **[Methods](methods.md)** – sampling methods and protocols.
    - **[Expeditions](expeditions.md)** – organization of field trips.
    - **[Surveys](surveys.md)** – with mist net effort, weather log, and vegetation samples.
    - **[Sightings](sightings.md)** – bird observations.
    - **[Specimens](specimens.md)** – with sample preparations.
    - **[Bands](bands.md)** – management of bird bands/rings.
    - **[Individuals](individuals.md)** – registry of birds with identifiers.
    - **[Captures](captures.md)** – detailed capture records.
    - **[Feathers](feathers.md)** – feather sampling records.
    - **[Nests](nests.md) and [eggs](eggs.md)** – breeding data.

- **Data entry tools**
    - [Quick Entry](adding-and-editing-data.md#quick-entry) tool for batch insertion in a spreadsheet-like interface.
    - Batch insert dialogs for [bands](bands.md#adding-a-new-batch), [feathers](feathers.md#adding-a-new-batch), and [mist net effort](adding-and-editing-data.md#adding-a-new-record).

- **Data management**
    - Quick and simple filters for records.
    - Column summaries with counts and averages.
    - [Record verification](record-verifications.md) system to track corrections or required actions.
    - [Record history](record-history.md) to monitor changes over time.
    - Deleted records stored in a "recycle bin", emptied manually or periodically.

- **Import and export**
    - [Export](exporting-data.md) to common formats: CSV, JSON, MS Excel (XLSX), Open Document (ODS), and XML.
    - [Import](importing-data.md#import-wizard) files with custom schemas.
    - [Import](importing-data.md#geographical-coordinates) and [export](map.md#exporting-coordinates) geographical coordinates in KML/KMZ, GPX, GeoJSON, and CSV.
    - [Import](importing-data.md#xolmis-mobile) JSON files generated by **Xolmis Mobile**.
    - [Import](importing-data.md#ebird-records) eBird Record Format CSV files.
    - Generate [reports](print-data.md) for printing and export to PDF.
    - [Print](print-data.md#print-grid) data grids.

- **Media support**
    - Attach [images](images.md), [audio recordings](audio-recordings.md), [videos](videos.md), [documents and links](documents.md) to records in selected modules.
    - Internal [image viewer](images.md#image-viewer).

- **Geographical tools**
    - Geographical [coordinates converter](coordinates-converter.md) in three WGS84 formats: decimal degrees, DMS, and UTM.
    - **[GeoAssist](adding-and-editing-data.md#geoassist)** tool to help fill geographical coordinates.
    - Simple [map](map.md) to view coordinates within selected modules.

- **Band management**
    - Semi-automated band stock control with transfer, balance of available bands, and transaction history.

- **Customization and maintenance**
    - [Settings](settings.md) dialog to customize appearance and behavior.
    - [Maintenance](maintenance.md) tools to keep databases and the application running smoothly.
    - Added support for **dark mode** (experimental).

### Enhancements

- Updated **[Clements taxonomy](https://www.birds.cornell.edu/clementschecklist/)** to v2025, ensuring alignment with the latest ornithological classification.

### Technical updates

- Updated **Lazarus** to v4.8 (development environment).  
- Updated **SQLite** to v3.53.4 (database engine).

*[CSV]: Comma Separated Values
*[JSON]: JavaScript Object Notation
*[XML]: Extensible Markup Language
*[GPX]: GPS Exchange Format
*[KML]: Keyhole Markeup Language
*[KMZ]: Compressed (Zip) Keyhole Markeup Language
*[ODS]: Open Document Spreadsheet
*[PDF]: Portable Document Format
*[DMS]: Degrees, Minutes and Seconds
*[UTM]: Universal Transverse Mercator
