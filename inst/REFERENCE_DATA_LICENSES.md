# Installed resource licences

`REFERENCE_DATA_LICENSES.csv` lists every file installed from `inst/`, its
licence, provenance key and SHA-256. The inventory itself is MIT and omits its
own checksum. The licence micro-test checks source completeness and installed
bytes; additions and changes require an explicit inventory review.

- `project`: project-authored role/column classifications, wire schemas,
  synthetic examples and documentation, covered by the package's MIT licence.
- `recipe-library`: all 98 files in `recipe-library/` are project-authored MIT
  definitions, metadata, documentation, index and synthetic output schemas for
  24 templates. Clinical-score templates call server APIs and include no
  third-party mapping data.
- `project-logo`: the package logo in `www/logo.png` is an existing project
  asset covered by the package's MIT licence, not a reference dataset.
- `cdm-apache`: `ohdsi/cdm_columns.csv` is the reduced union of column identities
  from CommonDataModel v5.3.2/v5.4.2. The pinned upstream R packages explicitly
  declare Apache-2.0 in [v5.3.2 DESCRIPTION](https://github.com/OHDSI/CommonDataModel/blob/dd85c0d30bb3dd4bd16c5dbef7dbf9dd93075fa2/DESCRIPTION)
  and [v5.4.2 DESCRIPTION](https://github.com/OHDSI/CommonDataModel/blob/aa047a3c620b5c842b4370a0c965e2aa72203b1d/DESCRIPTION).
  This resource retains Apache-2.0; see `NOTICE` and `APACHE-2.0.txt`.

Growth reference data stay in WHO's separately installed server dependencies,
`anthro` and `anthroplus`. The client contains only declarations of those
calculations. The independently transcribed Elixhauser mapping and the
Apache-2.0 HIP resources live in the server package, whose inventory records
their provenance. The package's original work remains MIT.

The expanded OHDSI/QueryLibrary dictionaries and SQL ports are installed by
the server package and recorded in its inventory, with their Apache-2.0
notices. The client catalogue views and study tools add no installed resources;
the recipe-library files retain the MIT provenance recorded above.
