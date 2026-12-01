# Strategus public analysis specification

Unchanged upstream test fixture from OHDSI/Strategus 1.6.0. The full commit,
source URL and SHA-256 are in `manifest.json`. Copyright 2026 Observational
Health Data Sciences and Informatics; licensed Apache-2.0 (included).

The fixture is declaration data only. Tests never execute its SQL, load module
packages, deserialize R functions, or connect to its execution environment.
The smaller executable specification in the micro-test is authored locally
using the same shared-resource and module-settings JSON shapes.
