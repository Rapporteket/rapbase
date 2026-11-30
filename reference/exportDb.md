# Export a registry database

Creates a SQL dump of a registry database with optional exclusion of
tables and optional gzip compression.

## Usage

``` r
exportDb(dbName, dropTabs = NULL, tableNames = "", compress = FALSE, session)
```

## Arguments

- dbName:

  Character string or registry name key identifying the database.

- dropTabs:

  Character vector containing table names to exclude from the dump.
  Defaults to \`NULL\`.

- tableNames:

  Character vector containing table names included in the export. Used
  for logging. Defaults to \`""\`.

- compress:

  Logical indicating whether the SQL dump should be compressed with
  gzip. Defaults to \`FALSE\`.

- session:

  Shiny session object used for export logging.

## Value

Invisibly, the character path to the SQL or gzip-compressed SQL file.
