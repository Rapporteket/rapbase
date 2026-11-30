# Export query results to a file

Executes a SQL query against a registry database and writes the
resulting data frame to a temporary RDS or CSV file.

## Usage

``` r
queryToFile(
  dbName,
  tableName = "",
  query,
  format = "RDS",
  compress = FALSE,
  session
)
```

## Arguments

- dbName:

  Character string or registry name key identifying the database. If set
  to \`"data"\`, the database name is obtained from the
  \`MYSQL_DB_DATA\` environment variable.

- tableName:

  Character string with the name of the source table. Used for export
  logging. Defaults to \`""\`.

- query:

  Character string containing the SQL query used to retrieve the data to
  export.

- format:

  Character string specifying the export format. One of \`"RDS"\` or
  \`"CSV"\`. Defaults to \`"RDS"\`.

- compress:

  Logical indicating whether the export file should be gzip-compressed.
  Defaults to \`FALSE\`.

- session:

  Shiny session object used for export logging.

## Value

Character string containing the path to the temporary RDS or CSV file.
The file has a \`.gz\` extension when compression is enabled.
