# Run staging jobs registered in cronjob-db

Runs the staging jobs registered in the staging table and saves the
resulting data to the staging database. Staging jobs do not send emails.
Staged data is read by registry applications via
[`loadStagingData()`](stagingData.md). Staging is intended to be run
daily.

## Usage

``` r
runStaging(group = NULL)
```

## Arguments

- group:

  Character string defining the registry, normally corresponding to the
  R package name. Staging jobs are only run when group is provided. If
  NULL (default) no staging jobs are run
