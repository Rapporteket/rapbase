# Format public keys for a Shiny select input

Converts public keys to an abbreviated named list suitable for use as
choices in a Shiny select input.

## Usage

``` r
selectListPubkey(pubkey)
```

## Arguments

- pubkey:

  Character vector containing public keys.

## Value

A named list of public keys. Returns an empty list if \`pubkey\` is not
a character vector.
