# Retrieve UniProt Variants data for a specified variant.

This function queries the Open Targets GraphQL API to retrieve UniProt
variants data for a specified variant.

## Usage

``` r
uniProtVariantsQuery(variantId, size = 100, index = 0)
```

## Arguments

- variantId:

  Character: ID of the target variant (e.g., "4_1804392_G_A").

- size:

  Integer: Number of records to retrieve (default: 100).

- index:

  Integer: Zero-based page index (default: 0).

## Value

Returns a tibble containing UniProt variants data for the specified
variant.

## Examples

``` r
if (FALSE) { # \dontrun{
result <- uniProtVariantsQuery(variantId = "4_1804392_G_A")
} # }
```
