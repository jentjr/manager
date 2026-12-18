# Generate fraction-specific analyte aliases

Creates common environmental laboratory reporting variants for analyte
names by appending fraction descriptors.

## Usage

``` r
.add_fraction_aliases(alias)
```

## Arguments

- alias:

  Character vector of analyte names or abbreviations.

## Details

The following suffixes are generated:

\- \`"dissolved"\` - \`"diss"\` - \`"dis"\` - \`"total"\` - \`"tot"\` -
\`"filtered"\` - \`"filt"\` - \`"unfiltered"\` - \`"unfilt"\`

This helper is primarily used when constructing \[analyte_tbl\] and
\[analyte_alias_lookup\].
