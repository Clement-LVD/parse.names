
<!-- README.md is generated from README.Rmd. Please edit that file -->

# parse.names

<!-- badges: start -->

<!-- badges: end -->

The goal of parse.names is to …

## Installation

You can install the development version of parse.names from
[GitHub](https://github.com/) with:

``` r
# install.packages("pak")
pak::pak("Clement-LVD/parse.names")
```

## Example

This is a basic example which shows you how to solve a common problem:

``` r
library(parse.names)
## basic example code
```

## Parsing bibliographic author names

`parse_names()` parses bibliographic author names into structured
components. It handles different name orders, compound given names,
surname particles, apostrophe prefixes, initials and suffixes.

``` r
authors <- c(
  "Smith, John A.",
  "O'Connor, Patrick",
  "de la Fontaine, Jean-Pierre",
  "WANG Y",
  "Martin, J. F."
)

parsed <- parse_names(authors)

parsed
#>                      original       first     last particle suffix   type
#> 1              Smith, John A.      John A    Smith     <NA>   <NA> person
#> 2           O'Connor, Patrick     Patrick   Connor       O'   <NA> person
#> 3 de la Fontaine, Jean-Pierre Jean-Pierre Fontaine    de la   <NA> person
#> 4                      WANG Y           Y     WANG     <NA>   <NA> person
#> 5               Martin, J. F.         J F   Martin     <NA>   <NA> person
#>    first_name first_initials first_initials_explicit first_initials_derived
#> 1        John            J A                       A                      J
#> 2     Patrick              P                    <NA>                      P
#> 3 Jean-Pierre            J P                    <NA>                    J P
#> 4        <NA>              Y                       Y                   <NA>
#> 5        <NA>            J F                     J F                   <NA>
#>   first_initials_explicit_norm first_initials_derived_norm particle_initials
#> 1                            a                           j              <NA>
#> 2                         <NA>                           p                 O
#> 3                         <NA>                         j p               d l
#> 4                            y                        <NA>              <NA>
#> 5                          j f                        <NA>              <NA>
#>    first_norm initials_norm particle_initials_norm      last_norm
#> 1      john a           j a                   <NA>          smith
#> 2     patrick             p                      o       o connor
#> 3 jean pierre           j p                    d l de la fontaine
#> 4           y             y                   <NA>           wang
#> 5         j f           j f                   <NA>         martin
#>   last_core_norm particle_norm
#> 1          smith          <NA>
#> 2         connor             o
#> 3       fontaine         de la
#> 4           wang          <NA>
#> 5         martin          <NA>
```

### Name order

Names containing commas are interpreted as surname-first:

``` r
parse_names("Smith, John") 
#>      original first  last particle suffix   type first_name first_initials
#> 1 Smith, John  John Smith     <NA>   <NA> person       John              J
#>   first_initials_explicit first_initials_derived first_initials_explicit_norm
#> 1                    <NA>                      J                         <NA>
#>   first_initials_derived_norm particle_initials first_norm initials_norm
#> 1                           j              <NA>       john             j
#>   particle_initials_norm last_norm last_core_norm particle_norm
#> 1                   <NA>     smith          smith          <NA>
```

For names without commas, the `surname_first` argument controls how the
components are interpreted:

- `"auto"` (default): detects surname-first forms when the final token
  consists of initials.
- `"yes"`: interprets names as surname-first.
- `"no"`: interprets names as given-name-first.

``` r
parse_names(
  c("WANG Y", "John Smith"),
  surname_first = "auto"
)
#>     original first  last particle suffix   type first_name first_initials
#> 1     WANG Y     Y  WANG     <NA>   <NA> person       <NA>              Y
#> 2 John Smith  John Smith     <NA>   <NA> person       John              J
#>   first_initials_explicit first_initials_derived first_initials_explicit_norm
#> 1                       Y                   <NA>                            y
#> 2                    <NA>                      J                         <NA>
#>   first_initials_derived_norm particle_initials first_norm initials_norm
#> 1                        <NA>              <NA>          y             y
#> 2                           j              <NA>       john             j
#>   particle_initials_norm last_norm last_core_norm particle_norm
#> 1                   <NA>      wang           wang          <NA>
#> 2                   <NA>     smith          smith          <NA>
```

### Parsed and normalized fields

The returned data frame keeps the original name and separates the parsed
components from their normalized representations.

| Columns | Description |
|----|----|
| `first`, `last`, `particle`, `suffix` | Parsed name components |
| `first_name` | First complete given name |
| `first_initials` | Combined explicit and derived initials |
| `first_initials_explicit` | Initials present in the source |
| `first_initials_derived` | Initials derived from complete given names |
| `particle_initials` | Initials derived from surname particles |
| `first_norm`, `initials_norm` | Normalized given-name fields |
| `last_norm` | Normalized complete surname, including its particle |
| `last_core_norm` | Normalized surname without its particle |
| `particle_norm` | Normalized surname particle |
| `*_norm` | Normalized values intended for comparison |

For example, a surname containing a particle is represented separately:

- `particle`: `"de la"`
- `last`: `"Fontaine"`
- `last_norm`: `"de la fontaine"`
- `last_core_norm`: `"fontaine"`

Normalization standardizes accents, case, separators and punctuation for
comparison purposes, while the original and parsed components retain
their source information.
