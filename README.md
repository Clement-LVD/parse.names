
<!-- README.md is generated from README.Rmd. Please edit that file -->

# parse.names

<!-- badges: start -->

[![Codecov test
coverage](https://codecov.io/gh/Clement-LVD/parse.names/graph/badge.svg)](https://app.codecov.io/gh/Clement-LVD/parse.names)

[![R-CMD-check](https://github.com/Clement-LVD/parse.names/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/Clement-LVD/parse.names/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

`parse.names` provides tools to parse and normalize bibliographic author
names in R.

It separates given names, surname particles, surname cores and suffixes,
while identifying initials. It also provides normalized fields designed
to facilitate name comparison across bibliographic sources.

## Installation

You can install the development version from GitHub:

``` r
# install.packages("pak")
pak::pak("Clement-LVD/parse.names")
```

## Parsing bibliographic author names

`parse_names()` converts a character vector of author names into a
structured data frame.

``` r
library(parse.names)

authors <- c(
  "Smith, John A.",
  "O'Connor, Patrick",
  "de la Fontaine, Jean-Pierre",
  "WANG Y",
  "Martin, J. F."
)

parsed <- parse_names(authors)

str(parsed)
#> 'data.frame':    5 obs. of  21 variables:
#>  $ original                    : chr  "Smith, John A." "O'Connor, Patrick" "de la Fontaine, Jean-Pierre" "WANG Y" ...
#>  $ first                       : chr  "John A" "Patrick" "Jean-Pierre" "Y" ...
#>  $ last                        : chr  "Smith" "Connor" "Fontaine" "WANG" ...
#>  $ particle                    : chr  NA "O'" "de la" NA ...
#>  $ suffix                      : chr  NA NA NA NA ...
#>  $ type                        : chr  "person" "person" "person" "person" ...
#>  $ first_name                  : chr  "John" "Patrick" "Jean-Pierre" NA ...
#>  $ first_initials              : chr  "J A" "P" "J" "Y" ...
#>  $ complete_initials           : chr  "J A" "P" "J P" "Y" ...
#>  $ first_initials_explicit     : chr  "A" NA NA "Y" ...
#>  $ first_initials_derived      : chr  "J" "P" "J" NA ...
#>  $ first_initials_explicit_norm: chr  "a" NA NA "y" ...
#>  $ first_initials_derived_norm : chr  "j" "p" "j" NA ...
#>  $ particle_initials           : chr  NA "O" "d l" NA ...
#>  $ first_norm                  : chr  "john a" "patrick" "jean pierre" "y" ...
#>  $ initials_norm               : chr  "j a" "p" "j" "y" ...
#>  $ complete_initials_norm      : chr  "j a" "p" "j p" "y" ...
#>  $ particle_initials_norm      : chr  NA "o" "d l" NA ...
#>  $ last_norm                   : chr  "smith" "o connor" "de la fontaine" "wang" ...
#>  $ last_core_norm              : chr  "smith" "connor" "fontaine" "wang" ...
#>  $ particle_norm               : chr  NA "o" "de la" NA ...
```

The parser handles, among other cases:

- Comma-separated surname-first names, such as “Smith, John”.

- Given-name-first names, such as “John Smith”.

- Compound given names, such as “Jean-Pierre”.

- Surname particles, such as “de la” or “van der”.

- Apostrophe prefixes, such as “O’Connor”.

- Explicit initials, such as “J. F.” or “J-F”.

- .Common suffixes, such as “Jr.” and “III”.

**Name order.** Names containing commas are interpreted as
surname-first.

For names without commas, the surname_first argument controls how
components are assigned.

“auto” (default): detects surname-first forms when the final token looks
like an initial.

“yes”: interprets uncommaed names as surname-first.

“no”: interprets uncommaed names as given-name-first.

``` r
results <- parse_names(
  c("WANG Y", "John Smith"),
  surname_first = "auto"
)

str(results)
#> 'data.frame':    2 obs. of  21 variables:
#>  $ original                    : chr  "WANG Y" "John Smith"
#>  $ first                       : chr  "Y" "John"
#>  $ last                        : chr  "WANG" "Smith"
#>  $ particle                    : chr  NA NA
#>  $ suffix                      : chr  NA NA
#>  $ type                        : chr  "person" "person"
#>  $ first_name                  : chr  NA "John"
#>  $ first_initials              : chr  "Y" "J"
#>  $ complete_initials           : chr  "Y" "J"
#>  $ first_initials_explicit     : chr  "Y" NA
#>  $ first_initials_derived      : chr  NA "J"
#>  $ first_initials_explicit_norm: chr  "y" NA
#>  $ first_initials_derived_norm : chr  NA "j"
#>  $ particle_initials           : chr  NA NA
#>  $ first_norm                  : chr  "y" "john"
#>  $ initials_norm               : chr  "y" "j"
#>  $ complete_initials_norm      : chr  "y" "j"
#>  $ particle_initials_norm      : chr  NA NA
#>  $ last_norm                   : chr  "wang" "smith"
#>  $ last_core_norm              : chr  "wang" "smith"
#>  $ particle_norm               : chr  NA NA
```

The automatic mode is heuristic: ambiguous names may require an explicit
choice.

**Parsed and normalized fields.** The returned data frame preserves the
original input and provides several complementary representations.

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

Normalization standardizes case, accents, separators and punctuation to
facilitate comparison. Original and parsed components remain available
separately.

**Comparing name variants.** A useful feature for bibliographic data
processing is the distinction between initials explicitly supplied by a
source and initials derived from complete given names. For example,
“Jean-François Martin” and “Martin, J-F” provide different levels of
information but can be compared through their normalized initials.

``` r
variants <- c(
  "Jean-François Martin",
  "Martin, J-F"
)

parsed_variants <- parse_names(variants)

str(parsed_variants)
#> 'data.frame':    2 obs. of  21 variables:
#>  $ original                    : chr  "Jean-François Martin" "Martin, J-F"
#>  $ first                       : chr  "Jean-François" "J-F"
#>  $ last                        : chr  "Martin" "Martin"
#>  $ particle                    : chr  NA NA
#>  $ suffix                      : chr  NA NA
#>  $ type                        : chr  "person" "person"
#>  $ first_name                  : chr  "Jean-François" NA
#>  $ first_initials              : chr  "J" "J F"
#>  $ complete_initials           : chr  "J F" "J F"
#>  $ first_initials_explicit     : chr  NA "J F"
#>  $ first_initials_derived      : chr  "J" NA
#>  $ first_initials_explicit_norm: chr  NA "j f"
#>  $ first_initials_derived_norm : chr  "j" NA
#>  $ particle_initials           : chr  NA NA
#>  $ first_norm                  : chr  "jean francois" "j f"
#>  $ initials_norm               : chr  "j" "j f"
#>  $ complete_initials_norm      : chr  "j f" "j f"
#>  $ particle_initials_norm      : chr  NA NA
#>  $ last_norm                   : chr  "martin" "martin"
#>  $ last_core_norm              : chr  "martin" "martin"
#>  $ particle_norm               : chr  NA NA
```

This distinction is useful when comparing author records from databases
that do not consistently provide complete given names.

**Surname particles.** Surname particles are kept separate from the
surname core.

``` r
parsed_particle <- parse_names("de la Fontaine, Jean-Pierre")

str(parsed_particle)
#> 'data.frame':    1 obs. of  21 variables:
#>  $ original                    : chr "de la Fontaine, Jean-Pierre"
#>  $ first                       : chr "Jean-Pierre"
#>  $ last                        : chr "Fontaine"
#>  $ particle                    : chr "de la"
#>  $ suffix                      : chr NA
#>  $ type                        : chr "person"
#>  $ first_name                  : chr "Jean-Pierre"
#>  $ first_initials              : chr "J"
#>  $ complete_initials           : chr "J P"
#>  $ first_initials_explicit     : chr NA
#>  $ first_initials_derived      : chr "J"
#>  $ first_initials_explicit_norm: chr NA
#>  $ first_initials_derived_norm : chr "j"
#>  $ particle_initials           : chr "d l"
#>  $ first_norm                  : chr "jean pierre"
#>  $ initials_norm               : chr "j"
#>  $ complete_initials_norm      : chr "j p"
#>  $ particle_initials_norm      : chr "d l"
#>  $ last_norm                   : chr "de la fontaine"
#>  $ last_core_norm              : chr "fontaine"
#>  $ particle_norm               : chr "de la"
```

This representation makes it possible to compare surnames either with or
without their particles, depending on the matching strategy.

## Parsing rules

### Name parsing rules

| Situation | Input | `first` | `particle` | `last` | Rule |
|----|----|----|----|----|----|
| Comma-separated | `Smith, John A.` | `John A` | `NA` | `Smith` | A comma always indicates surname-first order. |
| Comma-separated with particles | `de la Fontaine, Jean` | `Jean` | `de la` | `Fontaine` | Leading particles are extracted from the surname field. |
| Automatic, given-first | `John Smith` | `John` | `NA` | `Smith` | Without a comma, given-first is the default. |
| Automatic, surname-first | `Smith J P` | `J P` | `NA` | `Smith` | Explicit final initials trigger surname-first detection. |
| Forced surname-first | `Wang John` | `John` | `NA` | `Wang` | With `surname_first = "yes"`, the final token is assigned to the given name when no final initials are present. |
| Forced given-first | `Smith J` | `Smith` | `NA` | `J` | With `surname_first = "no"`, final initials do not trigger surname-first detection. |
| Given-first with particles | `Jean van der Berg` | `Jean` | `van der` | `Berg` | The first particle after the given name marks the beginning of the surname; consecutive leading particles are grouped together. |
| Apostrophe prefix | `O'Connor, Patrick` | `Patrick` | `O'` | `Connor` | Apostrophe prefixes are treated as surname particles. |
| Suffix | `Smith, John Jr.` / `Smith Jr., John` | `John` | `NA` | `Smith` | Suffixes are checked at the end of the given-name field first, then at the end of the surname field. |

Particle recognition is case-insensitive and also considers lowercase
tokens as potential particles. Only particles at the beginning of the
surname are extracted.

### Limitations and ambiguous cases

Some names cannot be parsed reliably from their written form alone.

- **Given names mistaken for particles.** Lowercase tokens are
  considered potential surname particles. As a result, given names such
  as “Le” (unaccented form of `Lé`) may be misinterpreted as particles
  if there are surounded by text (e.g. `C. Le Tran`). This given name
  will be interpreted as a first name when it’s the first token, e.g.,
  `Le Tran`.

- **Particles used as separators.** In given-first names, the first
  recognized particle after the first token marks the beginning of the
  surname. For example, `Lucia Olivera de Pereira` is parsed as
  `first = "Lucia Olivera"`, `particle = "de"`, `last = "Pereira"`. This
  may incorrectly assign part of a compound given name to the given-name
  field. The parser deliberately uses this rule because distinguishing a
  surname particle from a particle occurring within a given name is not
  always possible from the string alone.
