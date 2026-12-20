
<!-- README.md is generated from README.Rmd. Please edit that file -->

# parse.names

<!-- badges: start -->

[![Codecov test
coverage](https://codecov.io/gh/Clement-LVD/parse.names/graph/badge.svg)](https://app.codecov.io/gh/Clement-LVD/parse.names)

[![R-CMD-check](https://github.com/Clement-LVD/parse.names/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/Clement-LVD/parse.names/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

`parse.names` provides tools to parse, normalize and compare
bibliographic author names in R.

It includes two main functions:

- `parse_names()` converts author names into structured components and
  normalized comparison fields.
- `resolve_homonyms()` groups name variants that are likely to refer to
  the same author.

## Installation

``` r
pak::pak("Clement-LVD/parse.names")
```

## Parsing author names

`parse_names()` converts a character vector into a data frame containing
the original names, parsed components and normalized representations.

``` r
library(parse.names)

authors <- c(
  "Smith, John-Patrick A.",
  "John Smith",
  "Smith J P",
  "J Smith",
  "Van der Berg John"
)

parsed <- parse_names(authors)

parsed[, c(
  "original", "first", "last", "particle",
  "initials", "complete_initials", "parse_scenario"
)]
#>                 original          first         last particle initials
#> 1 Smith, John-Patrick A. John-Patrick A        Smith     <NA>      J A
#> 2             John Smith           John        Smith     <NA>        J
#> 3              Smith J P            J P        Smith     <NA>      J P
#> 4                J Smith              J        Smith     <NA>        J
#> 5      Van der Berg John           John Van der Berg  Van der        J
#>   complete_initials         parse_scenario
#> 1             J P A                  comma
#> 2                 J            given_first
#> 3               J P surname_first_initials
#> 4                 J            given_first
#> 5                 J surname_first_particle
```

### Name order

Names containing a comma are always interpreted as surname-first.

For names without commas, the `surname_first` argument controls how name
order is determined:

| Value | Behaviour |
|----|----|
| `"auto"` (default) | Detects surname-first forms from trailing initials or a leading surname particle. Otherwise, assumes given-first order. |
| `"always"` | Forces surname-first interpretation. |
| `"never"` | Forces given-first interpretation. |

For example:

``` r
x <- c(
  "Smith, John",
  "Smith J P",
  "Van der Berg John",
  "John Van der Berg",
  "John Smith"
)

parse_names(x)[, c(
  "original", "first", "last", "particle", "parse_scenario"
)]
#>            original first         last particle         parse_scenario
#> 1       Smith, John  John        Smith     <NA>                  comma
#> 2         Smith J P   J P        Smith     <NA> surname_first_initials
#> 3 Van der Berg John  John Van der Berg  Van der surname_first_particle
#> 4 John Van der Berg  John Van der Berg  Van der            given_first
#> 5        John Smith  John        Smith     <NA>            given_first
```

The `parse_scenario` column records the strategy used:

- `comma`: comma-separated surname-first format.
- `given_first`: given-first interpretation.
- `surname_first_initials`: surname-first detected from trailing
  initials.
- `surname_first_particle`: surname-first detected from a leading
  particle.
- `surname_first_forced`: surname-first imposed by
  `surname_first = "always"`.

### Parsed components and initials

The parser distinguishes the complete surname from its core:

- `last`: complete surname, including any recognized particle.
- `last_core`: surname without its recognized particle.
- `particle`: recognized surname particle.

For example, `"Van der Berg, John"` produces `last = "Van der Berg"`,
`last_core = "Berg"` and `particle = "Van der"`.

Initials are represented in several complementary ways:

| Column | Description |
|----|----|
| `initials` | One initial per given-name token. |
| `complete_initials` | Initials for all components, including hyphenated given names. |
| `first_initials_explicit` | Initials explicitly present in the input. |
| `first_initials_derived` | Initials derived from complete given names. |
| `particle_initials` | Initials derived from surname particles. |

For example, `"Jean-Pierre René Smith"` produces `initials = "J R"` and
`complete_initials = "J P R"`.

### Normalization

Normalized fields are provided for name comparison. They are generated
from their corresponding parsed components using the `_norm` suffix.

Normalization transliterates accents, applies Unicode case folding and
standardizes punctuation, separators and whitespace.

For example:

``` r
x <- c(
  "Jean-François Martin",
  "Jean François Martin",
  "Martin, J-F"
)

parsed <- parse_names(x)

parsed[, c(
  "original", "first", "last_core",
  "first_norm", "last_core_norm",
  "initials_norm", "complete_initials_norm"
)]
#>               original         first last_core    first_norm last_core_norm
#> 1 Jean-François Martin Jean-François    Martin jean francois         martin
#> 2 Jean François Martin Jean François    Martin jean francois         martin
#> 3          Martin, J-F           J-F    Martin           j f         martin
#>   initials_norm complete_initials_norm
#> 1             j                    j f
#> 2           j f                    j f
#> 3           j f                    j f
```

The original input and parsed components are preserved separately.
Normalized fields are intended for comparison, not display.

### Ambiguous cases

Name parsing relies on structural clues and cannot always determine the
correct interpretation from the string alone.

**Surname particles and given names**

Recognized particles are detected case-insensitively. Lowercase tokens
can also be interpreted as particles, which may lead to incorrect
parsing when a given name resembles a recognized particle.

``` r
parse_names(c("C. Le Tran", "Le Tran"))[
  , c("original", "first", "particle", "last")
]
#>     original first particle    last
#> 1 C. Le Tran     C       Le Le Tran
#> 2    Le Tran  Tran     <NA>      Le
```

**Particles within given names**

For given-first names, a recognized particle following the first
given-name token may mark the beginning of the surname.

This can produce incorrect results when the particle actually belongs to
a compound given name.

**Ambiguous name order**

Without a comma, initials or a recognized leading particle, the order of
two complete name tokens cannot reliably be determined.

For example, `"Wang John"` may be either given-first or surname-first.
In automatic mode, it is interpreted as given-first. Use
`surname_first = "always"` or `"never"` when the expected convention is
known.

`clean_names()` is also available as a standalone preprocessing
function. It standardizes whitespace, typographic dashes and
apostrophes, and removes parenthetical content. It is already called
internally by `parse_names()`.

## Resolving author name variants

`resolve_homonyms()` groups records that are likely to refer to the same
author, even when their names are written differently.

It uses the parsed name components and normalized comparison fields to
compare complete given names, initials, surname cores and suffixes.

``` r
authors <- data.frame(
  author_name = c(
    "John Smith",
    "Smith, J.",
    "J. Smith",
    "John O'Smith",
    "John Smith Jr.",
    "John-Patrick Smith",
    "J-P Smith",
    "J. P. Smith",
    "Jane Smith"
  ),
  year = c(
    2018, 2020, 2022, 2021, 2023,
    2022, NA, NA, NA
  )
)

resolved <- resolve_homonyms(
  authors,
  name_col = "author_name",
  year_col = "year"
)

resolved
#>          author_name year author_name_order_candidate author_name_group
#> 1         John Smith 2018                       FALSE                 1
#> 2          Smith, J. 2020                       FALSE                 1
#> 3           J. Smith 2022                       FALSE                 1
#> 4       John O'Smith 2021                       FALSE                 1
#> 5     John Smith Jr. 2023                       FALSE                 1
#> 6 John-Patrick Smith 2022                       FALSE                 1
#> 7          J-P Smith   NA                       FALSE                 1
#> 8        J. P. Smith   NA                       FALSE                 1
#> 9         Jane Smith   NA                       FALSE                 2
#>   author_id author_name_resolved
#> 1         1       John Smith Jr.
#> 2         1       John Smith Jr.
#> 3         1       John Smith Jr.
#> 4         1       John Smith Jr.
#> 5         1       John Smith Jr.
#> 6         1       John Smith Jr.
#> 7         1       John Smith Jr.
#> 8         1       John Smith Jr.
#> 9         2           Jane Smith
```

The function adds columns including:

- `clean_name`: cleaned author name.
- `author_name_group`: identifier of the name-based group.
- `author_id`: final author identifier, including optional
  identity-based merges.
- `author_name_order_candidate`: flags potential given-name/surname
  inversions.
- `author_name_resolved`: representative name selected for each group.

### Matching options

Three parameters control how conservatively names are grouped:

| Parameter | Behaviour |
|----|----|
| `assign_ambiguous_to_largest` | When enabled, assigns ambiguous forms to a uniquely largest compatible group. |
| `one_letter_particle_prefix` | Allows one-letter surname particles, such as `O'` in `O'Hara`, to be ignored in applicable comparisons. |
| `resolve_reversed_names` | Enables comparison of unambiguous two-token names with reversed given-name and surname order. |

The default settings are intended to provide permissive matching while
avoiding ambiguous bridges between otherwise incompatible groups.

For more conservative matching:

``` r
resolve_homonyms(
  authors,
  name_col = "author_name",
  year_col = "year",
  assign_ambiguous_to_largest = FALSE,
  one_letter_particle_prefix = FALSE,
  resolve_reversed_names = FALSE
)
#>          author_name year author_name_order_candidate author_name_group
#> 1         John Smith 2018                       FALSE                 1
#> 2          Smith, J. 2020                       FALSE                 3
#> 3           J. Smith 2022                       FALSE                 4
#> 4       John O'Smith 2021                       FALSE                 1
#> 5     John Smith Jr. 2023                       FALSE                 1
#> 6 John-Patrick Smith 2022                       FALSE                 1
#> 7          J-P Smith   NA                       FALSE                 5
#> 8        J. P. Smith   NA                       FALSE                 6
#> 9         Jane Smith   NA                       FALSE                 2
#>   author_id author_name_resolved
#> 1         1       John Smith Jr.
#> 2         3            Smith, J.
#> 3         4             J. Smith
#> 4         1       John Smith Jr.
#> 5         1       John Smith Jr.
#> 6         1       John Smith Jr.
#> 7         5            J-P Smith
#> 8         6          J. P. Smith
#> 9         2           Jane Smith
```

### Identity-based resolution

The resolver can also use external identifiers to merge name groups, by
indicating column name(s) with the `proof_of_identity_cols` parameter.

Groups sharing the same non-missing identifier can therefore be merged
even when their name forms are substantially different.

``` r
x <- data.frame(
  author_name = c(
    "John Smith",
    "Corgy Research Center"
  ),
  author_orcid = c(
    "0000-0002-1825-0097",
    "0000-0002-1825-0097"
  )
)

resolve_homonyms(x, proof_of_identity_cols = "author_orcid")
#>             author_name        author_orcid author_name_order_candidate
#> 1            John Smith 0000-0002-1825-0097                       FALSE
#> 2 Corgy Research Center 0000-0002-1825-0097                       FALSE
#>   author_name_group author_id  author_name_resolved
#> 1                 2         2            John Smith
#> 2                 1         2 Corgy Research Center
```

In the example above, the `author_id` is harmonised because the
`author_orcid` is identical, whereas the group initially formed using
only the name was different (i.e. `author_name_group` column).

**Chaining between identifiers and transitivity.**

``` r

x <- data.frame(
  author_name = c(
    "John Smith",
    "Corgy Research Center",
    "CRSSmith"
  ),
  author_orcid = c(
    "0000-0002-1825-0097",
    "0000-0002-1825-0097",
    NA
  ),
  author_openalex_id = c(
    NA,
    "A5012345678",
    "A5012345678"
  )
)

out <- resolve_homonyms(
  x,
  proof_of_identity_cols = c(
    "author_orcid",
    "author_openalex_id"
  )
)

out[, c(
  "author_name",
  "author_name_group",
  "author_id"
)]
#>             author_name author_name_group author_id
#> 1            John Smith                 3         3
#> 2 Corgy Research Center                 1         3
#> 3              CRSSmith                 2         3
```

In this example, the first and second records share an ORCID, while the
second and third records share an OpenAlex ID. The resolver therefore
merges all three name groups through transitive identity matching, even
though no identifier is shared directly by the first and third records.
Their author_name_group values remain distinct, while their final
author_id is harmonized.

### Matching principles and limitations

The resolver follows several principles:

- Name tokens and initials are compared without relying on their order.
- Repeated tokens and initials are preserved during comparisons.
- Explicit initials are distinguished from initials derived from
  complete given names.
- Particle and compound-name adjustments are applied only where
  appropriate.
- Conflicting evidence can reject a match.
- All informative members of a group must be pairwise compatible,
  preventing ambiguous forms from merging otherwise distinct groups.

Name-based resolution remains heuristic. Similar names do not
necessarily identify the same person, and different names may refer to
the same person. External identifiers such as ORCID and OpenAlex IDs
provide additional evidence when available.

## Documentation

See the function documentation for the complete list of arguments,
output columns and parsing rules:

- `?clean_names`
- `?parse_names`
- `?resolve_homonyms`
