
<!-- README.md is generated from README.Rmd. Please edit that file -->

# parse.names

<!-- badges: start -->

[![Codecov test
coverage](https://codecov.io/gh/Clement-LVD/parse.names/graph/badge.svg)](https://app.codecov.io/gh/Clement-LVD/parse.names)

[![R-CMD-check](https://github.com/Clement-LVD/parse.names/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/Clement-LVD/parse.names/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

`parse.names` provides tools to parse and normalize bibliographic author
names in R.

It extracts given names, surname particles, surname cores and suffixes,
while identifying explicit and derived initials. Normalized fields
facilitate the comparison of author names across bibliographic sources.

## Installation

You can install the development version from GitHub:

``` r
# install.packages("pak")
pak::pak("Clement-LVD/parse.names")
```

## Overview

parse.names provide several functions, from the lowest level to the
highest level:

- `clean_names()`

- `parse_names()` - internally standardizes names using `clean_names()`

- `resolve_homonyms()` - internally parse names using `parse_names()`

## Cleaning author names

`clean_names()` provides an optional preprocessing step before parsing.
It standardizes whitespace, typographic dashes and apostrophes, and
removes parenthetical content. Accents are preserved.

``` r

library(parse.names)

names <- c(
  "  Van   Der Berg, Jan  ",
  "O\u2019Connor, Patrick",
  "Smith\u2014Jones, John",
  "Saqr, Mohammed (ORCID: 0000-0000)"
)

clean_names(names)
#> [1] "Van Der Berg, Jan" "O'Connor, Patrick" "Smith-Jones, John"
#> [4] "Saqr, Mohammed"
```

This step is already performed internally by `parse_names()` (see
below), so calling `clean_names()` beforehand is not necessary.

## Parsing bibliographic author names

`parse_names()` converts a character vector of author names into a
structured data frame.

``` r

authors <- c(
  "Smith, John-Patrick A.",
  "John Smith",
  "Smith J P", "J Smith")

parsed <- parse_names(authors)

str(parsed)
#> 'data.frame':    4 obs. of  26 variables:
#>  $ original                      : chr  "Smith, John-Patrick A." "John Smith" "Smith J P" "J Smith"
#>  $ first                         : chr  "John-Patrick A" "John" "J P" "J"
#>  $ last                          : chr  "Smith" "Smith" "Smith" "Smith"
#>  $ particle                      : chr  NA NA NA NA
#>  $ suffix                        : chr  NA NA NA NA
#>  $ parse_scenario                : chr  "comma" "given_first" "surname_first_initials" "given_first"
#>  $ first_name                    : chr  "John-Patrick" "John" NA NA
#>  $ first_names_norm              :List of 4
#>   ..$ : chr "john patrick"
#>   ..$ : chr "john"
#>   ..$ : chr 
#>   ..$ : chr 
#>   ..- attr(*, "class")= chr "AsIs"
#>  $ first_names_components        :List of 4
#>   ..$ :List of 1
#>   .. ..$ : chr  "John" "Patrick"
#>   ..$ :List of 1
#>   .. ..$ : chr "John"
#>   ..$ : list()
#>   ..$ : list()
#>   ..- attr(*, "class")= chr "AsIs"
#>  $ compound_names                :List of 4
#>   ..$ :List of 1
#>   .. ..$ : chr  "John" "Patrick"
#>   ..$ : list()
#>   ..$ : list()
#>   ..$ : list()
#>   ..- attr(*, "class")= chr "AsIs"
#>  $ compound_names_norm           :List of 4
#>   ..$ :List of 1
#>   .. ..$ : chr  "john" "patrick"
#>   ..$ : list()
#>   ..$ : list()
#>   ..$ : list()
#>   ..- attr(*, "class")= chr "AsIs"
#>  $ first_initials                : chr  "J A" "J" "J P" "J"
#>  $ complete_initials             : chr  "J P A" "J" "J P" "J"
#>  $ first_initials_explicit       : chr  "A" NA "J P" "J"
#>  $ first_initials_explicit_tokens:List of 4
#>   ..$ : chr "A"
#>   ..$ : chr 
#>   ..$ : chr  "J" "P"
#>   ..$ : chr "J"
#>   ..- attr(*, "class")= chr "AsIs"
#>  $ first_initials_derived        : chr  "J" "J" NA NA
#>  $ first_initials_explicit_norm  : chr  "a" NA "j p" "j"
#>  $ first_initials_derived_norm   : chr  "j" "j" NA NA
#>  $ particle_initials             : chr  NA NA NA NA
#>  $ first_norm                    : chr  "john patrick a" "john" "j p" "j"
#>  $ initials_norm                 : chr  "j a" "j" "j p" "j"
#>  $ complete_initials_norm        : chr  "j p a" "j" "j p" "j"
#>  $ particle_initials_norm        : chr  NA NA NA NA
#>  $ last_norm                     : chr  "smith" "smith" "smith" "smith"
#>  $ last_core_norm                : chr  "smith" "smith" "smith" "smith"
#>  $ particle_norm                 : chr  NA NA NA NA
```

The output preserves the original input and provides several
complementary representations of each name. Normalization standardizes
case, accents, separators and punctuation to facilitate comparison.
Original and parsed components remain available separately.

**Parsed and normalized fields.**

| Columns | Description |
|----|----|
| `first`, `last`, `particle`, `suffix` | Parsed name components |
| `first_name` | First complete given name |
| `first_initials` | Initials associated with the given names |
| `complete_initials` | Combined explicit and derived initials |
| `first_initials_explicit` | Initials present in the source |
| `first_initials_derived` | Initials derived from complete given names |
| `particle_initials` | Initials derived from surname particles |
| `first_norm`, `initials_norm` | Normalized given-name fields |
| `last_norm` | Normalized complete surname, including its particle |
| `last_core_norm` | Normalized surname without its particle |
| `particle_norm` | Normalized surname particle |
| `*_norm` | Normalized values intended for comparison |

The `parse_scenario` column records the parsing strategy selected for
each name : “comma” (comma-separated surname-first format),
“given_first”, “surname_first_initials” (surname-first is detected from
final initials), “surname_first_particle” (surname-first is detected
from a leading particle), “surname_first_forced” (surname-first imposed
by surname_first = “always” parameter).

**Name order detection.** TODO

**Surname.** Names containing a comma are always interpreted as
surname-first, independently of the surname_first argument. For names
without commas, the parameter `surname_first` controls how the parser
determines the boundary between given names and the surname.

| Value (`surname_first` parameter) | Behaviour |
|----|----|
| “auto” (default) | Automatically detects surname-first forms from final initials or a leading surname particle. Otherwise, uses given-first order. |
| “always” | Forces surname-first interpretation for all names without commas. |
| “never” | Forces given-first interpretation for all names without commas. |

The automatic mode relies on structural clues in the name:

- Final initials: a name ending in one or more initials is interpreted
  as surname-first. For example, “Smith J P”.

- Leading surname particles: a name beginning with a recognized surname
  particle is interpreted as surname-first. For example, “Van der Berg
  John”.

These rules are heuristic. The written form alone does not always make
the name order unambiguous.

**Comparing name variants.** A useful feature for bibliographic data
processing is the distinction between initials explicitly supplied by a
source and initials derived from complete given names. This distinction
is useful when comparing author records from databases that do not
consistently provide complete given names.

``` r
variants <- c( "Jean-François Martin", "Jean François Martin", "Martin, J-F")

parsed_variants <- parse_names(variants)

str(parsed_variants)
#> 'data.frame':    3 obs. of  26 variables:
#>  $ original                      : chr  "Jean-François Martin" "Jean François Martin" "Martin, J-F"
#>  $ first                         : chr  "Jean-François" "Jean François" "J-F"
#>  $ last                          : chr  "Martin" "Martin" "Martin"
#>  $ particle                      : chr  NA NA NA
#>  $ suffix                        : chr  NA NA NA
#>  $ parse_scenario                : chr  "given_first" "given_first" "comma"
#>  $ first_name                    : chr  "Jean-François" "Jean" NA
#>  $ first_names_norm              :List of 3
#>   ..$ : chr "jean francois"
#>   ..$ : chr  "jean" "francois"
#>   ..$ : chr 
#>   ..- attr(*, "class")= chr "AsIs"
#>  $ first_names_components        :List of 3
#>   ..$ :List of 1
#>   .. ..$ : chr  "Jean" "François"
#>   ..$ :List of 2
#>   .. ..$ : chr "Jean"
#>   .. ..$ : chr "François"
#>   ..$ : list()
#>   ..- attr(*, "class")= chr "AsIs"
#>  $ compound_names                :List of 3
#>   ..$ :List of 1
#>   .. ..$ : chr  "Jean" "François"
#>   ..$ : list()
#>   ..$ : list()
#>   ..- attr(*, "class")= chr "AsIs"
#>  $ compound_names_norm           :List of 3
#>   ..$ :List of 1
#>   .. ..$ : chr  "jean" "francois"
#>   ..$ : list()
#>   ..$ : list()
#>   ..- attr(*, "class")= chr "AsIs"
#>  $ first_initials                : chr  "J" "J F" "J F"
#>  $ complete_initials             : chr  "J F" "J F" "J F"
#>  $ first_initials_explicit       : chr  NA NA "J F"
#>  $ first_initials_explicit_tokens:List of 3
#>   ..$ : chr 
#>   ..$ : chr 
#>   ..$ : chr "J-F"
#>   ..- attr(*, "class")= chr "AsIs"
#>  $ first_initials_derived        : chr  "J" "J F" NA
#>  $ first_initials_explicit_norm  : chr  NA NA "j f"
#>  $ first_initials_derived_norm   : chr  "j" "j f" NA
#>  $ particle_initials             : chr  NA NA NA
#>  $ first_norm                    : chr  "jean francois" "jean francois" "j f"
#>  $ initials_norm                 : chr  "j" "j f" "j f"
#>  $ complete_initials_norm        : chr  "j f" "j f" "j f"
#>  $ particle_initials_norm        : chr  NA NA NA
#>  $ last_norm                     : chr  "martin" "martin" "martin"
#>  $ last_core_norm                : chr  "martin" "martin" "martin"
#>  $ particle_norm                 : chr  NA NA NA
```

These records do not contain the same information, but their normalized
initials can help identify them as potential variants of the same name
(e.g., `last_core_norm` & `complete_initials_norm` are similar).

## Parsing operations

`parse_names()` converts bibliographic name strings into structured
components and normalized comparison fields. It internally calls
`clean_names()` and processes distinct input strings only once.

| Step | Operation | Description |
|----|----|----|
| 1 | Tokenization | Split names into comma-separated fields and whitespace-delimited tokens, while handling apostrophe prefixes. |
| 2 | Suffix detection | Recognize and remove suffixes such as `Jr`, `Sr`, `II`, `III` and `IV`, including supported ordinal aliases. |
| 3 | Name-order detection | Interpret comma-separated names as surname-first. For names without commas, use `surname_first` (`"auto"`, `"always"` or `"never"`). |
| 4 | Given-name identification | Identify given-name tokens using the selected order and structural boundaries, including trailing initials and surname particles. |
| 5 | Surname-particle extraction | Extract recognized leading surname particles separately from the surname core. |
| 6 | Component assembly | Reconstruct the given-name field, surname core, particle and suffix for each input name. |
| 7 | Initial derivation | Distinguish explicit initials from initials derived from complete given names. Expand hyphenated given names into their individual components in `complete_initials`. |
| 8 | Normalization | Generate normalized comparison fields by transliterating accents, converting to lowercase and standardizing punctuation, separators and whitespace. |

**Parsing scenarios**

The `parse_scenario` column records the strategy selected for each name:

| Scenario | Description |
|----|----|
| `comma` | Comma-separated surname-first format. |
| `given_first` | Given-first interpretation when no surname-first signal is detected. |
| `surname_first_initials` | Surname-first order detected from trailing initials. |
| `surname_first_particle` | Surname-first order detected from a leading recognized particle. |
| `surname_first_forced` | Surname-first interpretation imposed by `surname_first = "always"`. |

In automatic mode, trailing initials take precedence over a
leading-particle signal. When neither is present, the parser assumes
given-first order.

**Complete examples.**

``` r

x <- c( 
"Van der Berg John", "Van der Berg, John", 
"Van der Berg J.", "Van der Berg J, II",
"J. Van der Berg", "J Van der Berg",
"John Van der Berg","John van der Berg")

parse_names(x)
#>             original first last particle suffix         parse_scenario
#> 1  Van der Berg John  John Berg  Van der   <NA> surname_first_particle
#> 2 Van der Berg, John  John Berg  Van der   <NA>                  comma
#> 3    Van der Berg J.     J Berg  Van der   <NA> surname_first_initials
#> 4 Van der Berg J, II     J Berg  Van der     II                  comma
#> 5    J. Van der Berg     J Berg  Van der   <NA>            given_first
#> 6     J Van der Berg     J Berg  Van der   <NA>            given_first
#> 7  John Van der Berg  John Berg  Van der   <NA>            given_first
#> 8  John van der Berg  John Berg  van der   <NA>            given_first
#>   first_name first_names_norm first_names_components compound_names
#> 1       John             john                   John               
#> 2       John             john                   John               
#> 3       <NA>                                                       
#> 4       <NA>                                                       
#> 5       <NA>                                                       
#> 6       <NA>                                                       
#> 7       John             john                   John               
#> 8       John             john                   John               
#>   compound_names_norm first_initials complete_initials first_initials_explicit
#> 1                                  J                 J                    <NA>
#> 2                                  J                 J                    <NA>
#> 3                                  J                 J                       J
#> 4                                  J                 J                       J
#> 5                                  J                 J                       J
#> 6                                  J                 J                       J
#> 7                                  J                 J                    <NA>
#> 8                                  J                 J                    <NA>
#>   first_initials_explicit_tokens first_initials_derived
#> 1                                                     J
#> 2                                                     J
#> 3                              J                   <NA>
#> 4                              J                   <NA>
#> 5                              J                   <NA>
#> 6                              J                   <NA>
#> 7                                                     J
#> 8                                                     J
#>   first_initials_explicit_norm first_initials_derived_norm particle_initials
#> 1                         <NA>                           j               V d
#> 2                         <NA>                           j               V d
#> 3                            j                        <NA>               V d
#> 4                            j                        <NA>               V d
#> 5                            j                        <NA>               V d
#> 6                            j                        <NA>               V d
#> 7                         <NA>                           j               V d
#> 8                         <NA>                           j               v d
#>   first_norm initials_norm complete_initials_norm particle_initials_norm
#> 1       john             j                      j                    v d
#> 2       john             j                      j                    v d
#> 3          j             j                      j                    v d
#> 4          j             j                      j                    v d
#> 5          j             j                      j                    v d
#> 6          j             j                      j                    v d
#> 7       john             j                      j                    v d
#> 8       john             j                      j                    v d
#>      last_norm last_core_norm particle_norm
#> 1 van der berg           berg       van der
#> 2 van der berg           berg       van der
#> 3 van der berg           berg       van der
#> 4 van der berg           berg       van der
#> 5 van der berg           berg       van der
#> 6 van der berg           berg       van der
#> 7 van der berg           berg       van der
#> 8 van der berg           berg       van der
```

## Parsing rules

### Name parsing rules

    #>                  input   first particle     last
    #> 1       Smith, John A.  John A     <NA>    Smith
    #> 2 de la Fontaine, Jean    Jean    de la Fontaine
    #> 3           John Smith    John     <NA>    Smith
    #> 4            Smith J P     J P     <NA>    Smith
    #> 5    Van der Berg John    John  Van der     Berg
    #> 6    Jean van der Berg    Jean  van der     Berg
    #> 7    O'Connor, Patrick Patrick       O'   Connor
    #> 8      Smith, John Jr.    John     <NA>    Smith
    #>                             situation
    #> 1                     Comma-separated
    #> 2      Comma-separated with particles
    #> 3                         Given-first
    #> 4         Surname-first with initials
    #> 5 Surname-first with leading particle
    #> 6          Given-first with particles
    #> 7                   Apostrophe prefix
    #> 8                              Suffix

Particle recognition is case-insensitive and also considers lowercase
tokens as potential particles. Only particles at the beginning of the
surname are extracted.

### Limitations and ambiguous cases

Some names cannot be parsed reliably from their written form alone. The
parser applies consistent structural rules, but these rules can produce
ambiguous or incorrect results.

**Given names mistaken for particles.** Lowercase tokens can be
interpreted as surname particles. This may affect given names that
resemble recognized particles.

For example, if the accent in the given name “Lé” is missing from the
source, the unaccented token “Le” may be mistaken for a surname particle
in “C. Le Tran”.

``` r

parse_names(c("C. Le Tran", "Le Tran"))[  , c("original", "first", "particle", "last", "complete_initials_norm") ]
#>     original first particle last complete_initials_norm
#> 1 C. Le Tran     C       Le Tran                      c
#> 2    Le Tran  Tran     <NA>   Le                      t
```

Here the parser returns `first = "C"`, `particle = "Le"` and
`last = "Tran"`, although “Le” may actually be part of the given name.

**Particles used within given names.** For given-first names, the first
recognized particle after the first token marks the beginning of the
surname.

For example, an ambiguous form will be “Lucia Olivera de Pereira”:

``` r

tricky_forms <- c("Lucia Olivera de Pereira", "Olivera de Pereira, Luciana", "Olivera de Pereira, L.")

parse_names(tricky_forms)[  , c("original", "first", "particle", "last_core_norm", "complete_initials_norm") ]
#>                      original         first particle     last_core_norm
#> 1    Lucia Olivera de Pereira Lucia Olivera       de            pereira
#> 2 Olivera de Pereira, Luciana       Luciana     <NA> olivera de pereira
#> 3      Olivera de Pereira, L.             L     <NA> olivera de pereira
#>   complete_initials_norm
#> 1                    l o
#> 2                      l
#> 3                      l
```

If “Olivera de Pereira” is the actual surname, the “Lucia Olivera de
Pereira” form in the example above will be parsed incorrectly : the name
will be interpreted as following the particle ‘de’. On the contrary, the
other forms will be parsed correctly, as the first name comes after a
comma.

Where there is no information on the position of the first names (e.g. a
comma), if a particle occurs within a compound given name rather than in
the surname, the parser cannot reliably distinguish the two situations
from the string alone.

**Ambiguous name order.**

Short names and names containing neither initials nor recognizable
particles may not provide enough information to determine their order.

For example, “Wang John” could represent either a given-first or a
surname-first name. In automatic mode, it is interpreted as given-first.
Use surname_first = “always” or surname_first = “never” when the
expected convention is known.

``` r

parse_names(c("Wang John", "John Wang") )[  , c("original", "first", "particle", "last", "complete_initials_norm") ]
#>    original first particle last complete_initials_norm
#> 1 Wang John  Wang     <NA> John                      w
#> 2 John Wang  John     <NA> Wang                      j
```

The parser cannot reliably determine name order from two complete name
tokens alone. In automatic mode, it assumes given-first order.

Consequently, “Wang John” will be parsed as `first = "Wang"` and
`last = "John"`, even if the actual order is surname-first.

XXX TODO : ajouter l’identification des candidats a ce dernier type de
permutation : nom et prenoms inverses et that’s all.

XXX AJOUT COLONNE RECENTE A FORMALISER : prenoms composes et prenoms
composes_norm XXX Pour comparer “Jean françois” et “Jean-françois” et
“Jean” proprement. Afin de gérer naturellement l’inclusion
“Jean-François Marc Smith” qui s’écrit “Jean-François Marc Smith” et
“Jean François Marc Smith”, et “Jean-François Smith”… et plus tard on va
comparer avec “J. M. Smith”, “J. Smith” (donc on veux retirer le “F” !)
ou encore “J. F. Smith” et “J. M. Smith” (ne seraient pas captés sinon
si on ne retire pas le F pour l’occasion du coté des initiales
considérées !) xxx

## Grouping homonyms algorithm

### Overview

The algorithm aims to group homonyms together, even if this results in
incorrect groupings (e.g., to simplify tables listing authors and reduce
the number of operations grouped by author). Settings are available to
make the grouping less aggressive.

``` r
authors <- data.frame(
  author_name = c(
    "John Smith",
    "Smith, J.",
    "J. Smith",
    "John O'Smith",
    "John Smith Jr.",
     "John-Patrick Smith", "J-P Smith", "J-P. Smith", "J. P. OSmith",
    "Jane Smith"
  ),
  year = c(2018, 2020, 2022, 2021, 2023, 2022, rep(NA, 4 ))
)

resolved <- resolve_homonyms(
  authors,
  name_col = "author_name",
  year_col = "year",
  assign_ambiguous_to_largest = TRUE,
  one_letter_particle_prefix = TRUE
)

resolved
#>           author_name year author_name_order_candidate author_name_group
#> 1          John Smith 2018                       FALSE                 1
#> 2           Smith, J. 2020                       FALSE                 1
#> 3            J. Smith 2022                       FALSE                 1
#> 4        John O'Smith 2021                       FALSE                 1
#> 5      John Smith Jr. 2023                       FALSE                 1
#> 6  John-Patrick Smith 2022                       FALSE                 1
#> 7           J-P Smith   NA                       FALSE                 1
#> 8          J-P. Smith   NA                       FALSE                 1
#> 9        J. P. OSmith   NA                       FALSE                 1
#> 10         Jane Smith   NA                       FALSE                 2
#>    author_id author_name_resolved
#> 1          1       John Smith Jr.
#> 2          1       John Smith Jr.
#> 3          1       John Smith Jr.
#> 4          1       John Smith Jr.
#> 5          1       John Smith Jr.
#> 6          1       John Smith Jr.
#> 7          1       John Smith Jr.
#> 8          1       John Smith Jr.
#> 9          1       John Smith Jr.
#> 10         2           Jane Smith
```

The `resolve_homonyms()` function adds four columns:

- clean_name: cleaned author name.

- author_name_group: resolved group identifier.

- author_id: an optional consolidated id from some specific variables,
  default is the same value as ‘author_name_group’.

- author_name_order_candidate: flags potential given-name/surname
  inversions for review.

- author_name_resolved: representative name selected for each group,
  preferring the most recent occurrence.

### Parameters

#### Controlling the resolver’s aggressiveness

Three parameters control how conservatively author names are matched:

- `assign_ambiguous_to_largest = TRUE`: assigns ambiguous names to the
  largest compatible author group. Set to `FALSE` to avoid assigning
  ambiguous forms when the match is not sufficiently clear.

- `one_letter_particle_prefix = TRUE`: allows one-letter surname
  particles (e.g. `O'` in `O'Smith`) to be ignored when comparing
  reversed name forms. Set to `FALSE` to disable this matching rule.

- `resolve_reversed_names = TRUE`: enables an additional comparison for
  unambiguous two-token names with reversed given-name and surname order
  (e.g. `John Wang` and `Wang John`). Set to `FALSE` to flag these cases
  as potential order inversions without merging them.

``` r
x <- data.frame(
  author_name = c(
    "John Smith", "J. Smith",
    "John O'Smith", "Smith John"
  )
)

# Conservative matching
out <- resolve_homonyms(
  x,
  assign_ambiguous_to_largest = FALSE,
  one_letter_particle_prefix = FALSE,
  resolve_reversed_names = FALSE
)

# More permissive matching (default settings)
out <- resolve_homonyms(x)
```

#### Additional identity-based resolution

The resolver can also use external author identifiers through
`proof_of_identity_cols`, which defaults to:

``` r
c("author_openalex_id", "author_orcid")
```

After name-based clustering, a second pass uses these identifiers as
evidence of author identity to merge groups that share a matching
identifier. This provides a lightweight additional resolution step,
particularly useful when an author’s name appears in substantially
different forms.

``` r

x <- data.frame(
  author_name = c("John Smith", "Layla-Transgender-Firstname New-Wedding-Name"),
  author_orcid = c(
    "0000-0002-1825-0097",
    "0000-0002-1825-0097"
  )
)

out <- resolve_homonyms(x)

out[, c("author_name", "author_name_group", "author_id")]
#>                                    author_name author_name_group author_id
#> 1                                   John Smith                 2         2
#> 2 Layla-Transgender-Firstname New-Wedding-Name                 1         1
```

#### Details

`resolve_homonyms()` compares parsed name forms and groups records that
are compatible with the same author identity. Parsing is performed
internally by `parse_names()`; the operations below describe the
resolution stage only.

### Resolving operations

| Step | Operation | Description |
|----|----|----|
| 1 | Form deduplication | Deduplicate identical parsed comparison forms while retaining their occurrence frequencies. |
| 2 | Inversion detection | Flag potential two-token given-name/surname inversions in `author_name_order_candidate`. Optionally add comparison-only reversed forms when `resolve_reversed_names = TRUE`. |
| 3 | Surname blocking | Restrict comparisons to forms sharing a normalized surname core. Optionally accommodate single-letter apostrophe prefixes (e.g. `O'Hara` and `Ohara`) when the alias is unambiguous. |
| 4 | Candidate generation | Identify potentially comparable pairs through shared given-name tokens or initials, avoiding exhaustive pairwise comparisons. |
| 5 | Complete-name comparison | Compare complete given names as unordered multisets. A compound given name may be reduced to its first component on one side of a comparison. |
| 6 | Derived-to-explicit initials | Compare initials derived from complete given names against initials explicitly supplied in the source. |
| 7 | Explicit-initial comparison | Compare explicit initials after accounting for particle initials and applicable compound-name components. |
| 8 | Suffix compatibility | Reject comparisons between forms with conflicting recognized suffixes. |
| 9 | Strict clustering | Build groups in which every informative pair must be compatible. Re-evaluate context-dependent comparisons and remove ambiguous bridge forms rather than merging otherwise distinct groups. |
| 10 | Surname-only matching | Handle forms without given-name evidence separately, using surname and suffix compatibility. |
| 11 | Ambiguity handling | Assign forms matching exactly one group. Optionally assign ambiguous forms to a uniquely largest compatible group with `assign_ambiguous_to_largest = TRUE`. |
| 12 | Identity-based second pass | Optionally merge existing groups sharing identical non-missing values in `proof_of_identity_cols`. |
| 13 | Representative selection | Select the most recent valid original name in each name group, or the first occurrence when no date column is supplied. |

**Key comparison principles**

- Name tokens and initials are compared as unordered multisets,
  preserving repeated occurrences.
- Comparisons are cumulative: contradictory evidence rejects a match,
  and at least one positive comparison is required.
- Derived initials are never reduced. Particle and compound-component
  adjustments apply only to explicit initials.
- Every informative pair in a group must be compatible. Ambiguous forms
  cannot bridge otherwise distinct groups.
- `author_name_group` identifies name-based groups; `author_id` contains
  the final identifiers after optional identity-based merging.

legacy explications

Several steps are used by the grouping algorithm.

| Step | Operation | Logic |
|----|----|----|
| 1 | Parsing | Extract surname cores, particles, given names, initials and suffixes. |
| 2 | Deduplication | Group identical parsed forms while retaining occurrence frequencies. |
| 3 | Surname normalization | Group by surname core; optionally normalize single-letter apostrophe particles as surname aliases. |
| 4 | Suffix matching | Handle forms without given-name evidence separately, using suffix compatibility. |
| 5 | Complete-name comparison | Compare given-name components using order-independent multiset inclusion, with limited compound-name reduction. |
| 6 | Derived-to-explicit initials | Compare derived initials against explicit initials, accounting for particle and compound-name evidence. |
| 7 | Explicit-initial comparison | Compare explicit initials after applicable particle and compound-component adjustments. |
| 8 | Strict clustering | Require pairwise compatibility between all informative forms within a group. |
| 9 | Ambiguity resolution | Assign forms matching one group; optionally assign ambiguous forms to a uniquely largest compatible group. |
| 10 | Representative selection | Select the most recent valid cleaned name, or the first occurrence if no date is provided. |

**Key principles**

- Comparisons are cumulative: positive evidence supports a match;
  contradictory evidence rejects it.
- Names and initials are compared as unordered multisets, preserving
  duplicates.
- Derived initials are never reduced; particle and compound adjustments
  apply only to explicit initials.
- Ambiguous forms never merge otherwise distinct groups.
- Unresolved occurrences receive separate group identifiers.

Note that the default particle setting is tolerate the particle
modification over time.

``` r

# parse_names(c( "John Hara", "J. Van der Hara", "John O'Hara"))
```

## Focus on names normalization subprocess

### Text cleaning and normalization

The package distinguishes between text cleaning and name normalization.
Text cleaning is the first data processing, prior to parse the names.

### Text cleaning

`clean_names()` applies conservative transformations before parsing:

- Standardizes Unicode whitespace, dashes and apostrophes.
- Removes parenthetical content, including nested parentheses.
- Collapses consecutive whitespace and trims leading and trailing
  spaces.
- Preserves accents, capitalization and meaningful punctuation.

This operation prepares the input for parsing without changing the
spelling of name components unnecessarily. It is performed internally by
`parse_names()`.

### Component normalization

After parsing, name components are normalized for comparison:

- Accents are transliterated to ASCII (`François` → `francois`).
- Characters are converted to lowercase.
- Apostrophe prefixes are standardized.
- Hyphens and punctuation are replaced with spaces.
- Consecutive whitespace is collapsed.

The original input and parsed components remain available separately.
Normalized fields are intended for comparison and matching, not display.

### Derived representations

Some fields are not simple normalized copies of parsed components. They
are derived specifically to support name comparison:

- Explicit initials preserve the initials supplied by the source.
- Derived initials are extracted from complete given names.
- Complete initials also expand hyphenated given names into their
  individual components.
- Compound given-name components are retained separately to support
  comparisons between complete names and abbreviated forms.

Keeping these representations separate allows the resolver to
distinguish information explicitly present in a bibliographic record
from information derived during parsing.
