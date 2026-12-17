# Build the distinct parsed forms, sorted by decreasing informativeness.
# Because of this order, no further sorting is needed during clustering.
.prepare_forms_resolve <- function(parsed) {
  blank_to_na <- function(z) {
    z <- as.character(z)
    z[!nzchar(z)] <- NA_character_
    z
  }
  split_tokens <- function(z) {
    lapply(strsplit(as.character(z), " ", fixed = TRUE), function(t) t[!is.na(t)])
  }
  # Normalized tokens of each name, keeping one vector per given name.
  normalize_groups <- function(x) {
    raw <- unique(unlist(x))
    norm <- split_tokens(.normalize_name(raw))
    lapply(x, function(groups) Filter(length, lapply(groups, function(g) {
      unlist(norm[match(g, raw)])
    })))
  }
  flatten <- function(x) lapply(x, function(g) as.character(unlist(g)))
  initial <- function(x) substr(x, 1L, 1L)
  # Length-prefixed keys: they deduplicate forms AND break clustering ties,
  # so changing their format can change the resulting groups.
  key_of <- function(x) {
    if (!length(x)) return("0")
    paste0(length(x), ":", paste(x, collapse = "\035"))
  }
  group_keys <- function(g) vapply(g, key_of, character(1))
  nested_keys <- function(x) vapply(x, function(g) {
    if (length(g)) paste(group_keys(g), collapse = "\034") else "0"
  }, character(1))

  raw <- parsed$first_names_components
  full <- normalize_groups(raw)
  compound <- parsed$compound_names_norm

  f <- list(
    last_core = blank_to_na(parsed$last_core_norm),
    suffix = blank_to_na(tolower(parsed$suffix)),
    particle = blank_to_na(parsed$particle),
    particle_norm = blank_to_na(parsed$particle_norm),
    full = flatten(full),
    # Full names with each compound reduced to its first component.
    reduced = flatten(normalize_groups(lapply(raw, lapply, `[`, 1L))),
    compound = lengths(compound) > 0L,
    # Optional initial pairs (head, tail) of compound names.
    head = flatten(lapply(compound, lapply, function(g) {
      rep(initial(g[1L]), length(g) - 1L)
    })),
    tail = flatten(lapply(compound, lapply, function(g) initial(g[-1L]))),
    derived = split_tokens(parsed$first_initials_derived_norm),
    explicit = split_tokens(parsed$first_initials_explicit_norm),
    particles = split_tokens(parsed$particle_initials_norm),
    single = lengths(full) == 1L
  )
  n_tokens <- lengths(f$full) + lengths(f$derived) + lengths(f$explicit)
  f$informative <- n_tokens > 0L

  scalar <- function(z) ifelse(is.na(z), "<NA>", paste0(nchar(z), ":", z))
  head_key <- paste(scalar(f$last_core), scalar(f$suffix), sep = "\036")
  detail <- paste(
    scalar(f$particle_norm), scalar(f$particle),
    nested_keys(full), nested_keys(compound),
    group_keys(f$derived), group_keys(f$explicit), group_keys(f$particles),
    sep = "\036"
  )
  f$key <- paste(head_key,
    ifelse(f$informative, detail, "surname_only"), sep = "\036")

  first <- which(!duplicated(f$key))
  first <- first[order(-n_tokens[first], !lengths(f$full)[first],
                       f$key[first], method = "radix")]
  id <- match(f$key, f$key[first])
  c(list(id = id), lapply(f, `[`, first))
}
