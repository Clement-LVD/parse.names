
# Synthetic benchmark data generator (base R only)

.alpha_id <- function(x) {
  letters <- letters
  vapply(x, function(i) {
    out <- character()
    while (i > 0L) {
      r <- (i - 1L) %% 26L + 1L
      out <- c(letters[r], out)
      i <- (i - 1L) %/% 26L
    }
    paste0(out, collapse = "")
  }, character(1))
}

make_benchmark_data <- function(
  n,
  n_surnames = 1000L,
  forms_per_surname = 50L,
  reverse_share = 0.10,
  seed = 42L
) {
  set.seed(seed)

  n_forms <- as.double(n_surnames) * forms_per_surname

  if (n_forms > .Machine$integer.max) {
    stop("Too many distinct forms.")
  }

  first_names <- paste0("Given", .alpha_id(seq_len(n_forms)))

  surnames <- paste0(
    "Surname",
    .alpha_id(seq_len(n_surnames))
  )

  form_surname <- rep(
    seq_len(n_surnames),
    each = forms_per_surname
  )

  form_names <- paste(
    first_names,
    surnames[form_surname]
  )

  # Sample occurrences from the synthetic population.
  id <- sample.int(length(form_names), n, replace = TRUE)

  author_name <- form_names[id]

  # Add surname-first variants without changing identity.
  reverse <- runif(n) < reverse_share

  author_name[reverse] <- paste0(
    surnames[form_surname[id[reverse]]],
    ", ",
    first_names[id[reverse]]
  )

  data.frame(
    author_name = author_name,
    stringsAsFactors = FALSE
  )
}


# benchmark complet
#library(parse.names)

benchmark_resolver <- function(
  n,
  n_surnames,
  forms_per_surname,
  seed = 42L
) {
  x <- make_benchmark_data(
    n = n,
    n_surnames = n_surnames,
    forms_per_surname = forms_per_surname,
    seed = seed
  )

  gc()

  # Parsing only
  t_parse <- system.time({
    parsed <- parse_names(x$author_name)
  })

  rm(parsed)
  gc()

  # Full resolution
  t_resolve <- system.time({
    resolved <- resolve_homonyms(
      x,
      name_col = "author_name",
      year_col = NULL,
      one_letter_particle_prefix = TRUE,
      progress = T
    )
  })

  group_sizes <- tabulate(
    resolved$author_name_group
  )

  data.frame(
    n = n,
    n_surnames = n_surnames,
    forms_per_surname = forms_per_surname,
    theoretical_forms = n_surnames * forms_per_surname,
    unique_raw_names = length(unique(x$author_name)),
    parsing_seconds = t_parse[["elapsed"]],
    resolving_seconds = t_resolve[["elapsed"]],
    total_seconds = t_parse[["elapsed"]] +
      t_resolve[["elapsed"]],
    n_groups = length(group_sizes),
    singleton_groups = sum(group_sizes == 1L),
    multirow_groups = sum(group_sizes > 1L),
    median_group_size = median(group_sizes),
    max_group_size = max(group_sizes)
  )
}

#volume

sizes <- c(
  100000L,
  300000L,
  500000L,
  1000000L,
  2000000L,
  3000000L
)

scaling <- do.call(rbind, lapply(seq_along(sizes), function(i) {
  benchmark_resolver(
    n = sizes[i],
    n_surnames = 1000L,
    forms_per_surname = 50L,
    seed = 42L
  )
}))

print(scaling, row.names = FALSE)

# perf clustering

block_sizes <- c(10L, 25L, 50L, 100L, 200L, 400L)

complexity <- do.call(rbind, lapply(seq_along(block_sizes), function(i) {
  k <- block_sizes[i]

  benchmark_resolver(
    n = 1000000L,
    n_surnames = 10000L %/% k,
    forms_per_surname = k,
    seed = 42L
  )
}))

print(complexity, row.names = FALSE)
