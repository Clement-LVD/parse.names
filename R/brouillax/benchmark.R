
# Benchmark: parsing and homonym resolution at scale

library(parse.names)

set.seed(42)

n <- 300000L

first_names <- c(
  "John", "Jean", "James", "Marie", "Anna",
  "Peter", "Paul", "Jean-Pierre", "Jean-François",
  "J", "J.", "J-F", "J. F.", "M"
)

surnames <- c(
  "Smith", "Johnson", "Brown", "Williams", "Jones",
  "O'Hara", "Ohara", "Hara",
  "Del Angelo", "D'angelo", "Dangelo",
  "Van der Berg", "Martin", "Dubois"
)

# Generate a reproducible dataset.
x <- data.frame(
  author_name = paste(
    sample(first_names, n, replace = TRUE),
    sample(surnames, n, replace = TRUE)
  ),
  stringsAsFactors = FALSE
)

# Add a small proportion of surname-first forms.
idx <- sample.int(n, n %/% 10L)
parts <- strsplit(x$author_name[idx], " ", fixed = TRUE)

x$author_name[idx] <- vapply(
  parts,
  function(z) paste0(z[length(z)], ", ", paste(z[-length(z)], collapse = " ")),
  character(1)
)

# 1. Parsing only
gc()
t_parse <- system.time({
  parsed <- parse_names(x$author_name)
})

# 2. Homonym resolution (includes parsing internally)
gc()
t_resolve <- system.time({
  resolved <- resolve_homonyms(progress = T,
    x,
    name_col = "author_name",
    year_col = NULL,
    one_letter_particle_prefix = TRUE
  )
})

# 3. Total elapsed time
cat("\n--- Results ---\n")
cat("Number of names:", n, "\n")
cat("Parsing:", t_parse[["elapsed"]], "seconds\n")
cat("Resolution (including parsing):", t_resolve[["elapsed"]], "seconds\n")
cat("Unique parsed forms:", nrow(parsed), "\n")
cat("Resolved groups:", length(unique(resolved$author_name_group)), "\n")

# 4. Scaling benchmark
sizes <- c(10000L, 50000L, 100000L, 200000L, 300000L)

scaling <- do.call(rbind, lapply(sizes, function(size) {
  gc()

  elapsed <- system.time(
    resolve_homonyms(progress = TRUE,
      x[seq_len(size), , drop = FALSE],
      name_col = "author_name",
      year_col = NULL,
      one_letter_particle_prefix = TRUE
    )
  )[["elapsed"]]

  data.frame(
    n = size,
    elapsed_seconds = elapsed,
    seconds_per_100k = elapsed / size * 100000
  )
}))

print(scaling, row.names = FALSE)
