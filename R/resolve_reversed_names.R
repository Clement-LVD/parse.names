
# Add comparison forms for unambiguous two-token name-order inversions.
#
# The original forms are preserved. Inverted forms are appended and the
# original-to-form mapping is updated before unused forms are discarded.
.resolve_reversed_names <- function(forms, one_letter_particle_prefix = TRUE, resolve = FALSE) {
  n <- length(forms$last_core)
  candidate <- logical(n)

  if (n < 2L) {return(list(forms = forms, candidate = candidate))}

  blank <- function(x) is.na(x) | !nzchar(x)

  first <- vapply(forms$full, function(z) {
    if (length(z)) z[1L] else NA_character_
  }, character(1))

  last <- forms$last_core
  particle <- forms$particle

  has_particle <- !blank(particle)
  particle_ok <- !has_particle |
    (one_letter_particle_prefix & grepl("^[[:alpha:]]'$", particle))

  eligible <- forms$single &
    lengths(forms$full) == 1L &
    lengths(forms$derived) == 1L &
    !lengths(forms$explicit) &
    !forms$compound &
    is.na(forms$suffix) &
    !blank(first) & !blank(last) &
    !grepl("[[:space:]]", first) &
    !grepl("[[:space:]]", last) &
    particle_ok

  ids <- which(eligible & !has_particle)
  if (!length(ids)) {return(list(forms = forms, candidate = candidate))}

  # A comparison key is the normalized (given name, surname core) pair.
  key <- paste(first, last, sep = "\034")
  reverse <- paste(last, first, sep = "\034")

  candidate[which(eligible)] <- reverse[which(eligible)] %in% 
                                  key[which(eligible)]
  
  if (!resolve) {return(list(forms = forms, candidate = candidate))}
  # Only particle-free forms are twisted. A one-letter-particle form may
  # serve as the counterpart when that option is enabled.
  counterpart <- which(eligible)
  has_reverse <- reverse[ids] %in% key[counterpart]
  
  ids <- ids[has_reverse] 
  if (!length(ids)) return(list(forms = forms, candidate = candidate))

  # If both orientations have a particle-free form, twist only one side.
  # Otherwise, twist the particle-free side to match the particle-bearing one.
  particle_free_keys <- unique(key[ids])
  reverse_has_free <- reverse[ids] %in% particle_free_keys
  twist <- ids[!reverse_has_free | key[ids] > reverse[ids]]

  if (!length(twist)) return(list(forms = forms, candidate = candidate))

  # Build comparison-only forms with the given name and surname exchanged.
  # These forms have no particle, suffix, compound name or explicit initials.
  extra <- forms[setdiff(names(forms), "id")]

  extra$last_core <- first[twist]
  extra$full <- lapply(last[twist], identity)
  extra$reduced <- extra$full
  extra$derived <- lapply(last[twist], function(z) substr(z, 1L, 1L))
  extra$explicit <- rep(list(character()), length(twist))
  extra$particles <- rep(list(character()), length(twist))
  extra$head <- rep(list(character()), length(twist))
  extra$tail <- rep(list(character()), length(twist))
  extra$particle <- rep(NA_character_, length(twist))
  extra$particle_norm <- rep(NA_character_, length(twist))
  extra$suffix <- rep(NA_character_, length(twist))
  extra$compound <- rep(FALSE, length(twist))
  extra$single <- rep(TRUE, length(twist))
  extra$informative <- rep(TRUE, length(twist))

  # Keep a distinct sorting key; clustering uses the actual comparison fields.
  extra$key <- paste0(forms$key[twist], "\036reversed")

  old_n <- n
  for (nm in names(extra)) {
    forms[[nm]] <- c(forms[[nm]], extra[[nm]])
  }

  # Redirect every original name mapped to a twisted form.
  new_id <- old_n + seq_along(twist)
  forms$id[forms$id %in% twist] <-
    new_id[match(forms$id[forms$id %in% twist], twist)]

  # Drop unused source forms and restore the usual informativeness ordering.
  used <- unique(forms$id)
  n_tokens <- lengths(forms$full[used]) +
    lengths(forms$derived[used]) +
    lengths(forms$explicit[used])

  used <- used[order(
    -n_tokens,
    !lengths(forms$full[used]),
    forms$key[used],
    method = "radix"
  )]

  remap <- integer(length(forms$last_core))
  remap[used] <- seq_along(used)
  forms$id <- remap[forms$id]

  for (nm in setdiff(names(forms), "id")) {
    forms[[nm]] <- forms[[nm]][used]
  }

  list(
  forms = forms,
  candidate = candidate
)
}
