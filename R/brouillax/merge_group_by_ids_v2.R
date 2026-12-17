#' Merge author groups using identity evidence
#'
#' Merge existing author groups when they share an identical value in
#' one or more user-specified identity columns.
#'
#' The function performs a second grouping pass independently of name
#' resolution. Each distinct author ID is treated as an initial group.
#' Groups sharing a non-missing value in the same identity column are
#' merged, including transitively across different identity columns.
#'
#' Identity values are compared exactly, without normalization or
#' conversion. Factor columns are compared using their character
#' representations. Missing values and empty character strings
#' (including strings containing only whitespace) are ignored.
#'
#' When groups are merged, the ID of the first group encountered in
#' the input data is retained. The order and number of rows are
#' preserved, and all columns other than the author ID column remain
#' unchanged.
#'
#' @param x A data frame containing author occurrences. Each row
#'   represents an author occurrence and must have a non-missing
#'   author ID.
#' @param author_id_col Name of the column containing the current
#'   author group IDs. Must identify one atomic column.
#' @param proof_of_identity_cols Character vector giving the names of
#'   columns containing identity evidence. Values are compared only
#'   within the same column. If `NULL` or empty, no merging is
#'   performed and `x` is returned unchanged.
#'
#' @return The input data frame with updated author IDs. Existing
#'   groups connected by identity evidence receive the ID of the
#'   first group in their merged component.
#'
#' @examples
#' x <- data.frame(
#'   auth = c(10L, 20L, 30L, 40L),
#'   orcid = c("A", "A", NA, NA),
#'   openalex = c(NA, "W1", "W1", NA)
#' )
#'
#' merge_group_by_ids(
#'   x,
#'   author_id_col = "auth",
#'   proof_of_identity_cols = c("orcid", "openalex")
#' )
#'
#' @export
merge_group_by_ids <- function(
  x,
  author_id_col,
  proof_of_identity_cols = NULL
) {

  # Validate input.
  if (!is.data.frame(x) || anyDuplicated(names(x))) {
    stop("`x` must be a data frame with unique column names.",
         call. = FALSE)
  }

  if (!is.character(author_id_col) || length(author_id_col) != 1L ||
      is.na(author_id_col) || !nzchar(author_id_col) ||
      !author_id_col %in% names(x)) {
    stop("`author_id_col` must identify one column in `x`.",
         call. = FALSE)
  }

  if (!is.null(proof_of_identity_cols) &&
      !is.character(proof_of_identity_cols)) {
    stop("`proof_of_identity_cols` must be NULL or a character vector.",
         call. = FALSE)
  }

  # No second pass.
  if (is.null(proof_of_identity_cols) ||
      !length(proof_of_identity_cols)) {
    return(x)
  }

  if (anyNA(proof_of_identity_cols) ||
      any(!nzchar(proof_of_identity_cols)) ||
      anyDuplicated(proof_of_identity_cols) ||
      any(!proof_of_identity_cols %in% names(x))) {
    stop("`proof_of_identity_cols` must contain unique column names ",
         "present in `x`.", call. = FALSE)
  }

  if (author_id_col %in% proof_of_identity_cols) {
    stop("`author_id_col` cannot be used as identity evidence.",
         call. = FALSE)
  }

  # Existing author groups must have valid IDs.
  ids <- x[[author_id_col]]

  if (!is.atomic(ids) || !is.null(dim(ids))) {
    stop("The author ID column must be an atomic vector.",
         call. = FALSE)
  }

  id_check <- if (is.factor(ids)) as.character(ids) else ids

  if (anyNA(ids) ||
      (is.character(id_check) &&
       any(!nzchar(trimws(id_check))))) {
    stop("The author ID column must not contain missing or empty IDs.",
         call. = FALSE)
  }

  if (!length(ids)) {
    return(x)
  }

  # Map each occurrence to its existing author group.
  first_rows <- which(!duplicated(ids))
  row_node <- match(ids, ids[first_rows])
  n_nodes <- length(first_rows)

  if (n_nodes < 2L) {
    return(x)
  }

  # Union-Find structure.
  parent <- seq_len(n_nodes)
  size <- rep.int(1L, n_nodes)

  find_root <- function(i) {
    root <- i

    while (parent[root] != root) {
      root <- parent[root]
    }

    # Path compression.
    while (parent[i] != i) {
      next_i <- parent[i]
      parent[i] <<- root
      i <- next_i
    }

    root
  }

  union_root <- function(a, b) {
    ra <- find_root(a)
    rb <- find_root(b)

    if (ra == rb) {
      return(invisible(NULL))
    }

    # Union by size.
    if (size[ra] < size[rb]) {
      tmp <- ra
      ra <- rb
      rb <- tmp
    }

    parent[rb] <<- ra
    size[ra] <<- size[ra] + size[rb]

    invisible(NULL)
  }

  # Process each evidence column independently.
  for (col in proof_of_identity_cols) {

    values <- x[[col]]

    if (!is.atomic(values) || !is.null(dim(values))) {
      stop("Identity columns must contain atomic vectors: `",
           col, "`.", call. = FALSE)
    }

    if (is.factor(values)) {
      values <- as.character(values)
    }

    # Missing and empty values provide no evidence.
    valid <- !is.na(values)

    if (is.character(values)) {
      valid <- valid & nzchar(trimws(values))
    }

    rows <- which(valid)

    if (length(rows) < 2L) {
      next
    }

    # Map identical values to their first occurrence.
    key <- match(values[rows], values[rows])
    node <- row_node[rows]

    # Sort by evidence value, then author group.
    ord <- order(key, node, method = "radix")
    key <- key[ord]
    node <- node[ord]

    # Remove repeated (evidence value, author group) pairs.
    keep <- c(
      TRUE,
      key[-1L] != key[-length(key)] |
        node[-1L] != node[-length(node)]
    )

    key <- key[keep]
    node <- node[keep]

    # Identify groups of authors sharing the same evidence value.
    starts <- which(c(TRUE, key[-1L] != key[-length(key)]))
    ends <- c(starts[-1L] - 1L, length(key))

    # Connect all author groups within each evidence group.
    for (g in seq_along(starts)) {

      lo <- starts[g]
      hi <- ends[g]

      if (hi > lo) {
        ref <- node[lo]

        for (j in seq.int(lo + 1L, hi)) {
          union_root(ref, node[j])
        }
      }
    }
  }

  # Find final connected components.
  roots <- vapply(seq_len(n_nodes), find_root, integer(1))
  canonical <- match(roots, roots)

  # Keep the ID of the first existing group in each merged component.
  x[[author_id_col]] <- ids[
    first_rows[canonical[row_node]]
  ]

  x
}