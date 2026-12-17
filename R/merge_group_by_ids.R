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
  if (!is.data.frame(x) || anyDuplicated(names(x))) {
    stop("`x` must be a data frame with unique column names.", call. = FALSE)
  }
  .check_cols(x, author_id_col, "author_id_col", one = TRUE)
  if (!is.null(proof_of_identity_cols) && !is.character(proof_of_identity_cols)) {
    stop("`proof_of_identity_cols` must be NULL or a character vector.",
         call. = FALSE)
  }
  if (!length(proof_of_identity_cols)) return(x)
  .check_cols(x, proof_of_identity_cols, "proof_of_identity_cols")
  if (author_id_col %in% proof_of_identity_cols) {
    stop("`author_id_col` cannot be used as identity evidence.", call. = FALSE)
  }

  atomic <- function(v) is.atomic(v) && is.null(dim(v))
  ids <- x[[author_id_col]]
  if (!atomic(ids)) {
    stop("The author ID column must be an atomic vector.", call. = FALSE)
  }
  if (anyNA(ids) || ((is.character(ids) || is.factor(ids)) &&
                     any(!nzchar(trimws(as.character(ids)))))) {
    stop("The author ID column must not contain missing or empty IDs.",
         call. = FALSE)
  }

  # Rows sharing a key belong together: the current ID, or any evidence value.
  evidence <- lapply(proof_of_identity_cols, function(col) {
    v <- x[[col]]
    if (!atomic(v)) {
      stop("Identity columns must contain atomic vectors: `", col, "`.",
           call. = FALSE)
    }
    if (is.factor(v)) v <- as.character(v)
    if (is.character(v)) v[!nzchar(trimws(v))] <- NA
    v
  })
  keys <- c(list(ids), evidence)

  # Union-find on rows; the root of a component is its smallest row number.
  parent <- seq_along(ids)
  root <- function(i) {
    while (parent[i] != i) {
      parent[i] <<- parent[parent[i]]  # path halving
      i <- parent[i]
    }
    i
  }
  for (key in keys) {
    first <- match(key, key)
    for (i in which(!is.na(key) & first != seq_along(key))) {
      a <- root(i)
      b <- root(first[i])
      if (a != b) parent[max(a, b)] <- min(a, b)
    }
  }
  label <- vapply(seq_along(ids), root, integer(1))

  # Each component keeps the ID of its first row.
  x[[author_id_col]] <- ids[label]
  x
}
