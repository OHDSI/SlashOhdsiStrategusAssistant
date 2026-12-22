# Candidate CSVs are review aids, never approvals. The original candidate lanes
# are retained in the immutable state and checked when the edited CSV is read.
.studyAgentSlashCirceCsvSafe <- function(x) {
  x <- as.character(x %||% "")
  if (length(x) != 1L || is.na(x)) return("")
  if (grepl("^[=+@-]", x)) paste0("'", x) else x
}

.studyAgentSlashCirceCandidateFrame <- function(lanes) {
  if (!is.list(lanes) || length(lanes) != 2L) stop("Expected separate Drug and Condition candidate lanes.")
  rows <- list()
  for (index in seq_along(lanes)) {
    lane <- lanes[[index]]
    expected_domain <- c("Drug", "Condition")[[index]]
    if (!identical(lane$domain, expected_domain) || !is.list(lane$candidates)) stop("Candidate lane is invalid.")
    for (item in lane$candidates) {
      if (!is.list(item) || !identical(item$domainId, expected_domain) || is.null(item$conceptId)) stop("Candidate row is invalid.")
      rows[[length(rows) + 1L]] <- data.frame(
        set_id = as.character(index - 1L), set_name = .studyAgentSlashCirceCsvSafe(lane$concept_set_name),
        concept_id = as.character(item$conceptId), concept_name = .studyAgentSlashCirceCsvSafe(item$conceptName),
        domain = expected_domain, vocabulary = .studyAgentSlashCirceCsvSafe(item$vocabularyId),
        standard = .studyAgentSlashCirceCsvSafe(item$standardConcept),
        selected = "", excluded = "", descendants = "", mapped = "", stringsAsFactors = FALSE
      )
    }
  }
  if (!length(rows)) stop("No candidates were returned; revise the search before continuing.")
  do.call(rbind, rows)
}

.studyAgentSlashCirceReadPolicies <- function(path, lanes) {
  expected <- .studyAgentSlashCirceCandidateFrame(lanes)
  if (!file.exists(path)) stop("Candidate review CSV is missing.")
  rows <- utils::read.csv(path, colClasses = "character", na.strings = character(), check.names = FALSE)
  if (!identical(names(rows), names(expected)) || nrow(rows) != nrow(expected)) stop("Candidate CSV rows or columns were changed.")
  fixed <- c("set_id", "set_name", "concept_id", "concept_name", "domain", "vocabulary", "standard")
  if (!identical(rows[fixed], expected[fixed])) stop("Frozen candidate fields were changed; start a new review instead.")
  yes_no <- function(value, allow_blank = FALSE) {
    value <- tolower(trimws(value))
    if (allow_blank && !nzchar(value)) return(FALSE)
    if (!value %in% c("yes", "no")) stop("Use explicit yes or no for every selected concept policy.")
    identical(value, "yes")
  }
  sets <- lapply(seq_along(lanes), function(index) list(id = as.integer(index - 1L), name = lanes[[index]]$concept_set_name, items = list()))
  for (i in seq_len(nrow(rows))) {
    if (!yes_no(rows$selected[[i]], allow_blank = TRUE)) next
    set_index <- as.integer(rows$set_id[[i]]) + 1L
    id <- suppressWarnings(as.integer(rows$concept_id[[i]]))
    if (is.na(id) || id <= 0L) stop("Selected concept ID is not supported.")
    item <- list(concept_id = id, is_excluded = yes_no(rows$excluded[[i]]),
                 include_descendants = yes_no(rows$descendants[[i]]), include_mapped = yes_no(rows$mapped[[i]]))
    sets[[set_index]]$items[[length(sets[[set_index]]$items) + 1L]] <- item
  }
  if (any(vapply(sets, function(x) !length(x$items) || !any(vapply(x$items, function(item) !item$is_excluded, logical(1))), logical(1)))) {
    stop("Select at least one included concept in each lane.")
  }
  list(sets = sets)
}
