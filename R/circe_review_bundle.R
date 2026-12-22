# The bundle is retained as original UTF-8 JSON bytes. Parsing is used only to
# check its envelope; it is never serialized again when saving or loading.
.studyAgentSlashCirceCheckBundle <- function(bytes) {
  if (!is.raw(bytes) || !length(bytes) || length(bytes) > 3100000L) {
    stop("Circe review bundle must be nonempty JSON bytes within the request size limit.")
  }
  text <- tryCatch(rawToChar(bytes), error = function(e) NA_character_)
  if (is.na(text) || !jsonlite::validate(text)) stop("Circe review bundle is not valid JSON.")
  bundle <- tryCatch(jsonlite::fromJSON(text, simplifyVector = FALSE), error = function(e) NULL)
  if (!is.list(bundle) || is.null(names(bundle)) ||
      !identical(bundle$contract_version, "circe-review-1") ||
      !identical(bundle$action, "assess_review") ||
      !is.list(bundle$snapshot) || is.null(names(bundle$snapshot)) ||
      !identical(bundle$snapshot$contract_version, "circe-review-1") ||
      !identical(bundle$snapshot$canonicalization_version, "study-agent-json-1") ||
      !all(vapply(bundle$snapshot[c("scope", "concept_policies", "circe_expression")],
                  function(x) is.list(x) && !is.null(names(x)), logical(1))) ||
      !is.list(bundle$attestations) || !is.null(names(bundle$attestations))) {
    stop("Unsupported or incomplete Circe review bundle envelope.")
  }
  invisible(TRUE)
}

.studyAgentSlashCirceSaveBundle <- function(directory, bytes) {
  .studyAgentSlashCirceCheckBundle(bytes)
  if (!is.character(directory) || length(directory) != 1L || is.na(directory) || !nzchar(directory)) {
    stop("Provide a new review bundle directory.")
  }
  # A fresh directory reserves a unique revision and prevents replacing a
  # previously reviewed artifact, including if another process races us.
  if (!dir.create(directory, recursive = FALSE, showWarnings = FALSE, mode = "0700")) {
    stop("Cannot create a new review bundle directory; it may already exist.")
  }
  path <- file.path(directory, "review-request.json")
  con <- file(path, open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(bytes, con)
  invisible(path)
}

.studyAgentSlashCirceReadBundle <- function(directory) {
  path <- file.path(directory, "review-request.json")
  size <- file.info(path)$size
  if (length(size) != 1L || is.na(size) || size < 1L || size > 3100000L) {
    stop("Circe review bundle is missing or exceeds the request size limit.")
  }
  bytes <- readBin(path, what = "raw", n = size)
  if (length(bytes) != size) stop("Circe review bundle could not be read completely.")
  .studyAgentSlashCirceCheckBundle(bytes)
  bytes
}

# Each checkpoint is a fresh directory: a failed write cannot replace a prior
# reviewed decision. A malformed latest checkpoint stops resume instead of
# silently falling back to older decisions.
.studyAgentSlashCirceSaveCheckpoint <- function(root, state) {
  dir.create(root, recursive = TRUE, showWarnings = FALSE, mode = "0700")
  for (index in seq_len(100000L)) {
    revision <- file.path(root, sprintf("revision-%06d", index))
    if (dir.create(revision, showWarnings = FALSE, mode = "0700")) {
      path <- file.path(revision, "state.json")
      jsonlite::write_json(state, path, auto_unbox = TRUE, pretty = TRUE, digits = 22, null = "null")
      return(path)
    }
  }
  stop("Could not reserve a new Circe review checkpoint.")
}

.studyAgentSlashCirceLoadCheckpoint <- function(root) {
  if (!dir.exists(root)) return(NULL)
  dirs <- sort(list.dirs(root, recursive = FALSE, full.names = TRUE))
  dirs <- dirs[grepl("^revision-[0-9]{6}$", basename(dirs))]
  if (!length(dirs)) return(NULL)
  path <- file.path(utils::tail(dirs, 1L), "state.json")
  state <- tryCatch(jsonlite::read_json(path, simplifyVector = FALSE), error = function(e) NULL)
  if (!is.list(state) || !identical(state$schema_version, "circe-shell-1") || is.null(state$stage)) {
    stop("Latest Circe review checkpoint is invalid; preserve it and inspect it before resuming.")
  }
  attr(state, "checkpoint_path") <- path
  state
}

.studyAgentSlashCirceRequirements <- function(scope) {
  values <- list(
    drug_index = list(domain = "Drug", set_id = 0L, term = scope$drug_term),
    age = list(operator = "gte", years = scope$age_gte_years, basis = scope$age_basis),
    drug_free_lookback = list(days = scope$drug_free_days, rule = scope$drug_free_rule, end_day = -1L),
    supporting_condition = list(set_id = 1L, term = scope$condition_term, start_days = scope$condition_start_days,
                                end_days = scope$condition_end_days, placement = scope$condition_placement),
    prior_observation = list(days = scope$prior_observation_days),
    event_order = list(value = scope$event_order),
    fixed_exit = list(index = "startDate", offset_days = scope$exit_offset_days),
    era = list(pad_days = scope$era_pad_days)
  )
  unname(lapply(names(values), function(kind) list(
    id = kind, kind = kind, text = paste("User-declared", gsub("_", " ", kind)),
    parameters = values[[kind]], source = "user"
  )))
}

.studyAgentSlashCirceExplainScope <- function(scope) {
  sprintf(paste0(
    "Index: first qualifying %s Drug event. Prior continuous observation: %s days.\n",
    "Drug-free rule: no %s exposure starting before index and ending on or after index minus %s days, including records outside observation.\n",
    "Supporting Condition: %s starts between index %s and %s days, within observation, to qualify the entry event.\n",
    "Minimum age: %s by event year minus birth year, not exact birthday age.\n",
    "Exit: index start plus %s days; era padding: %s days."
  ), scope$drug_term, scope$prior_observation_days, scope$drug_term, scope$drug_free_days,
     scope$condition_term, scope$condition_start_days, scope$condition_end_days,
     scope$age_gte_years, scope$exit_offset_days, scope$era_pad_days)
}
