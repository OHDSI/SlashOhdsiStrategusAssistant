`%||%` <- function(x, y) if (is.null(x)) y else x

.studyAgentSlashImportedSourceIdPattern <- function() {
  "^(db:[A-Za-z][A-Za-z0-9_]*:[0-9]+|file:[0-9]+:[A-Za-z0-9_.-]+|dir:[0-9]+:[A-Za-z0-9_.-]+|pl:[0-9]+|acp:[0-9]+)$"
}

.studyAgentSlashPhenotypeDefinitionPath <- function(phenotype_id, imported_def_dir = NULL) {
  phenotype_id <- as.character(phenotype_id %||% "")
  if (grepl(.studyAgentSlashImportedSourceIdPattern(), phenotype_id)) {
    return(.studyAgentSlashImportedCohortDefinitionPath(phenotype_id, imported_def_dir))
  }
  alias_conflict <- .studyAgentSlashImportedCohortAliasConflictPath(phenotype_id, imported_def_dir)
  if (file.exists(alias_conflict)) {
    stop(sprintf("Cohort ID %s is ambiguous across acquired providers; use its namespaced source ID.", phenotype_id))
  }
  .studyAgentSlashImportedCohortAliasPath(phenotype_id, imported_def_dir)
}

.studyAgentSlashStopIfUnsupportedSelected <- function(phenotype_ids, role_label) {
  supported <- grepl("^(ohdsi|pl|acp):[0-9]+$", phenotype_ids %||% character(0)) |
    grepl(.studyAgentSlashImportedSourceIdPattern(), phenotype_ids %||% character(0))
  unsupported <- phenotype_ids[!supported]
  if (length(unsupported) > 0) {
    stop(
      sprintf(
        paste0(
          "Selected %s cohort source ids include unsupported values (%s). ",
          "Supported ids are OHDSI phenotype ids, imported database cohort ids, and imported local cohort JSON ids."
        ),
        role_label,
        paste(unique(unsupported), collapse = ", ")
      )
    )
  }
}

.studyAgentSlashDefaultCohortIdFromSource <- function(source_id) {
  source_id <- trimws(as.character(source_id %||% ""))
  if (!nzchar(source_id)) return(NA_integer_)
  if (grepl("^(ohdsi|pl|acp):[0-9]+$", source_id)) {
    return(suppressWarnings(as.integer(sub("^(ohdsi|pl|acp):", "", source_id))))
  }
  if (grepl("^db:[A-Za-z][A-Za-z0-9_]*:[0-9]+$", source_id)) {
    return(suppressWarnings(as.integer(sub("^db:[A-Za-z][A-Za-z0-9_]*:([0-9]+)$", "\\1", source_id))))
  }
  if (grepl("^(file|dir):[0-9]+:[A-Za-z0-9_.-]+$", source_id)) {
    return(suppressWarnings(as.integer(sub("^(file|dir):([0-9]+):[A-Za-z0-9_.-]+$", "\\2", source_id))))
  }
  suppressWarnings(as.integer(source_id))
}

.studyAgentSlashDefaultCohortIdsFromSources <- function(source_ids, role_label = "selected") {
  source_ids <- as.character(source_ids %||% character(0))
  if (length(source_ids) == 0) return(integer(0))
  derived <- vapply(source_ids, .studyAgentSlashDefaultCohortIdFromSource, integer(1))
  if (any(is.na(derived))) {
    bad <- source_ids[is.na(derived)]
    stop(sprintf(
      "Could not derive numeric cohort IDs for %s phenotype(s): %s",
      role_label,
      paste(unique(bad), collapse = ", ")
    ))
  }
  as.integer(derived)
}

.studyAgentSlashCopyCohortJsonMulti <- function(source_id, dest_id, dest_dirs, imported_def_dir = NULL, ensure_dir) {
  src <- .studyAgentSlashPhenotypeDefinitionPath(source_id, imported_def_dir = imported_def_dir)
  if (!file.exists(src)) stop(sprintf("Cohort JSON not found: %s", src))
  dests <- character(0)
  for (dest_dir in dest_dirs) {
    ensure_dir(dest_dir)
    dest <- file.path(dest_dir, sprintf("%s.json", dest_id))
    file.copy(src, dest, overwrite = TRUE)
    dests <- c(dests, dest)
  }
  dests
}

.studyAgentSlashSelectionRecordFromRecommendation <- function(rec) {
  list(
    source_type = "index",
    source_id = as.character(rec$phenotype_id %||% ""),
    source_schema = NA_character_,
    cohort_definition_id = .studyAgentSlashDefaultCohortIdFromSource(rec$phenotype_id %||% NULL),
    cohort_name = as.character(rec$phenotype_name %||% ""),
    logic_description = rec$justification %||% NA_character_
  )
}

.studyAgentSlashSelectionRecordFromImport <- function(imported) {
  imported$metadata
}

.studyAgentSlashSeedDbDetailsTemplate <- function(path, write_json) {
  if (!file.exists(path)) {
    write_json(list(
      dbms = "postgresql",
      authType = "username_password",
      DB_SERVER = "",
      DB_PORT = "5432",
      DB_USER = "",
      DB_PASS = "",
      DB_DRIVER_PATH = "",
      DATABASECONNECTOR_JAR_FOLDER = "",
      extraSettings = "sslmode=disable"
    ), path)
  }
  invisible(path)
}

.studyAgentSlashSeedRuntimeTemplates <- function(base_dir, write_json) {
  db_details_path <- file.path(base_dir, "strategus-db-details.json")
  cohort_source_db_details_path <- file.path(base_dir, "strategus-cohort-source-db-details.json")
  execution_settings_path <- file.path(base_dir, "strategus-execution-settings.json")

  .studyAgentSlashSeedDbDetailsTemplate(db_details_path, write_json = write_json)
  .studyAgentSlashSeedDbDetailsTemplate(cohort_source_db_details_path, write_json = write_json)

  if (!file.exists(execution_settings_path)) {
    write_json(list(
      cdmDatabaseSchema = "",
      workDatabaseSchema = "",
      resultsDatabaseSchema = "",
      vocabularyDatabaseSchema = "",
      cohortTable = "cohort",
      workFolder = file.path(base_dir, "work"),
      resultsFolder = file.path(base_dir, "results"),
      cohortIdFieldName = "cohort_definition_id",
      maxCores = 4,
      incremental = FALSE
    ), execution_settings_path)
  }

  list(
    db_details_path = db_details_path,
    cohort_source_db_details_path = cohort_source_db_details_path,
    execution_settings_path = execution_settings_path
  )
}

.studyAgentSlashCohortSourceDbDetailsNeedConfiguration <- function(path, readStrategusDbDetails) {
  db_config <- tryCatch(readStrategusDbDetails(path), error = function(e) NULL)
  if (is.null(db_config)) return(TRUE)
  auth_type <- tolower(trimws(as.character(
    db_config$authType %||%
      db_config$authenticationType %||%
      if (isTRUE(db_config$useWindowsAuth %||% FALSE)) "windows" else "username_password"
  )))
  if (!nzchar(auth_type)) auth_type <- "username_password"
  server <- trimws(as.character(db_config$DB_SERVER %||% db_config$server %||% ""))
  if (!nzchar(server)) return(TRUE)
  if (auth_type %in% c("windows", "integrated", "integrated_windows")) return(FALSE)
  user <- trimws(as.character(db_config$DB_USER %||% db_config$user %||% ""))
  raw_password <- db_config$DB_PASS %||% db_config$password
  is.null(raw_password) || !nzchar(user)
}

.studyAgentSlashChooseSelectionSourceMode <- function(role_label, allow_index = TRUE, interactive = TRUE, readline_with_navigation, is_back_signal, resume_pending = FALSE) {
  if (!isTRUE(interactive)) {
    if (isTRUE(allow_index)) return("index")
    stop("Non-interactive direct cohort acquisition requires explicit source handling and is not implemented for this shell.")
  }
  repeat {
    prompt <- if (isTRUE(allow_index)) {
      paste0(
        sprintf("Source for %s cohort\n", role_label),
        "  Options:\n",
        "    `ai`       Agentic phenotype search (default)\n",
        "    `create`   Create a new definition\n",
        if (isTRUE(resume_pending)) "    `resume`   Continue the saved Atlas review (*recommended*)\n" else "",
        "    `pl`       Browse the Phenotype Library\n",
        "    `file`     Import a cohort-definition JSON file\n",
        "    `dir`      Import cohort-definition JSON files from a folder\n",
        "    `db`       Use an existing database cohort\n",
        "    `/ohdsi`   Ask a question about this step"
      )
    } else {
      paste0(
        sprintf("Source for %s cohort\n", role_label),
        "  Options:\n",
        "    `pl`       Browse the Phenotype Library\n",
        "    `file`     Import a cohort-definition JSON file\n",
        "    `dir`      Import cohort-definition JSON files from a folder\n",
        "    `db`       Use an existing database cohort"
      )
    }
    entered <- trimws(readline_with_navigation(prompt))
    if (is_back_signal(entered)) return(entered)
    lowered <- tolower(entered)
    if (isTRUE(allow_index) && isTRUE(resume_pending) && lowered %in% c("resume", "continue")) return("resume")
    if (isTRUE(allow_index) && lowered %in% c("create", "new", "make", "computable")) return("create")
    if (isTRUE(allow_index) && (!nzchar(lowered) || lowered %in% c("ai", "index", "search", "s", "recommend", "agentic"))) return("index")
    if (lowered %in% c("db", "database", "existing")) return("database")
    if (lowered %in% c("pl", "phenotypelibrary", "phenotype_library", "library")) return("phenotype_library")
    if (lowered %in% c("file", "json", "local")) return("file")
    if (lowered %in% c("dir", "directory", "folder")) return("directory")
    cat(if (isTRUE(allow_index)) "Choose `ai`, `create`, `pl`, `file`, `dir`, or `db`; press Enter for agentic search.\n" else "Choose `pl`, `file`, `dir`, or `db`.\n")
  }
}

.studyAgentSlashAdviceNextPrompt <- function(role_label) {
  paste0(
    "Next step\n  Options:\n",
    "    `rewrite`  Revise the ", role_label, " cohort statement\n",
    "    `source`   Return to the cohort-source menu\n",
    "    `/ohdsi`   Ask a question about this step\n",
    "    `/back`    Return to the prior step"
  )
}


.studyAgentSlashChoosePhenotypeRecommendationIndices <- function(recommendations,
                                                                  role_label,
                                                                  allow_multiple = FALSE,
                                                                  readline_with_navigation,
                                                                  is_back_signal) {
  if (length(recommendations) == 0L) return(integer(0))
  selected <- integer(0)
  role_text <- tolower(trimws(as.character(role_label %||% "cohort")))
  recommendation_value <- function(rec, names) {
    for (name in names) {
      value <- rec[[name]] %||% NULL
      value <- trimws(as.character(value %||% ""))
      if (nzchar(value)) return(value)
    }
    ""
  }
  repeat {
    prompt <- sprintf(
      "Enter a number to see more details about a candidate listed above, or 0 if none look relevant for the %s: ",
      role_text
    )
    entered <- trimws(as.character(readline_with_navigation(prompt) %||% ""))
    if (is_back_signal(entered)) return(entered)
    index <- suppressWarnings(as.integer(entered))
    if (is.na(index) || index < 0L || index > length(recommendations)) {
      cat(sprintf("Enter a number from 0 to %s.\\n", length(recommendations)))
      next
    }
    if (index == 0L) return(selected)
    rec <- recommendations[[index]]
    cat("\nCandidate details\n")
    cat(sprintf("  Name: %s\n", recommendation_value(rec, c("phenotype_name", "title", "name"))))
    cat(sprintf("  ID: %s\n", recommendation_value(rec, c("phenotype_id", "id", "identifier"))))
    status <- recommendation_value(rec, c("computability_status", "execution_status"))
    if (nzchar(status)) cat(sprintf("  Computability: %s\n", status))
    rationale <- recommendation_value(rec, c("justification", "rationale", "description", "summary"))
    if (nzchar(rationale)) cat(sprintf("  Why it was suggested: %s\n", rationale))
    source <- recommendation_value(rec, c("source", "source_name", "library"))
    if (nzchar(source)) cat(sprintf("  Source: %s\n", source))
    accepted <- tolower(trimws(as.character(readline_with_navigation("Accept this candidate? [y/N] ") %||% "")))
    if (is_back_signal(accepted)) return(accepted)
    if (accepted %in% c("y", "yes")) {
      selected <- unique(c(selected, index))
      if (!isTRUE(allow_multiple)) return(selected)
      more <- tolower(trimws(as.character(readline_with_navigation("Review another candidate? [y/N] ") %||% "")))
      if (is_back_signal(more)) return(more)
      if (!(more %in% c("y", "yes"))) return(selected)
    }
  }
}

.studyAgentSlashPrintCohortRoleSummary <- function(active_role, role_statements) {
  statements <- role_statements %||% list()
  statements <- lapply(statements, function(value) {
    values <- trimws(as.character(value %||% ""))
    values[nzchar(values)]
  })
  statements <- statements[lengths(statements) > 0]
  if (length(statements) == 0) return(invisible(NULL))
  cat("\nStudy plan\n")
  for (role in names(statements)) {
    values <- statements[[role]]
    label <- tools::toTitleCase(gsub("_", " ", role))
    if (identical(role, "outcome") && length(values) > 1) {
      for (i in seq_along(values)) cat(sprintf("  Outcome %s: %s\n", i, values[[i]]))
    } else {
      for (value in values) cat(sprintf("  %s: %s\n", label, value))
    }
  }
  cat(sprintf("Now selecting the %s cohort.\n", active_role))
  invisible(NULL)
}

.studyAgentSlashPromptDatabaseCohortImports <- function(role_label,
                                                        allow_multiple = FALSE,
                                                        base_dir,
                                                        imported_definition_dir,
                                                        interactive = TRUE,
                                                        readline_with_navigation,
                                                        readline_with_dialogue,
                                                        is_back_signal,
                                                        write_json,
                                                        readStrategusDbDetails,
                                                        normalizeStrategusDbConfig,
                                                        createStrategusConnectionDetails) {
  db_details_path <- file.path(base_dir, "strategus-cohort-source-db-details.json")
  .studyAgentSlashSeedDbDetailsTemplate(db_details_path, write_json = write_json)
  if (isTRUE(.studyAgentSlashCohortSourceDbDetailsNeedConfiguration(db_details_path, readStrategusDbDetails = readStrategusDbDetails))) {
    cat(sprintf(
      "Database cohort import requires a populated %s. Fill in the cohort-source DB connection details there and then retry the db import option.\n",
      db_details_path
    ))
    return(NULL)
  }
  repeat {
    if (isTRUE(.studyAgentSlashCohortSourceDbDetailsNeedConfiguration(db_details_path, readStrategusDbDetails = readStrategusDbDetails))) {
      cat(sprintf(
        "Database cohort import requires a populated %s. Fill in the cohort-source DB connection details there and then retry the db import option.\n",
        db_details_path
      ))
      return(NULL)
    }
    normalized_db_config <- tryCatch(
      normalizeStrategusDbConfig(path = db_details_path),
      error = function(e) e
    )
    if (inherits(normalized_db_config, "error")) {
      cat(sprintf(
        "Cannot use database cohort import until %s is populated: %s\n",
        db_details_path,
        conditionMessage(normalized_db_config)
      ))
      return(NULL)
    }
    cat(sprintf(
      "Using %s connection details: server=%s, port=%s, authType=%s\n",
      as.character(normalized_db_config$dbms %||% "database"),
      as.character(normalized_db_config$server %||% ""),
      as.character(normalized_db_config$port %||% ""),
      as.character(normalized_db_config$authType %||% "")
    ))
    connectionDetails <- tryCatch(
      createStrategusConnectionDetails(path = db_details_path, dbDetails = normalized_db_config$dbConfig),
      error = function(e) e
    )
    if (inherits(connectionDetails, "error")) {
      cat(sprintf(
        "Cannot use database cohort import until %s is populated: %s\n",
        db_details_path,
        conditionMessage(connectionDetails)
      ))
      return(NULL)
    }
    schema_value <- readline_with_navigation(sprintf(
      "Schema containing cohort_definition and cohort_definition_details for the %s cohort: ",
      role_label
    ))
    if (is_back_signal(schema_value)) return(schema_value)
    schema_value <- trimws(as.character(schema_value %||% ""))
    if (!nzchar(schema_value)) {
      cat("Enter a schema name.\n")
      next
    }
    search_term <- trimws(readline_with_dialogue(sprintf(
      "Optional %s cohort name search term [Enter=list candidates]: ",
      role_label
    )))
    candidates <- tryCatch(
      .studyAgentSlashListDatabaseCohortDefinitions(
        connectionDetails = connectionDetails,
        cohort_database_schema = schema_value,
        search_term = search_term,
        sort_by = "id"
      ),
      error = function(e) e
    )
    if (inherits(candidates, "error")) {
      cat(sprintf("Database cohort lookup failed: %s\n", conditionMessage(candidates)))
      next
    }
    if (nrow(candidates) == 0) {
      cat("No matching cohort definitions were found. Try a different schema or search term.\n")
      next
    }
    preview <- data.frame(
      cohort_definition_id = candidates$cohort_definition_id,
      cohort_name = candidates$cohort_name,
      stringsAsFactors = FALSE
    )
    preview <- preview[order(preview$cohort_definition_id, preview$cohort_name), , drop = FALSE]
    rownames(preview) <- as.character(preview$cohort_definition_id)
    cat(sprintf("\nAvailable %s cohort definitions from %s\n", role_label, schema_value))
    print(preview, row.names = TRUE)
    labels <- sprintf("[%s] %s", preview$cohort_definition_id, preview$cohort_name)
    selected_ids <- integer(0)
    invalid <- character(0)
    if (isTRUE(interactive)) {
      menu_pick <- tryCatch(
        utils::select.list(
          labels,
          multiple = isTRUE(allow_multiple),
          title = sprintf("Select %s cohort definition%s", role_label, if (isTRUE(allow_multiple)) "(s)" else "")
        ),
        error = function(e) NULL
      )
      if (length(menu_pick) > 0 && any(nzchar(menu_pick))) {
        selected_ids <- unique(vapply(menu_pick[nzchar(menu_pick)], function(label) {
          idx <- which(labels == label)[1]
          preview$cohort_definition_id[[idx]]
        }, integer(1)))
      }
    }
    if (length(selected_ids) == 0) {
      selection_prompt <- if (isTRUE(allow_multiple)) {
        sprintf("Select %s cohort row numbers or cohort_definition ids (comma-separated): ", role_label)
      } else {
        sprintf("Select the %s cohort row number or cohort_definition id: ", role_label)
      }
      selected_raw <- trimws(readline_with_dialogue(selection_prompt))
      if (!nzchar(selected_raw)) {
        cat("No cohort selected.\n")
        next
      }
      selected_parts <- trimws(strsplit(selected_raw, ",", fixed = TRUE)[[1]])
      selected_parts <- selected_parts[nzchar(selected_parts)]
      if (length(selected_parts) == 0) {
        cat("No cohort selected.\n")
        next
      }
      for (part in selected_parts) {
        parsed <- suppressWarnings(as.integer(part))
        if (is.na(parsed)) {
          invalid <- c(invalid, part)
          next
        }
        if (parsed %in% preview$cohort_definition_id) {
          selected_ids <- c(selected_ids, parsed)
        } else if (parsed >= 1L && parsed <= nrow(preview)) {
          selected_ids <- c(selected_ids, preview$cohort_definition_id[[parsed]])
        } else {
          invalid <- c(invalid, part)
        }
      }
    }
    selected_ids <- unique(selected_ids)
    if (length(invalid) > 0 || length(selected_ids) == 0) {
      cat(sprintf("Invalid selection: %s\n", paste(unique(invalid), collapse = ", ")))
      next
    }
    imported <- lapply(selected_ids, function(id) {
      .studyAgentSlashImportDatabaseCohortDefinition(
        connectionDetails = connectionDetails,
        cohort_database_schema = schema_value,
        cohort_definition_id = id,
        imported_def_dir = imported_definition_dir
      )
    })
    return(imported)
  }
}

.studyAgentSlashPromptFileCohortImports <- function(role_label,
                                                    allow_multiple = FALSE,
                                                    imported_definition_dir,
                                                    readline_with_navigation,
                                                    is_back_signal) {
  repeat {
    prompt <- if (isTRUE(allow_multiple)) {
      sprintf("Path to %s cohort JSON file(s) [comma-separated]: ", role_label)
    } else {
      sprintf("Path to %s cohort JSON file: ", role_label)
    }
    entered <- trimws(readline_with_navigation(prompt))
    if (is_back_signal(entered)) return(entered)
    if (!nzchar(entered)) {
      cat("Enter a cohort JSON file path.\n")
      next
    }
    parts <- trimws(strsplit(entered, ",", fixed = TRUE)[[1]])
    parts <- parts[nzchar(parts)]
    if (!isTRUE(allow_multiple) && length(parts) > 1L) {
      cat("Select exactly one cohort JSON file for this role.\n")
      next
    }
    imported <- tryCatch(
      lapply(parts, function(file_path) {
        .studyAgentSlashImportFileCohortDefinition(
          path = file_path,
          imported_def_dir = imported_definition_dir,
          source_type = "file"
        )
      }),
      error = function(e) e
    )
    if (inherits(imported, "error")) {
      cat(sprintf("File cohort import failed: %s\n", conditionMessage(imported)))
      next
    }
    return(imported)
  }
}

.studyAgentSlashPromptDirectoryCohortImports <- function(role_label,
                                                         allow_multiple = FALSE,
                                                         imported_definition_dir,
                                                         interactive = TRUE,
                                                         readline_with_navigation,
                                                         readline_with_dialogue,
                                                         is_back_signal) {
  repeat {
    directory <- trimws(readline_with_navigation(sprintf(
      "Directory containing %s cohort JSON files: ",
      role_label
    )))
    if (is_back_signal(directory)) return(directory)
    if (!nzchar(directory)) {
      cat("Enter a directory path.\n")
      next
    }
    candidates <- tryCatch(
      .studyAgentSlashListLocalCohortDefinitionFiles(directory, limit = 100L),
      error = function(e) e
    )
    if (inherits(candidates, "error")) {
      cat(sprintf("Directory cohort lookup failed: %s\n", conditionMessage(candidates)))
      next
    }
    if (nrow(candidates) == 0) {
      cat("No readable cohort JSON files were found in that directory.\n")
      next
    }
    preview <- data.frame(
      cohort_definition_id = candidates$cohort_definition_id,
      cohort_name = candidates$cohort_name,
      path = candidates$path,
      stringsAsFactors = FALSE
    )
    rownames(preview) <- seq_len(nrow(preview))
    cat(sprintf("\nAvailable %s cohort JSON files from %s\n", role_label, normalizePath(directory, winslash = "/", mustWork = FALSE)))
    print(preview, row.names = TRUE)
    labels <- sprintf("[%s] %s", preview$cohort_definition_id, preview$cohort_name)
    selected_rows <- integer(0)
    invalid <- character(0)
    if (isTRUE(interactive)) {
      menu_pick <- tryCatch(
        utils::select.list(
          labels,
          multiple = isTRUE(allow_multiple),
          title = sprintf("Select %s cohort JSON%s", role_label, if (isTRUE(allow_multiple)) "(s)" else "")
        ),
        error = function(e) NULL
      )
      if (length(menu_pick) > 0 && any(nzchar(menu_pick))) {
        selected_rows <- unique(vapply(menu_pick[nzchar(menu_pick)], function(label) {
          which(labels == label)[1]
        }, integer(1)))
      }
    }
    if (length(selected_rows) == 0) {
      selection_prompt <- if (isTRUE(allow_multiple)) {
        sprintf("Select %s cohort row numbers (comma-separated): ", role_label)
      } else {
        sprintf("Select the %s cohort row number: ", role_label)
      }
      selected_raw <- trimws(readline_with_dialogue(selection_prompt))
      if (!nzchar(selected_raw)) {
        cat("No cohort selected.\n")
        next
      }
      selected_parts <- trimws(strsplit(selected_raw, ",", fixed = TRUE)[[1]])
      selected_parts <- selected_parts[nzchar(selected_parts)]
      for (part in selected_parts) {
        parsed <- suppressWarnings(as.integer(part))
        if (is.na(parsed) || parsed < 1L || parsed > nrow(preview)) {
          invalid <- c(invalid, part)
        } else {
          selected_rows <- c(selected_rows, parsed)
        }
      }
    }
    selected_rows <- unique(selected_rows)
    if (length(invalid) > 0 || length(selected_rows) == 0) {
      cat(sprintf("Invalid selection: %s\n", paste(unique(invalid), collapse = ", ")))
      next
    }
    imported <- tryCatch(
      lapply(selected_rows, function(row_idx) {
        .studyAgentSlashImportFileCohortDefinition(
          path = preview$path[[row_idx]],
          imported_def_dir = imported_definition_dir,
          source_type = "directory"
        )
      }),
      error = function(e) e
    )
    if (inherits(imported, "error")) {
      cat(sprintf("Directory cohort import failed: %s\n", conditionMessage(imported)))
      next
    }
    return(imported)
  }
}

.studyAgentSlashAcquireImportedRoleSelection <- function(source_mode,
                                                         role_label,
                                                         allow_multiple = FALSE,
                                                         interactive = TRUE,
                                                         step_messages = list(database = NULL, file = NULL, directory = NULL, phenotype_library = NULL),
                                                         prompt_database_imports,
                                                         prompt_file_imports,
                                                         prompt_directory_imports,
                                                         prompt_phenotype_library_imports = NULL,
                                                         prompt_create_computable = NULL,
                                                         selection_record_from_import = .studyAgentSlashSelectionRecordFromImport) {
  if (!(source_mode %in% c("database", "file", "directory", "phenotype_library", "create", "resume"))) return(NULL)
  if (isTRUE(interactive)) {
    step_message <- step_messages[[source_mode]] %||% NULL
    if (nzchar(trimws(as.character(step_message %||% "")))) {
      cat(sprintf("\n== %s ==\n", step_message))
    }
  }
  imported <- switch(
    source_mode,
    database = prompt_database_imports(role_label, allow_multiple = allow_multiple),
    file = prompt_file_imports(role_label, allow_multiple = allow_multiple),
    directory = prompt_directory_imports(role_label, allow_multiple = allow_multiple),
    phenotype_library = prompt_phenotype_library_imports(role_label, allow_multiple = allow_multiple),
    create = prompt_create_computable(role_label, allow_multiple = allow_multiple, resume_saved_review = FALSE),
    resume = prompt_create_computable(role_label, allow_multiple = allow_multiple, resume_saved_review = TRUE)
  )
  if (inherits(imported, "workflow_navigation_signal")) return(imported)
  if (is.list(imported) && identical(imported$action %||% "", "handled")) return(imported)
  if (is.list(imported) && identical(imported$action %||% "", "resume")) {
    return(.studyAgentSlashAcquireImportedRoleSelection(
      source_mode = "resume", role_label = role_label, allow_multiple = allow_multiple,
      interactive = interactive, step_messages = step_messages,
      prompt_database_imports = prompt_database_imports, prompt_file_imports = prompt_file_imports,
      prompt_directory_imports = prompt_directory_imports,
      prompt_phenotype_library_imports = prompt_phenotype_library_imports,
      prompt_create_computable = prompt_create_computable,
      selection_record_from_import = selection_record_from_import
    ))
  }
  if (is.list(imported) && identical(imported$action %||% "", "retry")) return(imported)
  if (is.null(imported) || length(imported) == 0) {
    return(list(action = "retry", imported = imported))
  }
  imported_items <- imported
  list(
    action = "handled",
    imported = imported_items,
    selected_source_ids = as.character(vapply(imported_items, function(item) item$source_id %||% "", character(1))),
    selected_ids = as.integer(vapply(imported_items, function(item) item$cohort_definition_id, integer(1))),
    records = lapply(imported_items, selection_record_from_import)
  )
}

.studyAgentSlashCreateComputableRoleSelectionFresh <- function(role_label,
                                                          role_statement,
                                                          client,
                                                          output_dir,
                                                          imported_definition_dir,
                                                          interactive = TRUE,
                                                          readline_with_navigation = readline,
                                                          is_back_signal = function(value) FALSE,
                                                          write_json = function(x, path) jsonlite::write_json(x, path, pretty = TRUE, auto_unbox = TRUE),
                                                          offer_scope_draft = FALSE,
                                                          set_dialogue_context = function(...) invisible(NULL),
                                                          incidence_outcome_guidance = FALSE) {
  if (!isTRUE(interactive)) stop("Creating a phenotype definition requires interactive scope and concept-set review.")
  if (!slashOhdsiAcpClient::acp_is_connected(client)) stop("ACP bridge unavailable; connect ACP before creating a phenotype definition.")
  artifact_dir <- file.path(output_dir, "phenotype-make-computable", tolower(role_label))
  dir.create(artifact_dir, recursive = TRUE, showWarnings = FALSE)
  dialogue_phase <- "phenotype_statement"
  outcome_guidance <- if (isTRUE(incidence_outcome_guidance) && identical(tolower(role_label), "outcome")) {
    paste("In an incidence analysis, time-at-risk settings later determine when outcome events count relative to target cohort entry, such as within 30 days.",
      "The outcome cohort can also include its own clinical or temporal criteria when the study requires them.",
      "Review the outcome statement and retain or revise it to describe the definition you intend.")
  } else NULL
  context_environment <- environment()
  prompt <- function(text) {
    if (!identical(dialogue_phase, "coverage_review")) {
      fields <- c("index_event", "domain", "entry_limit", "prior_observation", "vocabulary", "exit_strategy", "lookback_choice", "days", "event_rule", "supporting_term", "start_days", "end_days", "visit_term", "visit_overlap_mode", "scope")
      known <- fields[vapply(fields, exists, logical(1), envir = context_environment, inherits = FALSE)]
      set_dialogue_context(paste0(tolower(role_label), "_selection"), role_label, context = list(
        review_step = dialogue_phase, active_prompt = text,
        role_statement = substr(get0("narrative", envir = context_environment, ifnotfound = role_statement), 1L, 1000L),
        outcome_timing_guidance = if (identical(dialogue_phase, "phenotype_statement")) outcome_guidance else NULL,
        scope_draft = get0("suggested_scope", envir = context_environment, ifnotfound = list()),
        entered_scope_values = mget(known, envir = context_environment, inherits = FALSE),
        guidance_boundary = "Explain the current decision without making clinical choices. Prior observation alone does not establish an exposure-free washout."
      ))
    }
    value <- readline_with_navigation(text)
    if (is_back_signal(value)) return(value)
    value <- trimws(as.character(value %||% ""))
    sub("^['\\\"](.*)['\\\"]$", "\\1", value)
  }
  default_narrative <- trimws(as.character(role_statement %||% ""))
  if (!is.null(outcome_guidance)) cat(sprintf("\n%s\n", outcome_guidance))
  narrative <- prompt(sprintf("Press Enter to build a computable phenotype for the %s, type a revised statement, or type circe for bounded Drug/Condition authoring [%s]: ", tolower(role_label), default_narrative))
  if (is_back_signal(narrative)) return(narrative)
  if (identical(tolower(narrative), "circe")) {
    return(.studyAgentSlashCirceFirstWorkflow(role_label, default_narrative, client, output_dir,
      imported_definition_dir, readline_with_navigation, is_back_signal, set_dialogue_context = set_dialogue_context))
  }
  if (!nzchar(narrative)) narrative <- default_narrative
  if (!nzchar(narrative)) return(list(action = "retry"))
  scope_defaults <- list()
  proposed_constraints <- list()
  open_questions <- list()
  constraints_available <- FALSE
  reviewed_requirements <- list()
  if (isTRUE(offer_scope_draft)) {
    dialogue_phase <- "phenotype_scope_draft"
    draft_choice <- tolower(prompt("Ask AI to suggest an editable starting scope for this supported cohort pattern? [Y/n]: "))
    if (is_back_signal(draft_choice)) return(draft_choice)
    if (!draft_choice %in% c("n", "no")) {
      scope_draft_response <- .studyAgentSlashAcpPhenotypeMakeComputable(
        client, narrative_statement = narrative, confirmed_scope = FALSE, scope_draft = TRUE
      )
      write_json(scope_draft_response, file.path(artifact_dir, "scope-draft-response.json"))
      suggested_scope <- scope_draft_response$scope_draft %||% list()
      constraints_available <- "proposed_constraints" %in% names(suggested_scope) && is.list(suggested_scope$proposed_constraints)
      proposed_constraints <- suggested_scope$proposed_constraints %||% list()
      disposition_catalog <- scope_draft_response$scope_dispositions$dispositions %||% list()
      open_questions <- suggested_scope$open_questions %||% list()
      requirements_path <- file.path(artifact_dir, "scope-authoring-requirements.json")
      requirement_ledger <- list(
        schema_version = 1L,
        narrative_statement = narrative,
        scope_draft_status = suggested_scope$status %||% "unavailable",
        proposed_constraints = proposed_constraints,
        open_questions = open_questions,
        knowledge_provenance = scope_draft_response$knowledge_provenance %||% list(),
        reviewed_requirements = list(),
        approval = "pending"
      )
      write_json(requirement_ledger, requirements_path)
      if (identical(scope_draft_response$status %||% "", "unavailable")) {
        if (identical(scope_draft_response$diagnostics$llm_status %||% "", "json_parse_failed")) {
          cat("\nStudy Agent received an incomplete or unreadable scope-draft response, including after a retry. The cohort logic has not yet been assessed.\n")
        } else {
          cat("\nStudy Agent could not prepare a scope draft for this cohort. The response could not be used, so the requested logic has not been assessed.\n")
        }
        cat("You can try `create` again, revise the cohort statement, search for an existing phenotype, or import a definition. For incidence studies, describe the outcome event separately and set its timing relative to the target at the time-at-risk step.\n")
        return(list(action = "retry"))
      }
      if (length(proposed_constraints)) {
        cat("\nExplicit narrative constraints (unconfirmed):\n")
        for (requirement in proposed_constraints) cat(sprintf("- [%s] %s\n", requirement$id %||% "constraint", requirement$text %||% ""))
      }
      if (length(open_questions)) {
        cat("\nOpen scope questions to resolve in the checklist:\n")
        for (question in open_questions) cat(sprintf("- %s\n", question$text %||% ""))
      }
      if (identical(suggested_scope$status %||% "", "supported")) {
        cat("\nAI scope suggestion (unconfirmed; review and edit every value):\n")
        cat(sprintf("- Index event: %s (%s)\n", suggested_scope$index_event %||% "", suggested_scope$domain %||% ""))
        cat(sprintf("- Entry rule: %s; prior observation: %s days; exit: %s\n", suggested_scope$entry_limit %||% "", suggested_scope$prior_observation_days %||% "", suggested_scope$exit_strategy %||% ""))
        if (nzchar(as.character(suggested_scope$vocabulary_restriction %||% ""))) cat(sprintf("- Vocabulary restriction: %s\n", suggested_scope$vocabulary_restriction))
        supporting_term <- trimws(as.character(suggested_scope$supporting_condition_term %||% ""))
        if (nzchar(supporting_term)) cat(sprintf("- Suggested supporting Condition: %s (you will choose its evidence window)\n", supporting_term))
        visit_term <- trimws(as.character(suggested_scope$visit_term %||% ""))
        if (nzchar(visit_term)) cat(sprintf("- Suggested Visit restriction: %s (you will choose how overlap is used)\n", visit_term))
        if (nzchar(as.character(suggested_scope$rationale %||% ""))) cat(sprintf("- Why this narrow pattern fits: %s\n", suggested_scope$rationale))
        accept_draft <- tolower(prompt("Use this as editable checklist defaults? [Y/n]: "))
        if (is_back_signal(accept_draft)) return(accept_draft)
        if (!accept_draft %in% c("n", "no")) {
          scope_defaults <- suggested_scope
        }
      } else {
        cat("\nAI did not propose a fully supported simple scope. Continue with the checklist, then review deterministic coverage against the final scope.\n")
        if (nzchar(as.character(suggested_scope$rationale %||% ""))) cat(sprintf("Reason: %s\n", suggested_scope$rationale))
        available_defaults <- suggested_scope[intersect(names(suggested_scope), c("index_event", "domain", "entry_limit", "prior_observation_days", "vocabulary_restriction", "supporting_condition_term", "visit_term"))]
        if (length(available_defaults)) {
          accept_draft <- tolower(prompt("Use the available fields as editable checklist defaults? [Y/n]: "))
          if (is_back_signal(accept_draft)) return(accept_draft)
          if (!accept_draft %in% c("n", "no")) {
            scope_defaults <- available_defaults
          }
        } else {
        }
      }
    }
  }
  checklist <- .studyAgentSlashAcpPhenotypeMakeComputable(client, narrative_statement = narrative, confirmed_scope = FALSE)
  write_json(checklist, file.path(artifact_dir, "scope-checklist.json"))
  source_conversion_dir <- file.path(output_dir, "phenotype-conversion", tolower(role_label))
  source_presentation_path <- file.path(source_conversion_dir, "presentation.json")
  source_mapping_path <- file.path(source_conversion_dir, "mapping-evidence.json")
  if (file.exists(source_presentation_path)) {
    source_presentation <- tryCatch(jsonlite::read_json(source_presentation_path, simplifyVector = FALSE), error = function(e) NULL)
    if (is.list(source_presentation)) {
      source_title <- trimws(as.character(source_presentation$title %||% ""))
      source_summary <- gsub("\\s+", " ", trimws(as.character(source_presentation$plain_language_summary %||% "")), perl = TRUE)
      mapped_domains <- character(0)
      if (file.exists(source_mapping_path)) {
        source_mapping <- tryCatch(jsonlite::read_json(source_mapping_path, simplifyVector = FALSE), error = function(e) NULL)
        mapped_domains <- unique(unlist(lapply(source_mapping$code_results %||% list(), function(result) {
          vapply(result$standard_candidates %||% list(), function(candidate) as.character(candidate$domain_id %||% ""), character(1))
        }), use.names = FALSE))
        mapped_domains <- mapped_domains[nzchar(mapped_domains)]
      }
      cat("\nSource-informed scope suggestions (unconfirmed; nothing is prefilled):\n")
      if (nzchar(source_title)) cat(sprintf("- Consider whether the source candidate title helps name the index event: %s\n", source_title))
      if (length(mapped_domains)) cat(sprintf("- Mapped source evidence contains candidate OMOP domain(s): %s\n", paste(mapped_domains, collapse = ", ")))
      if (nzchar(source_summary)) cat(sprintf("- Source narrative evidence: %s\n", substr(source_summary, 1L, 600L)))
      cat("Use these only as review context. You must still choose and confirm every scope value.\n")
    }
  }
  if (length(scope_defaults)) {
    cat("\nPlease review the AI-suggested scope checklist defaults before creating the computable definition.\n")
  } else {
    cat("\nYou will now complete a scope checklist before creating the computable definition.\n")
  }
  cat("Answer each scope question deliberately.\n")
  dialogue_phase <- "phenotype_scope_checklist"
  proceed <- prompt("Press Enter to continue or /back to return to cohort-source selection: ")
  if (is_back_signal(proceed)) return(proceed)
  cat("Provide a concise clinical term or phrase describing the index event or exposure.\n")
  draft_index_event <- trimws(as.character(scope_defaults$index_event %||% ""))
  index_prompt <- if (nzchar(draft_index_event)) sprintf("Index event clinical term [%s]: ", draft_index_event) else "Index event clinical term: "
  index_event <- prompt(index_prompt)
  if (is_back_signal(index_event)) return(index_event)
  if (!nzchar(index_event)) index_event <- draft_index_event
  if (!nzchar(index_event)) { cat("Enter an index event term before continuing.\n"); return(list(action = "retry")) }
  valid_domains <- c("Condition", "Drug", "Procedure", "Measurement", "Observation", "Visit", "Device")
  draft_domain <- trimws(as.character(scope_defaults$domain %||% ""))
  repeat {
    domain_prompt <- if (nzchar(draft_domain)) sprintf("Index event OMOP domain [%s]: ", draft_domain) else "Index event OMOP domain (Condition, Drug, Procedure, Measurement, Observation, Visit, or Device): "
    domain_raw <- prompt(domain_prompt)
    if (is_back_signal(domain_raw)) return(domain_raw)
    if (!nzchar(domain_raw)) domain_raw <- draft_domain
    domain_index <- match(tolower(trimws(domain_raw)), tolower(valid_domains))
    if (!is.na(domain_index)) {
      domain <- valid_domains[[domain_index]]
      break
    }
    cat(sprintf("Enter one of: %s.\n", paste(valid_domains, collapse = ", ")))
  }
  draft_entry_limit <- trimws(as.character(scope_defaults$entry_limit %||% ""))
  cat("First selects the earliest qualifying event in available data. It does not by itself establish new use or an exposure-free lookback.\n")
  repeat {
    entry_prompt <- if (nzchar(draft_entry_limit)) sprintf("Entry-event limit [%s]: ", draft_entry_limit) else "Entry-event limit [First or All]: "
    entry_limit_raw <- prompt(entry_prompt)
    if (is_back_signal(entry_limit_raw)) return(entry_limit_raw)
    if (!nzchar(entry_limit_raw)) entry_limit_raw <- draft_entry_limit
    entry_limit_key <- tolower(trimws(entry_limit_raw))
    if (entry_limit_key %in% c("first", "all")) {
      entry_limit <- if (identical(entry_limit_key, "first")) "First" else "All"
      break
    }
    cat("Enter First or All. This field has no default because it changes cohort-entry behavior.\n")
  }
  draft_prior <- scope_defaults$prior_observation_days %||% 365L
  if (identical(domain, "Drug")) {
    cat("Prior continuous observation specifies how long the person was observable; it does not exclude prior drug exposures. An exposure-free lookback is a separate cohort rule.\n")
  }
  repeat {
    prior_raw <- prompt(sprintf("Required prior continuous observation days [%s]: ", draft_prior))
    if (is_back_signal(prior_raw)) return(prior_raw)
    if (!nzchar(trimws(prior_raw))) {
      prior_observation <- as.integer(draft_prior)
      break
    }
    prior_observation <- suppressWarnings(as.integer(prior_raw))
    if (!is.na(prior_observation) && prior_observation >= 0L) break
    cat("Enter a non-negative whole number, or press Enter to use 365.\n")
  }
  draft_vocabulary <- trimws(as.character(scope_defaults$vocabulary_restriction %||% ""))
  vocabulary_prompt <- if (nzchar(draft_vocabulary)) sprintf("Optional index-event vocabulary restriction [%s; Enter=use suggested, none=clear]: ", draft_vocabulary) else "Optional index-event vocabulary restriction (for example RxNorm; press Enter for none): "
  vocabulary <- prompt(vocabulary_prompt)
  if (is_back_signal(vocabulary)) return(vocabulary)
  if (!nzchar(vocabulary)) vocabulary <- draft_vocabulary
  if (tolower(vocabulary) %in% c("none", "clear")) vocabulary <- ""
  repeat {
    cat("How will persons exit the cohort?\n")
    cat("  `observation` End at the end of continuous observation (default; currently supported).\n")
    if (identical(tolower(role_label), "target")) cat("For a target, observation-end exit makes the cohort last until observation ends; it is not the end of the drug exposure record.\n")
    if (identical(tolower(role_label), "outcome")) cat("For an outcome, observation-end exit can cause multiple events to merge into a cohort era starting at the first event. Review whether that represents your outcome.\n")
    exit_strategy <- tolower(prompt("Exit strategy [observation]: "))
    if (is_back_signal(exit_strategy)) return(exit_strategy)
    if (!nzchar(exit_strategy) || identical(exit_strategy, "observation")) {
      exit_strategy <- "observation"
      break
    }
    cat("This guided path currently supports only `observation`. Enter observation or press Enter.\n")
  }
  criterion_domains <- setNames(list(domain), index_event)
  scope <- list(index_event = index_event, criterion_domains = criterion_domains, entry_limit = entry_limit,
                prior_observation = prior_observation, index_day_boundary = "included", windows = "none",
                exit_strategy = exit_strategy, visit_overlap = FALSE)
  if (identical(domain, "Drug")) {
    cat("An optional drug-free lookback checks for prior records of the same reviewed drug concept set. It is distinct from prior observation.\n")
    repeat {
      lookback_choice <- tolower(prompt("Require no prior exposure to this drug in a specified window? [yes/no; required]: "))
      if (is_back_signal(lookback_choice)) return(lookback_choice)
      if (lookback_choice %in% c("y", "yes", "n", "no")) break
      cat("Enter yes or no. This is a separate decision from prior observation.\n")
    }
    if (lookback_choice %in% c("y", "yes")) {
      repeat {
        days_raw <- prompt("Drug-free lookback duration in days (required): ")
        if (is_back_signal(days_raw)) return(days_raw)
        days <- suppressWarnings(as.integer(days_raw))
        if (!is.na(days) && days >= 1L && grepl("^[0-9]+$", days_raw)) break
        cat("Enter a positive whole-number lookback duration.\n")
      }
      while (prior_observation < days) {
        cat("This guided rule requires prior continuous observation at least as long as the lookback. Review the observation duration.\n")
        revised_raw <- prompt(sprintf("Revised prior continuous observation days (at least %s; required): ", days))
        if (is_back_signal(revised_raw)) return(revised_raw)
        revised <- suppressWarnings(as.integer(revised_raw))
        if (!is.na(revised) && grepl("^[0-9]+$", revised_raw) && revised >= days) {
          prior_observation <- revised
          scope$prior_observation <- revised
        } else {
          cat(sprintf("Enter a whole number of at least %s days.\n", days))
        }
      }
      cat("Choose whether prior records count when they start in the window, or whenever they overlap it. Overlap can include records starting outside the current observation period and uses an exposure end date that Circe may infer when missing. The window ends the day before index; index-day records are not excluded.\n")
      repeat {
        event_rule <- tolower(trimws(prompt("Prior record rule [starts or overlaps; required]: ")))
        if (is_back_signal(event_rule)) return(event_rule)
        if (identical(event_rule, "overlap")) event_rule <- "overlaps"
        if (identical(event_rule, "start")) event_rule <- "starts"
        if (event_rule %in% c("starts", "overlaps")) break
        cat("Choose starts or overlaps.\n")
      }
      scope$drug_free_lookback <- list(concept_set = index_event, days = days, event_rule = event_rule, end_day = -1L)
    }
  }
  if (nzchar(vocabulary)) scope$criterion_vocabularies <- setNames(list(list(vocabulary)), index_event)
  composition_path <- file.path(output_dir, "phenotype-conversion", tolower(role_label), "composition-seed.json")
  composition <- if (file.exists(composition_path)) tryCatch(jsonlite::read_json(composition_path, simplifyVector = FALSE), error = function(e) NULL) else NULL
  emitter_support <- composition$emitter_support %||% list()
  use_temporal <- FALSE
  if (is.list(composition) && identical(composition$status %||% "", "unconfirmed") && identical(emitter_support$status %||% "", "supported")) {
    use_temporal <- tolower(prompt("Use the proposed exposure-followed-by-outcome template? [y/N] (y = require the follow-on Condition within the selected post-exposure window; Enter/N = continue without that temporal requirement): "))
    if (is_back_signal(use_temporal)) return(use_temporal)
    if (use_temporal %in% c("y", "yes")) {
      if (!identical(domain, "Drug")) stop("The supported exposure-followed-by-outcome template requires a Drug index event.")
      outcome_term <- prompt("Follow-on Condition clinical term [Cough]: ")
      if (is_back_signal(outcome_term)) return(outcome_term)
      if (!nzchar(outcome_term)) outcome_term <- "Cough"
      followup_raw <- prompt("Maximum days after exposure for the follow-on Condition [30]: ")
      if (is_back_signal(followup_raw)) return(followup_raw)
      followup_days <- if (!nzchar(followup_raw)) 30L else suppressWarnings(as.integer(followup_raw))
      if (is.na(followup_days) || followup_days < 0L) stop("Follow-on window must be a non-negative integer.")
      washout_raw <- prompt(sprintf("Clean-window days for exposure and outcome [%s]: ", prior_observation))
      if (is_back_signal(washout_raw)) return(washout_raw)
      washout_days <- if (!nzchar(washout_raw)) prior_observation else suppressWarnings(as.integer(washout_raw))
      if (is.na(washout_days) || washout_days < 1L || washout_days != prior_observation) stop("Clean-window days must be at least 1 and equal the confirmed prior-observation days.")
      scope$criterion_domains[[outcome_term]] <- "Condition"
      scope$temporal_followup <- list(index_concept_set = index_event, trigger_concept_set = outcome_term,
        followup_days = followup_days, washout_days = washout_days)
      scope$exit_strategy <- list(type = "fixed", index = "startDate", offset_days = 1L)
      cat("The temporal template defines the follow-on Condition; a separate supporting Condition is not requested.\n")
    }
  }
  supporting <- "no"
  draft_supporting_term <- trimws(as.character(scope_defaults$supporting_condition_term %||% ""))
  draft_visit_term <- trimws(as.character(scope_defaults$visit_term %||% ""))
  if (!use_temporal %in% c("y", "yes") && !nzchar(draft_visit_term)) {
    cat("Supporting Condition evidence must occur on or before the index day. Post-index outcomes are configured separately from this supporting criterion.\n")
    supporting_prompt <- if (nzchar(draft_supporting_term)) {
      sprintf("Require suggested supporting Condition occurrence [%s] around the index event? [Y/n]: ", draft_supporting_term)
    } else {
      "Require a supporting Condition occurrence around the index event? [y/N]: "
    }
    supporting <- tolower(prompt(supporting_prompt))
    if (is_back_signal(supporting)) return(supporting)
    if (!nzchar(supporting) && nzchar(draft_supporting_term)) supporting <- "yes"
  }
  if (supporting %in% c("y", "yes")) {
    supporting_term_prompt <- if (nzchar(draft_supporting_term)) {
      sprintf("Supporting Condition clinical term [%s]: ", draft_supporting_term)
    } else {
      "Supporting Condition clinical term: "
    }
    supporting_term <- prompt(supporting_term_prompt)
    if (is_back_signal(supporting_term)) return(supporting_term)
    if (!nzchar(supporting_term)) supporting_term <- draft_supporting_term
    if (!nzchar(supporting_term)) stop("A supporting Condition term is required when supporting evidence is selected.")
    repeat {
      start_days_raw <- prompt("Supporting-condition window start days relative to index (for example -180; required): ")
      if (is_back_signal(start_days_raw)) return(start_days_raw)
      start_days <- suppressWarnings(as.integer(start_days_raw))
      if (!is.na(start_days) && start_days <= 0L) break
      if (!is.na(start_days) && start_days > 0L) {
        cat("Supporting-condition start must be on or before index (0). For a post-index outcome, use the study's time-at-risk settings.\n")
        next
      }
      cat("Enter an integer supporting-condition start day. The start day is required; for example, -180.\n")
    }
    repeat {
      end_days_raw <- prompt("Supporting-condition window end days relative to index [0]: ")
      if (is_back_signal(end_days_raw)) return(end_days_raw)
      end_days <- if (!nzchar(end_days_raw)) 0L else suppressWarnings(as.integer(end_days_raw))
      if (is.na(end_days)) {
        cat("Enter an integer supporting-condition end day, or press Enter to use 0.\n")
        next
      }
      if (start_days <= end_days && end_days <= 0L) break
      cat("Enter an end day where start <= end <= 0.\n")
    }
    scope$criterion_domains[[supporting_term]] <- "Condition"
    scope$supporting_condition_occurrence <- list(concept_set = supporting_term, start_days = start_days, end_days = end_days, anchor = "index_start")
    scope$multi_domain_entry_policy <- "supporting_evidence_only"
  }
  if (!use_temporal %in% c("y", "yes") && nzchar(draft_visit_term)) {
    visit_choice <- tolower(prompt(sprintf("Require suggested Visit restriction [%s] overlapping the index event? [Y/n]: ", draft_visit_term)))
    if (is_back_signal(visit_choice)) return(visit_choice)
    if (!visit_choice %in% c("n", "no")) {
      visit_term_prompt <- sprintf("Visit restriction clinical term [%s]: ", draft_visit_term)
      visit_term <- prompt(visit_term_prompt)
      if (is_back_signal(visit_term)) return(visit_term)
      if (!nzchar(visit_term)) visit_term <- draft_visit_term
      repeat {
        cat("How should the Visit overlap be used?\n")
        cat("  `entry` Qualify the index Condition only when it overlaps the Visit.\n")
        cat("  `attrition` Keep the index Condition as entry, then require an overlapping Visit.\n")
        visit_overlap_mode <- tolower(prompt("Visit overlap mode [entry or attrition]: "))
        if (is_back_signal(visit_overlap_mode)) return(visit_overlap_mode)
        if (visit_overlap_mode %in% c("entry", "attrition")) break
        cat("Enter `entry` or `attrition`. This decision is required before concept review.\n")
      }
      scope$criterion_domains[[visit_term]] <- "Visit"
      scope$visit_overlap <- TRUE
      scope$visit_overlap_mode <- visit_overlap_mode
    }
  }
  if (!is.null(scope$drug_free_lookback) && (!is.null(scope$temporal_followup) || !is.null(scope$supporting_condition_occurrence) || isTRUE(scope$visit_overlap))) {
    cat("This guided drug-free lookback currently supports a direct Drug entry without additional cohort criteria. Return to revise the scope or use further authoring.\n")
    return(list(action = "retry"))
  }
  write_json(scope, file.path(artifact_dir, "confirmed-scope.json"))
  cat(sprintf("Confirmed scope draft written to %s.\n", file.path(artifact_dir, "confirmed-scope.json")))
  .studyAgentSlashPmcPrintScope(scope)
  approved_scope <- prompt("Confirm scope [type CONFIRM; Enter or /back returns to cohort-source selection]: ")
  if (!identical(approved_scope, "CONFIRM")) {
    cat("Scope was not confirmed; returning to cohort-source selection.\n")
    return(list(action = "retry"))
  }
  if (!constraints_available) {
    cat("The scope draft did not provide a valid constraints list. Retry the scope draft before continuing.\n")
    return(list(action = "retry"))
  }
  if (!length(proposed_constraints)) {
    cat("The draft listed no additional narrative constraints. The confirmed index event will be included in the coverage contract for your review.\n")
    proposed_constraints <- list(list(id = "confirmed_index_event", text = sprintf("Confirmed index event: %s", scope$index_event), kind = "index_event", parameters = list(term = scope$index_event)))
  }
  if (!length(disposition_catalog)) {
    cat("The ACP disposition catalog is unavailable. Retry after updating the services.\n")
    return(list(action = "retry"))
  }
  dialogue_phase <- "coverage_review"
  excluded_constraints <- list()
  manually_edited <- character()
  matched_index_proposals <- character()
  # A draft may classify an index term as concept review even though its
  # machine-readable index term exactly matches the confirmed checklist. The
  # original draft remains in the ledger; ACP still checks the resulting
  # scope disposition, and the user reviews the full requirement before approval.
  for (i in seq_along(proposed_constraints)) {
    item <- proposed_constraints[[i]]
    params <- item$parameters %||% list()
    term <- params$term
    if (identical(item$kind %||% "", "index_event") &&
        identical(item$disposition %||% "scope_logic", "concept_review") &&
        identical(names(params), "term") && is.character(term) && length(term) == 1L &&
        !is.na(term) && nzchar(trimws(term)) &&
        identical(tolower(trimws(term)), tolower(trimws(scope$index_event)))) {
      proposed_constraints[[i]]$disposition <- "scope_logic"
      matched_index_proposals <- union(matched_index_proposals, item$id %||% "")
    }
  }
  repeat {
    invalid_disposition <- vapply(proposed_constraints, function(item) {
      !((item$disposition %||% "scope_logic") %in% names(disposition_catalog))
    }, logical(1))
    if (any(invalid_disposition)) {
      cat("The scope draft contains an invalid disposition. Retry the scope draft.\n")
      return(list(action = "retry"))
    }
      preflight <- .studyAgentSlashAcpPhenotypeMakeComputable(
        client, narrative_statement = narrative, confirmed_scope = TRUE, scope = scope,
        reviewed_requirements = proposed_constraints, coverage_preflight = TRUE
      )
      write_json(preflight, file.path(artifact_dir, "scope-coverage-preflight.json"))
      if (!((preflight$status %||% "") %in% c("scope_coverage_ready", "needs_additional_authoring"))) {
        cat(sprintf("ACP could not complete scope coverage preflight (%s). Review %s before retrying.\n",
          preflight$status %||% "unknown", file.path(artifact_dir, "scope-coverage-preflight.json")))
        return(list(action = "retry"))
      }
      coverage_results <- preflight$scope_coverage$results %||% list()
      expected_ids <- vapply(proposed_constraints, function(item) as.character(item$id %||% ""), character(1))
      result_ids <- vapply(coverage_results, function(item) as.character(item$id %||% ""), character(1))
      statuses <- vapply(coverage_results, function(item) as.character(item$status %||% ""), character(1))
      complete <- preflight$scope_coverage$complete
      if (length(coverage_results) != length(proposed_constraints) || any(!nzchar(expected_ids)) || anyDuplicated(expected_ids) || !identical(result_ids, expected_ids) ||
          any(!statuses %in% c("covered", "concept_review", "needs_clarification", "requires_additional_authoring")) ||
          !is.logical(complete) || length(complete) != 1L || is.na(complete) ||
          !identical(complete, all(statuses %in% c("covered", "concept_review"))) ||
          !identical(complete, identical(preflight$status, "scope_coverage_ready"))) {
        cat("ACP returned an incomplete or mismatched coverage report. Review the saved preflight response before retrying.\n")
        return(list(action = "retry"))
      }
    for (i in seq_along(proposed_constraints)) {
      item <- proposed_constraints[[i]]
      result <- coverage_results[[i]]
      if (identical(item$disposition %||% "scope_logic", "needs_clarification") &&
          !(item$id %||% "") %in% manually_edited &&
          identical(result$status, "covered") && identical(result$evidence$suggested_disposition %||% "", "scope_logic") &&
          (item$kind %||% "") %in% c("index_event", "domain", "entry_limit", "prior_observation", "drug_free_lookback", "exit_strategy")) {
        proposed_constraints[[i]]$disposition <- "scope_logic"
      }
    }
    unresolved <- which(vapply(proposed_constraints, function(item) identical(item$disposition %||% "scope_logic", "needs_clarification"), logical(1)))
    cat("\nScope coverage review:\n")
    cat("Review the full text of each requirement. Clinical concepts are selected in the next stage; scope coverage does not confirm concept completeness.\n")
    for (i in seq_along(proposed_constraints)) {
      item <- proposed_constraints[[i]]
      result <- if (!is.null(preflight)) preflight$scope_coverage$results[[i]] %||% list() else list()
      label <- if (i %in% unresolved) {
        "Needs your decision"
      } else if ((item$id %||% "") %in% matched_index_proposals && identical(result$status %||% "", "covered")) {
        "Index term matches confirmed scope; review the full requirement"
      } else if (is.null(preflight) && !i %in% unresolved) {
        if (identical(item$disposition %||% "scope_logic", "concept_review")) "Carry forward to concept-set review (pending coverage check)" else "Scope logic (pending coverage check)"
      } else {
        switch(result$status %||% "", covered = "Implemented in scope", concept_review = "Carry forward to concept-set review", requires_additional_authoring = "Requires additional authoring", "Needs your decision")
      }
      cat(sprintf("%s. %s: %s\n", i, label, item$text %||% ""))
      if ((item$id %||% "") %in% matched_index_proposals && identical(result$status %||% "", "covered")) {
        cat("   Only the index term was matched. If this text also requires a cohort rule absent from the confirmed scope, return and revise the statement or use further authoring.\n")
      }
      if (identical(result$status %||% "", "requires_additional_authoring")) {
        if (identical(item$kind %||% "", "index_event") && !is.null(item$parameters$term)) {
          cat(sprintf("   The proposed index term '%s' does not match the confirmed index term '%s', or its disposition cannot be checked as scope logic.\n", item$parameters$term, scope$index_event))
        } else {
          cat("   The confirmed checklist does not establish this entire requirement under its recorded type and handling. Review the item or return to revise the scope.\n")
        }
      }
      if (i %in% unresolved && nzchar(trimws(as.character(item$disposition_reason %||% "")))) cat(sprintf("   Why: %s\n", item$disposition_reason))
    }
    if (length(unresolved)) {
      cat("Items marked 'Needs your decision' remain unresolved.\n")
      cat("Select an item number to review its disposition. If its clinical rule cannot be expressed in this checklist, return and revise the statement or use Atlas authoring or R-based Capr development. Changing a disposition does not add an age or other clinical restriction.\n")
      if (isTRUE(incidence_outcome_guidance) && identical(tolower(role_label), "outcome")) cat("For an incidence analysis, timing relative to target entry can be specified in the study's time-at-risk settings. Outcome cohorts can also have their own clinical or temporal criteria.\n")
    }
    if (!is.null(preflight) && identical(preflight$status, "needs_additional_authoring")) cat("Requirements needing additional authoring cannot be emitted by the guided path.\n")
    set_dialogue_context(paste0(tolower(role_label), "_selection"), role_label, context = list(
      review_step = "phenotype_scope_coverage_review",
      role_statement = substr(narrative, 1L, 1000L),
      confirmed_scope = scope,
      requirements = proposed_constraints,
      scope_coverage = preflight$scope_coverage,
      concept_review_options = "The next review may offer CSV review and Atlas/ACP concept-set JSON; Atlas review is available when configured. Options depend on candidate availability.",
      guidance_boundary = "Explain the scope review and its unresolved requirements without choosing clinical criteria for the user. Do not imply that Atlas is the only concept-review option."
    ))
    cat("Use /ohdsi followed by a question for guidance.\n")
    action <- tolower(prompt("Type APPROVE to continue, enter a requirement number to edit it, or press Enter to return: "))
    if (is_back_signal(action)) return(action)
    selected <- if (grepl("^[0-9]+$", action)) suppressWarnings(as.integer(action)) else NA_integer_
    if (identical(action, "edit")) selected <- suppressWarnings(as.integer(prompt("Requirement number to edit: ")))
    if (!is.na(selected) || identical(action, "edit")) {
      if (is.na(selected) || selected < 1L || selected > length(proposed_constraints)) { cat("Enter a valid requirement number.\n"); next }
      cat(sprintf("Requirement: %s\n", proposed_constraints[[selected]]$text %||% ""))
      cat("How should this requirement be handled?\n")
      selected_item <- proposed_constraints[[selected]]
      scope_choice_available <- !identical(selected_item$kind %||% "", "clinical_concept")
      if (scope_choice_available) {
        cat("1. Cohort definition: check whether the confirmed scope implements the requirement.\n")
      } else {
        cat("1. Cohort definition: this clinical-content item cannot be checked as a cohort rule. If it includes an additional rule, return and revise the statement or use further authoring.\n")
      }
      concept_choice_available <- (selected_item$kind %||% "") %in% c("clinical_concept", "other")
      if (concept_choice_available) {
        cat("2. Concept selection: consider it when choosing concepts; this does not implement timing, age, or other cohort rules.\n")
      } else {
        cat("2. Concept selection: unavailable for this requirement type; concept choice alone cannot implement a cohort rule.\n")
      }
      cat("3. Still unclear: leave this requirement unresolved.\n")
      cat("4. Not a narrative requirement: remove this AI-proposed item from coverage, retaining your decision in the review ledger.\n")
      cat("Enter a choice number, or press Enter to keep the current choice. Use /ohdsi followed by a question for guidance, or /back to return to cohort-source selection.\n")
      set_dialogue_context(paste0(tolower(role_label), "_selection"), role_label, context = list(
        review_step = "phenotype_disposition_review",
        role_statement = substr(narrative, 1L, 1000L),
        selected_requirement = list(id = selected_item$id %||% "", text = substr(selected_item$text %||% "", 1L, 500L),
          kind = selected_item$kind %||% "", disposition = selected_item$disposition %||% "scope_logic",
          rationale = substr(selected_item$disposition_reason %||% "", 1L, 500L)),
        confirmed_scope = scope,
        selected_coverage = coverage_results[[selected]],
        concept_selection_available = concept_choice_available,
        scope_check_available = scope_choice_available,
        disposition_choices = disposition_catalog,
        guidance_boundary = "Explain the choices and consequences. Do not choose clinical criteria or imply that concept selection implements timing or age rules."
      ))
      choice <- trimws(prompt("Choice [1, 2, or 3] or 4 if not a narrative requirement: "))
      if (is_back_signal(choice)) return(choice)
      if (!nzchar(choice)) next
      if (identical(choice, "4")) {
        confirmation <- prompt("Type NOT REQUIRED to confirm this item is not a requirement of your narrative: ")
        if (!identical(confirmation, "NOT REQUIRED")) next
        excluded_constraints[[length(excluded_constraints) + 1L]] <- selected_item
        proposed_constraints <- proposed_constraints[-selected]
        requirement_ledger$excluded_proposals <- excluded_constraints
        write_json(requirement_ledger, requirements_path)
        if (!length(proposed_constraints)) {
          proposed_constraints <- list(list(id = "confirmed_index_event", text = sprintf("Confirmed index event: %s", scope$index_event), kind = "index_event", disposition = "scope_logic", parameters = list(term = scope$index_event)))
        }
        next
      }
      if (choice %in% c("1", "2", "3")) choice <- c("scope_logic", "concept_review", "needs_clarification")[[as.integer(choice)]]
      if (!choice %in% names(disposition_catalog)) { cat("Choose a listed disposition.\n"); next }
      if (identical(choice, "scope_logic") && !scope_choice_available) {
        cat("This clinical-content item cannot be checked as a cohort rule. Return and revise the statement or use further authoring if it includes such a rule.\n")
        next
      }
      if (identical(choice, "concept_review") && !concept_choice_available) {
        cat("Concept selection is unavailable for this requirement type. Check the cohort definition, leave it unclear, or correct the AI proposal.\n")
        next
      }
      if (identical(choice, "concept_review") && identical(selected_item$kind %||% "", "other")) {
        confirmation <- prompt("Type CLINICAL CONTENT to confirm this item contains only clinical concept-selection content and no cohort, age, timing, or observation rule: ")
        if (!identical(confirmation, "CLINICAL CONTENT")) next
        proposed_constraints[[selected]]$kind <- "clinical_concept"
      }
      proposed_constraints[[selected]]$disposition <- choice
      manually_edited <- union(manually_edited, selected_item$id %||% "")
      next
    }
    if (!nzchar(action)) return(list(action = "retry"))
    if (!identical(action, "approve")) { cat("Type APPROVE, enter a requirement number, or press Enter to return.\n"); next }
    if (length(unresolved) || is.null(preflight) || !identical(preflight$status, "scope_coverage_ready")) {
      cat("Resolve the outstanding items before approving this plan.\n")
      next
    }
    break
  }
  requirement_ledger$reviewed_dispositions <- proposed_constraints
  requirement_ledger$excluded_proposals <- excluded_constraints
  requirement_ledger$disposition_catalog <- scope_draft_response$scope_dispositions
  requirement_ledger$coverage_profile <- scope_draft_response$scope_coverage_profile
  write_json(requirement_ledger, requirements_path)
  reviewed_requirements <- proposed_constraints
  requirement_ledger$confirmed_scope <- scope
  requirement_ledger$reviewed_requirements <- reviewed_requirements
  requirement_ledger$scope_coverage <- preflight$scope_coverage %||% list()
  requirement_ledger$approval <- "accepted_after_scope_confirmation"
  write_json(requirement_ledger, requirements_path)
  conversion_dir <- file.path(output_dir, "phenotype-conversion", tolower(role_label))
  conversion_state_path <- file.path(conversion_dir, "conversion-state.json")
  conversion_state <- if (file.exists(conversion_state_path)) tryCatch(jsonlite::read_json(conversion_state_path, simplifyVector = FALSE), error = function(e) NULL) else NULL
  conversion_phenotype_id <- trimws(as.character(conversion_state$phenotype_id %||% ""))
  confirmed_domains <- unique(as.character(unlist(scope$criterion_domains %||% list(), use.names = FALSE)))
  confirmed_domains <- confirmed_domains[nzchar(confirmed_domains)]
  if (nzchar(conversion_phenotype_id) && length(confirmed_domains)) {
    refreshed_preparation <- .studyAgentSlashAcpPhenotypeConversionPrepare(
      client = client, phenotype_id = conversion_phenotype_id,
      recommendation_context = list(recommendation_role = tolower(role_label), workflow_type = "strategus"),
      expected_domains = confirmed_domains, check_vocabulary_database = TRUE
    )
    if (identical(as.character(refreshed_preparation$status %||% ""), "ok")) {
      write_json(refreshed_preparation$mapping_evidence %||% list(), file.path(conversion_dir, "mapping-evidence-confirmed-domains.json"))
      write_json(refreshed_preparation$mapping_evidence %||% list(), file.path(conversion_dir, "mapping-evidence.json"))
      cat(sprintf("Refreshed mapping evidence for confirmed OMOP domain(s): %s. This only updates the review evidence; no concepts have been selected.\n", paste(confirmed_domains, collapse = ", ")))
    } else {
      cat("Could not refresh mapping evidence for the confirmed domain; continuing without inferred mapping eligibility.\n")
    }
  }
  mapping_path <- file.path(conversion_dir, "mapping-evidence.json")
  source_path <- file.path(conversion_dir, "source-snapshot.json")
  if (file.exists(mapping_path) && file.exists(source_path)) {
    mapping_evidence <- tryCatch(jsonlite::read_json(mapping_path, simplifyVector = FALSE), error = function(e) NULL)
    source_snapshot <- tryCatch(jsonlite::read_json(source_path, simplifyVector = FALSE), error = function(e) NULL)
    mapping_review <- .studyAgentSlashPmcWriteMappingEvidenceReview(mapping_evidence %||% list(),
      as.character(source_snapshot$title %||% narrative), artifact_dir, write_json)
    if (is.list(mapping_review)) {
      coverage <- mapping_evidence$coverage %||% list()
      cat(sprintf("Mapping reconciliation: %s source code(s) checked; %s mapped, %s ambiguous, and %s unmatched. After deduplication, %s candidate concept(s) are available; %s are eligible for the confirmed domain in %s. These are review options only; no concepts have been selected.\n", coverage$requested_code_count %||% 0L, coverage$mapped_code_count %||% 0L, coverage$ambiguous_mapping_count %||% 0L, coverage$unmatched_source_code_count %||% 0L, mapping_review$candidate_count %||% 0L, mapping_review$eligible_candidate_count %||% 0L, mapping_review$csv))
      atlas_exports <- as.character(mapping_review$atlas_exports %||% character(0))
      atlas_mode <- as.character(mapping_review$atlas_recommendation %||% "optional")
      if (length(atlas_exports)) cat(sprintf("Atlas import file(s): %s\n", paste(atlas_exports, collapse = ", ")))
      if (identical(atlas_mode, "required")) {
        cat("More than 500 mapping candidates were returned. Atlas review is required before mapped source evidence can be used.\n")
        review_choice <- tolower(prompt("Concept review source [atlas=import in Atlas and return corrected JSON, search=run ACP vocabulary search]: "))
      } else {
        if (identical(atlas_mode, "strongly_recommended")) cat("More than 100 mapping candidates were returned. Atlas review is strongly recommended.\n")
        review_choice <- tolower(prompt("Concept review source [mapping=review mapped CSV, atlas=import in Atlas and return corrected JSON, search=run ACP vocabulary search]: "))
      }
      if (is_back_signal(review_choice)) return(review_choice)
      if (identical(review_choice, "atlas")) {
        chosen <- prompt("Corrected Atlas concept-set JSON path: ")
        if (is_back_signal(chosen)) return(chosen)
        corrected_sets <- .studyAgentSlashPmcExternalSets(chosen, narrative)
        approval_path <- file.path(artifact_dir, "mapping-concept-set-approval.json")
        write_json(list(review_id = mapping_review$review_id, source = "atlas_corrected_export", atlas_import_path = chosen,
          concept_sets = corrected_sets), approval_path)
        cat(sprintf("Atlas-corrected concept-set policy saved to %s.\n", approval_path))
        if (!identical(prompt("I explicitly approve this exact Atlas-corrected concept-set policy [type APPROVE]: "), "APPROVE")) return(list(action = "retry"))
        return(.studyAgentSlashPmcEmit(client, narrative, scope, corrected_sets, artifact_dir,
          imported_definition_dir, write_json, readline_with_navigation, approval_path = approval_path, role_label = role_label))
      }
      if (identical(review_choice, "mapping") && !identical(atlas_mode, "required")) {
        chosen <- prompt(sprintf("Reviewed mapping CSV path [%s]: ", mapping_review$csv))
        if (is_back_signal(chosen)) return(chosen)
        if (!nzchar(chosen)) chosen <- mapping_review$csv
        converted <- .studyAgentSlashPmcReviewCsv(chosen, mapping_review$manifest, mapping_review$review_id)
        .studyAgentSlashPmcPrintPreview(converted$approval_preview)
        approval_path <- file.path(artifact_dir, "mapping-concept-set-approval.json")
        write_json(list(review_id = mapping_review$review_id, concept_sets = converted$concept_sets,
          approval_preview = converted$approval_preview), approval_path)
        cat(sprintf("Exact mapping-derived policy saved to %s.\n", approval_path))
        if (!identical(prompt("I explicitly approve this exact concept-set policy [type APPROVE]: "), "APPROVE")) return(list(action = "retry"))
        return(.studyAgentSlashPmcEmit(client, narrative, scope, converted$concept_sets, artifact_dir,
          imported_definition_dir, write_json, readline_with_navigation, approval_path = approval_path, role_label = role_label))
      }
    }
  }
  write_json(list(narrative_statement = narrative, confirmed_scope = TRUE,
    concept_review_mode = "required", concept_build_mode = "search_only", review_delivery = "session",
    candidate_limit = 20L, concept_sets = list(), scope = scope,
    reviewed_requirements = reviewed_requirements),
    file.path(artifact_dir, "concept-review-request.json"))
  review <- .studyAgentSlashAcpPhenotypeMakeComputable(
    client, narrative_statement = narrative, confirmed_scope = TRUE, scope = scope,
    concept_review_mode = "required", review_delivery = "session", candidate_limit = 20,
    reviewed_requirements = reviewed_requirements
  )
  write_json(review, file.path(artifact_dir, "concept-review-response.json"))
  .studyAgentSlashPmcReviewHandoff(
    role_label = role_label, narrative = narrative, scope = scope, review = review,
    client = client, artifact_dir = artifact_dir, imported_definition_dir = imported_definition_dir,
    readline_with_navigation = readline_with_navigation, is_back_signal = is_back_signal,
    write_json = write_json, reviewed_requirements = reviewed_requirements,
    set_dialogue_context = set_dialogue_context
  )
}
