#' Draft or edit roxygen2 documentation for exported package functions
#'
#' @description
#' Uses a user-supplied `ellmer` chat object to draft or conservatively revise
#' roxygen2 documentation sections (`title`, `description`, `arguments`, and
#' `return`) for exported functions in a package, reporting progress with `cli`.
#' Exported functions without an existing roxygen block are skipped with a
#' warning.
#'
#' Missing sections are drafted, while existing sections are modified only to
#' add missing important details, correct factual errors, simplify heavy
#' technical jargon, or apply required formatting rules (such as logical
#' argument phrasing). Parameters already covered by `@inheritParams`,
#' `@inherit`, or `@inheritDotParams` are skipped on the inheriting function;
#' when their origin can be identified in the same package, those shared
#' `@param` definitions are reviewed and updated at the origin instead. Existing
#' `@return` and `@returns` tags are preserved as-is.
#'
#' @param chat An `ellmer::Chat` object provided by the user.
#' @param pkgPath Path to the root of the R package.
#' @param functions Names of exported functions to process, or `NULL` to
#'   process all exported functions in the package.
#' @param sections Documentation sections to draft or edit: any subset of
#'   `c("title", "description", "arguments", "return")`.
#' @returns Invisibly returns a named list keyed by `"file.R::function_name"`,
#'   where each element contains the drafted or edited text per section.
#' @export
draftFunctionDocumentation <- function(
    chat,
    pkgPath = ".",
    functions = NULL,
    sections = c("title", "description", "arguments", "return")
) {
  if (missing(chat) || !inherits(chat, "Chat")) {
    cli::cli_abort(
      "{.arg chat} must be provided as an {.pkg ellmer} {.cls Chat} object."
    )
  }
  if (!is.character(pkgPath) || length(pkgPath) != 1L || is.na(pkgPath)) {
    cli::cli_abort("{.arg pkgPath} must be a single path string.")
  }
  if (!is.null(functions) && (!is.character(functions) || anyNA(functions))) {
    cli::cli_abort(
      "{.arg functions} must be {.code NULL} or a character vector without {.code NA} values."
    )
  }
  sections <- match.arg(
    sections,
    choices = c("title", "description", "arguments", "return"),
    several.ok = TRUE
  )

  r_dir <- file.path(pkgPath, "R")
  if (!dir.exists(r_dir)) {
    cli::cli_abort(
      "Could not find an {.path R/} directory at {.path {pkgPath}}."
    )
  }

  if (!is.null(functions) && length(functions) == 0L) {
    cli::cli_alert_info("{.arg functions} is empty; no files changed.")
    return(invisible(list()))
  }

  # --- Pass 1: Scan all R/ files and build block index -----------------------

  scan <- scan_package_blocks(pkgPath, r_dir)
  all_blocks <- scan$blocks
  file_lines <- scan$file_lines

  if (length(all_blocks) == 0L) {
    cli::cli_alert_info("No parseable R files found in {.path {r_dir}}.")
    return(invisible(list()))
  }

  # Map aliases/topics/function names -> block index for @inherit* lookup
  alias_map <- build_alias_map(all_blocks)

  # Identify primary targets (exported functions matching `functions`)
  target_plan <- list()
  matched_fns <- character()

  for (idx in seq_along(all_blocks)) {
    blk <- all_blocks[[idx]]
    if (!blk$is_fn) {
      next
    }
    if (!is.null(functions) && !(blk$fn_name %in% functions)) {
      next
    }
    if (!blk$is_exported) {
      if (!is.null(functions)) {
        cli::cli_alert_info("Skipping {.code {blk$key}} (not exported).")
      }
      next
    }
    matched_fns <- c(matched_fns, blk$fn_name)

    if (is.null(blk$rox_range)) {
      cli::cli_warn("Skipping {.code {blk$key}} (no roxygen block).")
      next
    }

    target_plan[[as.character(idx)]] <- list(
      idx = idx,
      sections = sections,
      only_params = NULL,
      inherited_by = character()
    )
  }

  if (!is.null(functions)) {
    unmatched <- setdiff(unique(functions), matched_fns)
    if (length(unmatched) > 0L) {
      cli::cli_warn(
        "Could not find the following exported function(s): {.fn {unmatched}}"
      )
    }
  }

  # Resolve @inheritParams / @inherit / @inheritDotParams for targets
  inherited_info <- list()
  if ("arguments" %in% sections && length(target_plan) > 0L) {
    primary_ids <- names(target_plan)
    for (id in primary_ids) {
      blk <- all_blocks[[target_plan[[id]]$idx]]
      inh <- resolve_inherited_params(blk, all_blocks, alias_map)
      inherited_info[[id]] <- inh

      # Queue in-package origin blocks so shared @param definitions get updated
      for (origin_id in names(inh$origins)) {
        shared_p <- inh$origins[[origin_id]]
        origin_blk <- all_blocks[[as.integer(origin_id)]]
        if (is.null(origin_blk$rox_range)) {
          cli::cli_warn(
            "Cannot update shared parameter origin {.code {origin_blk$key}} (no roxygen block)."
          )
          next
        }
        if (is.null(target_plan[[origin_id]])) {
          target_plan[[origin_id]] <- list(
            idx = as.integer(origin_id),
            sections = "arguments",
            only_params = unique(shared_p),
            inherited_by = blk$key
          )
        } else {
          tp <- target_plan[[origin_id]]
          tp$sections <- unique(c(tp$sections, "arguments"))
          if (!is.null(tp$only_params)) {
            tp$only_params <- unique(c(tp$only_params, shared_p))
          }
          tp$inherited_by <- unique(c(tp$inherited_by, blk$key))
          target_plan[[origin_id]] <- tp
        }
      }
    }
  }

  n_total <- length(target_plan)
  if (n_total == 0L) {
    cli::cli_alert_info(
      "No matching exported functions with roxygen blocks found."
    )
    cli::cli_alert_info("No files changed.")
    return(invisible(list()))
  }

  # Group targets by file, ordered bottom-to-top so line indices stay valid
  plan_list <- unname(target_plan)
  plan_files <- vapply(
    plan_list,
    function(p) all_blocks[[p$idx]]$file_path,
    character(1)
  )
  unique_files <- unique(plan_files)

  # --- Pass 2: Draft or edit sections with cli progress bar ------------------

  results <- list()
  changed_files <- character()
  n_updated <- 0L
  n_skipped <- 0L
  n_failed <- 0L
  done <- 0L

  pb_id <- cli::cli_progress_bar(
    name = "Drafting documentation",
    total = n_total,
    format = paste(
      "{cli::pb_spin} [{cli::pb_current}/{cli::pb_total}]",
      "{cli::pb_bar} {cli::pb_percent} | {cli::pb_status} {cli::pb_eta_str}"
    ),
    clear = TRUE
  )

  for (file_path in unique_files) {
    lines <- file_lines[[file_path]]
    file_plans <- plan_list[plan_files == file_path]
    file_lines_order <- vapply(
      file_plans,
      function(p) all_blocks[[p$idx]]$fn_line,
      integer(1)
    )
    file_plans <- file_plans[order(file_lines_order, decreasing = TRUE)]
    file_changed <- FALSE

    for (tp in file_plans) {
      done <- done + 1L
      blk <- all_blocks[[tp$idx]]
      key <- blk$key

      cli::cli_progress_update(
        id = pb_id,
        set = done - 1L,
        status = key,
        force = TRUE
      )

      rox_range <- get_rox_range(lines, blk$fn_line)
      if (is.null(rox_range)) {
        n_skipped <- n_skipped + 1L
        cli::cli_warn("Skipping {.code {key}} (no roxygen block).")
        next
      }
      rox_lines <- lines[rox_range]

      # Gather current state of requested sections
      inh <- inherited_info[[as.character(tp$idx)]]
      inherited_params <- if (!is.null(inh)) inh$inherited_params else character()

      state <- extract_block_state(
        rox_lines = rox_lines,
        formals_names = blk$formals,
        sections = tp$sections,
        inherited_params = inherited_params,
        only_params = tp$only_params
      )

      req_sections <- state$active_sections
      if (length(req_sections) == 0L) {
        n_skipped <- n_skipped + 1L
        cli::cli_alert_info(
          "Skipped {.code {key}} (all parameters inherited or no applicable sections)."
        )
        next
      }

      # Build dynamic schema + prompt for the active sections
      schema <- build_doc_schema(req_sections)
      sys_prompt <- build_system_prompt(req_sections)
      user_prompt <- build_user_prompt(
        blk = blk,
        state = state,
        req_sections = req_sections,
        inherited_params = inherited_params,
        inherited_by = tp$inherited_by,
        all_blocks = all_blocks
      )

      c_run <- chat$clone()
      c_run$set_turns(list())
      c_run$set_system_prompt(sys_prompt)
      res <- tryCatch(
        c_run$chat_structured(user_prompt, type = schema, echo = "none"),
        error = function(e) {
          msg <- conditionMessage(e)
          cli::cli_warn("API error on {.code {key}}: {msg}")
          NULL
        }
      )
      if (is.null(res)) {
        n_failed <- n_failed + 1L
        next
      }

      # Validate and apply edits intra-block (return -> arguments -> description -> title)
      applied <- apply_section_updates(
        rox_lines = rox_lines,
        res = res,
        state = state,
        req_sections = req_sections,
        formals_names = blk$formals,
        key = key
      )

      if (applied$n_errors > 0L && length(applied$changes) == 0L) {
        n_failed <- n_failed + 1L
        next
      }

      if (length(applied$changes) == 0L) {
        n_skipped <- n_skipped + 1L
        cli::cli_alert_info("Skipped {.code {key}} (no edits needed).")
        next
      }

      before <- lines[seq_along(lines) < min(rox_range)]
      after <- lines[seq_along(lines) > max(rox_range)]
      lines <- c(before, applied$rox_lines, after)

      results[[key]] <- applied$changes
      n_updated <- n_updated + 1L
      file_changed <- TRUE

      summary_parts <- paste(names(applied$changes), collapse = ", ")
      cli::cli_alert_success("Updated {.code {key}} ({summary_parts}).")
    }

    if (file_changed) {
      writeLines(lines, file_path)
      changed_files <- c(changed_files, basename(file_path))
    }
  }

  cli::cli_progress_update(id = pb_id, set = n_total, force = TRUE)
  cli::cli_progress_done(id = pb_id)

  cli::cli_rule()
  cli::cli_alert_success(
    "Done: {n_updated} updated, {n_skipped} skipped, {n_failed} failed."
  )
  if (length(changed_files) > 0L) {
    cli::cli_alert_info("Files changed:")
    cli::cli_ul(changed_files)
    cli::cli_alert_info(
      "Run {.run devtools::document()} and inspect your changes with {.code git diff}."
    )
  } else {
    cli::cli_alert_info("No files changed.")
  }

  invisible(results)
}

#' Draft or edit roxygen2 titles for exported package functions
#'
#' @description
#' Convenience wrapper around [draftFunctionDocumentation()] targeting only
#' function titles.
#'
#' @inheritParams draftFunctionDocumentation
#' @returns Invisibly returns a named list of drafted or edited titles.
#' @export
draftFunctionTitles <- function(chat, pkgPath = ".", functions = NULL) {
  draftFunctionDocumentation(
    chat = chat,
    pkgPath = pkgPath,
    functions = functions,
    sections = "title"
  )
}

#' Draft or edit roxygen2 descriptions for exported package functions
#'
#' @description
#' Convenience wrapper around [draftFunctionDocumentation()] targeting only
#' `@description` blocks.
#'
#' @inheritParams draftFunctionDocumentation
#' @returns Invisibly returns a named list of drafted or edited descriptions.
#' @export
draftFunctionDescriptions <- function(chat, pkgPath = ".", functions = NULL) {
  draftFunctionDocumentation(
    chat = chat,
    pkgPath = pkgPath,
    functions = functions,
    sections = "description"
  )
}

#' Draft or edit roxygen2 argument documentation for exported package functions
#'
#' @description
#' Convenience wrapper around [draftFunctionDocumentation()] targeting only
#' `@param` tags (and any identifiable in-package `@inheritParams` origins).
#'
#' @inheritParams draftFunctionDocumentation
#' @returns Invisibly returns a named list of drafted or edited arguments.
#' @export
draftFunctionArguments <- function(chat, pkgPath = ".", functions = NULL) {
  draftFunctionDocumentation(
    chat = chat,
    pkgPath = pkgPath,
    functions = functions,
    sections = "arguments"
  )
}

#' Draft or edit roxygen2 return documentation for exported package functions
#'
#' @description
#' Convenience wrapper around [draftFunctionDocumentation()] targeting only
#' `@return` / `@returns` tags.
#'
#' @inheritParams draftFunctionDocumentation
#' @returns Invisibly returns a named list of drafted or edited return sections.
#' @export
draftFunctionReturn <- function(chat, pkgPath = ".", functions = NULL) {
  draftFunctionDocumentation(
    chat = chat,
    pkgPath = pkgPath,
    functions = functions,
    sections = "return"
  )
}

# --- Scanning & inheritance resolution ---------------------------------------

scan_package_blocks <- function(pkgPath, r_dir) {
  exported_ns <- get_exported_names(pkgPath)
  r_files <- sort(list.files(r_dir, pattern = "\\.[Rr]$", full.names = TRUE))
  blocks_out <- list()
  file_lines <- list()

  pkg_env <- tryCatch(
    roxygen2::env_package(pkgPath),
    error = function(e) NULL
  )

  for (file_path in r_files) {
    lines <- readLines(file_path, warn = FALSE, encoding = "UTF-8")
    file_lines[[file_path]] <- lines
    parsed <- tryCatch(
      if (!is.null(pkg_env)) {
        roxygen2::parse_file(file_path, env = pkg_env)
      } else {
        roxygen2::parse_file(file_path)
      },
      error = function(e) {
        msg <- conditionMessage(e)
        cli::cli_warn("Could not parse {.file {basename(file_path)}}: {msg}")
        list()
      }
    )

    for (b in parsed) {
      fn_line <- if (length(b$line) == 1L) as.integer(b$line) else NA_integer_
      if (is.na(fn_line)) {
        next
      }

      is_fn <- !is.null(b$object) && inherits(b$object$value, "function")
      tags <- vapply(b$tags, `[[`, character(1), "tag")
      tag_vals <- vapply(
        b$tags,
        function(tg) {
          if (is.character(tg$raw) && length(tg$raw) == 1L) trimws(tg$raw) else ""
        },
        character(1)
      )

      name_tags <- tag_vals[tags %in% c("name", "rdname")]
      alias_tags <- unlist(
        strsplit(tag_vals[tags == "aliases"], "\\s+"),
        use.names = FALSE
      )

      candidates <- c(
        if (!is.null(b$object)) b$object$alias,
        if (!is.null(b$object)) b$object$topic,
        name_tags
      )
      candidates <- candidates[!is.na(candidates) & nzchar(candidates)]
      if (length(candidates) == 0L) {
        next
      }
      fn_name <- candidates[[1L]]
      aliases <- unique(c(candidates, alias_tags))
      aliases <- aliases[!is.na(aliases) & nzchar(aliases)]

      is_exported <- is_fn && (
        fn_name %in% exported_ns ||
          any(tolower(tags) %in% c("export", "exports3method"))
      )

      rox_range <- get_rox_range(lines, fn_line)
      rox_lines <- if (!is.null(rox_range)) lines[rox_range] else character()
      param_entries <- if (length(rox_lines) > 0L) {
        get_param_entries(rox_lines)
      } else {
        list()
      }
      inherit_specs <- if (length(rox_lines) > 0L) {
        parse_inherit_tags(rox_lines)
      } else {
        list()
      }

      blocks_out[[length(blocks_out) + 1L]] <- list(
        file_path = file_path,
        fn_line = fn_line,
        fn_name = fn_name,
        key = paste0(basename(file_path), "::", fn_name),
        aliases = aliases,
        is_fn = is_fn,
        is_exported = is_exported,
        fn_obj = if (is_fn) b$object$value else NULL,
        formals = if (is_fn) names(formals(b$object$value)) else character(),
        rox_range = rox_range,
        param_names = unlist(
          lapply(param_entries, `[[`, "names"),
          use.names = FALSE
        ),
        inherit_specs = inherit_specs
      )
    }
  }

  list(blocks = blocks_out, file_lines = file_lines)
}

build_alias_map <- function(blocks) {
  amap <- list()
  for (i in seq_along(blocks)) {
    for (al in blocks[[i]]$aliases) {
      if (is.null(amap[[al]])) {
        amap[[al]] <- i
      }
    }
  }
  amap
}

parse_inherit_tags <- function(rox_lines) {
  specs <- list()

  # @inheritParams source
  for (ln in grep("^\\s*#'\\s*@inheritParams\\b", rox_lines, value = TRUE)) {
    rest <- trimws(sub("^\\s*#'\\s*@inheritParams\\s+", "", ln))
    src <- strsplit(rest, "\\s+")[[1L]][1L]
    if (!is.na(src) && nzchar(src)) {
      specs[[length(specs) + 1L]] <- list(type = "params", source = src)
    }
  }

  # @inherit source [fields...]
  for (ln in grep("^\\s*#'\\s*@inherit\\s+", rox_lines, value = TRUE)) {
    rest <- trimws(sub("^\\s*#'\\s*@inherit\\s+", "", ln))
    toks <- strsplit(rest, "\\s+")[[1L]]
    if (length(toks) >= 1L && nzchar(toks[[1L]])) {
      fields <- toks[-1L]
      if (length(fields) == 0L || "params" %in% fields) {
        specs[[length(specs) + 1L]] <- list(type = "params", source = toks[[1L]])
      }
    }
  }

  # @inheritDotParams source [args...]
  for (ln in grep("^\\s*#'\\s*@inheritDotParams\\b", rox_lines, value = TRUE)) {
    rest <- trimws(sub("^\\s*#'\\s*@inheritDotParams\\s+", "", ln))
    src <- strsplit(rest, "\\s+")[[1L]][1L]
    if (!is.na(src) && nzchar(src)) {
      specs[[length(specs) + 1L]] <- list(type = "dot_params", source = src)
    }
  }

  specs
}

resolve_inherited_params <- function(blk, all_blocks, alias_map) {
  local_documented <- blk$param_names
  remaining <- setdiff(blk$formals, local_documented)
  inherited_params <- character()
  origins <- list()

  if (length(remaining) == 0L || length(blk$inherit_specs) == 0L) {
    return(list(inherited_params = character(), origins = list()))
  }

  # Recursively find where each parameter originates in-package
  find_origin_params <- function(source_name, visited = character()) {
    if (source_name %in% visited) {
      return(list())
    }
    visited <- c(visited, source_name)
    idx <- alias_map[[source_name]]
    if (is.null(idx)) {
      return(list())
    }
    ob <- all_blocks[[idx]]
    res <- list()
    own <- unique(c(ob$param_names, ob$formals))
    for (p in own) {
      res[[p]] <- idx
    }
    for (sp in ob$inherit_specs) {
      if (sp$type == "params") {
        sub_res <- find_origin_params(sp$source, visited)
        for (p in names(sub_res)) {
          if (is.null(res[[p]])) {
            res[[p]] <- sub_res[[p]]
          }
        }
      }
    }
    res
  }

  for (sp in blk$inherit_specs) {
    if (sp$type == "dot_params") {
      if ("..." %in% remaining) {
        inherited_params <- c(inherited_params, "...")
        remaining <- setdiff(remaining, "...")
      }
      idx <- alias_map[[sp$source]]
      if (!is.null(idx)) {
        ob <- all_blocks[[idx]]
        shared <- setdiff(unique(c(ob$param_names, ob$formals)), "...")
        if (length(shared) > 0L) {
          id_key <- as.character(idx)
          origins[[id_key]] <- unique(c(origins[[id_key]], shared))
        }
      }
      next
    }

    # sp$type == "params"
    if (grepl("::", sp$source, fixed = TRUE)) {
      parts <- strsplit(sp$source, "::", fixed = TRUE)[[1L]]
      if (length(parts) == 2L && requireNamespace(parts[[1L]], quietly = TRUE)) {
        ext_fn <- tryCatch(
          getExportedValue(parts[[1L]], parts[[2L]]),
          error = function(e) NULL
        )
        if (is.function(ext_fn)) {
          covered <- intersect(remaining, names(formals(ext_fn)))
          inherited_params <- c(inherited_params, covered)
          remaining <- setdiff(remaining, covered)
        }
      }
    } else {
      origin_map <- find_origin_params(sp$source)
      covered <- intersect(remaining, names(origin_map))
      for (p in covered) {
        id_key <- as.character(origin_map[[p]])
        origins[[id_key]] <- unique(c(origins[[id_key]], p))
      }
      inherited_params <- c(inherited_params, covered)
      remaining <- setdiff(remaining, covered)
    }
  }

  list(
    inherited_params = unique(inherited_params),
    origins = origins
  )
}

# --- Section extraction, schema, and prompting -------------------------------

extract_block_state <- function(
    rox_lines,
    formals_names,
    sections,
    inherited_params = character(),
    only_params = NULL
) {
  title_range <- get_title_range(rox_lines)
  title_text <- if (!is.null(title_range)) {
    extract_tagged_text(rox_lines[title_range], tag_pattern = "@title")
  } else {
    ""
  }

  desc_range <- get_desc_range(rox_lines)
  desc_text <- if (!is.null(desc_range)) {
    extract_tagged_text(rox_lines[desc_range], tag_pattern = "@description")
  } else {
    ""
  }

  ret_info <- get_return_range(rox_lines)
  ret_text <- if (!is.null(ret_info)) {
    extract_tagged_text(rox_lines[ret_info$range], tag_pattern = "@returns?")
  } else {
    ""
  }

  param_entries <- get_param_entries(rox_lines)
  target_params <- list()

  if ("arguments" %in% sections) {
    documented_names <- character()
    for (pe in param_entries) {
      keep <- if (!is.null(only_params)) {
        any(pe$names %in% only_params)
      } else if (length(formals_names) > 0L) {
        any(pe$names %in% formals_names)
      } else {
        TRUE
      }
      if (keep) {
        target_params[[pe$raw_name]] <- list(
          name = pe$raw_name,
          existing = pe$text,
          has_existing = nzchar(pe$text)
        )
        documented_names <- c(documented_names, pe$names)
      }
    }

    missing_candidates <- if (!is.null(only_params)) {
      setdiff(only_params, c(documented_names, inherited_params))
    } else {
      setdiff(formals_names, c(documented_names, inherited_params))
    }
    for (p in missing_candidates) {
      target_params[[p]] <- list(
        name = p,
        existing = "",
        has_existing = FALSE
      )
    }
  }

  active_sections <- sections
  if ("arguments" %in% active_sections && length(target_params) == 0L) {
    active_sections <- setdiff(active_sections, "arguments")
  }

  list(
    active_sections = active_sections,
    title = list(text = title_text, has_existing = nzchar(title_text)),
    description = list(text = desc_text, has_existing = nzchar(desc_text)),
    return = list(
      text = ret_text,
      has_existing = nzchar(ret_text),
      tag = if (!is.null(ret_info)) ret_info$tag else "@returns"
    ),
    arguments = target_params
  )
}

build_doc_schema <- function(req_sections) {
  needs_edit_desc <- paste(
    "TRUE if drafted, or if existing text needed edits for factual accuracy,",
    "missing important details, simplifying heavy technical jargon, or",
    "applying required formatting rules (such as logical argument phrasing);",
    "FALSE otherwise."
  )

  make_text_obj <- function(desc_hint) {
    ellmer::type_object(
      needs_edit = ellmer::type_boolean(needs_edit_desc),
      reason = ellmer::type_string(
        "Brief one-sentence note explaining why an edit was or was not made."
      ),
      text = ellmer::type_string(desc_hint)
    )
  }

  fields <- list()
  if ("title" %in% req_sections) {
    fields$title <- make_text_obj(
      "Single-line title in sentence case with no trailing full stop. Empty string if needs_edit is FALSE."
    )
  }
  if ("description" %in% req_sections) {
    fields$description <- make_text_obj(
      "Plain, jargon-free roxygen2 description text only (paragraphs separated by a blank line). Empty string if needs_edit is FALSE."
    )
  }
  if ("arguments" %in% req_sections) {
    fields$arguments <- ellmer::type_array(
      description = "One entry per requested parameter name.",
      items = ellmer::type_object(
        name = ellmer::type_string(
          "Exact parameter name as listed in the prompt (including grouped names like 'x,y')."
        ),
        needs_edit = ellmer::type_boolean(needs_edit_desc),
        reason = ellmer::type_string(
          "Brief one-sentence note explaining why an edit was or was not made."
        ),
        description = ellmer::type_string(
          paste(
            "Plain, readable roxygen2 parameter description (no @param or parameter name prefix).",
            "Do not state default values and avoid type jargon.",
            "For single logical inputs, always start with '`TRUE` or `FALSE`. If `TRUE`, ... If `FALSE`, ...' (if `NULL` is also allowed, explain it at the end of the `If FALSE` sentence, e.g. '; if `NULL`, ...').",
            "Empty string if needs_edit is FALSE."
          )
        )
      )
    )
  }
  if ("return" %in% req_sections) {
    fields$return <- make_text_obj(
      "Plain, jargon-free roxygen2 return value description only (no @return or @returns prefix). Empty string if needs_edit is FALSE."
    )
  }

  do.call(ellmer::type_object, fields)
}

build_system_prompt <- function(req_sections) {
  rules <- c(
    "You are an expert R package developer writing and reviewing roxygen2 documentation.",
    "Use British English, present tense, and concise, factual, plain, readable language.",
    "Use roxygen2 markdown syntax (backticks like `subject_id`), NOT \\code{...}.",
    "Do NOT include `#'`, `@tags`, or markdown code fences in any text field.",
    paste(
      "For ANY section that already has existing text: preserve its wording, style, and structure;",
      "ONLY edit to add missing important details, correct factual errors, replace heavy technical jargon with plain, readable language,",
      "or enforce required formatting rules (such as the logical argument phrasing).",
      "Do NOT rewrite text that is already accurate, complete, easy to read, and follows these rules; set `needs_edit` to FALSE."
    )
  )

  if ("title" %in% req_sections) {
    rules <- c(
      rules,
      "Title: concise single line in sentence case with no trailing full stop."
    )
  }
  if ("description" %in% req_sections) {
    rules <- c(
      rules,
      "Description: 2-8 sentences (optionally split into short paragraphs separated by a blank line). When drafting from scratch, generally start with `functionName()` followed by what it does."
    )
  }
  if ("arguments" %in% req_sections) {
    rules <- c(
      rules,
      paste(
        "Arguments: explain clearly what the user should pass and how it affects the function.",
        "Do NOT state what the argument defaults to (for example, do not write 'Defaults to ...' or 'By default, ...').",
        "Avoid technical type jargon and write in plain, readable language (for example, write 'A column name' instead of 'Character scalar of length 1', or 'A vector of numbers' instead of 'Numeric vector').",
        "For arguments expecting a single logical input, always start with '`TRUE` or `FALSE`. If `TRUE`, ... If `FALSE`, ...' explaining what happens in each case.",
        "If `NULL` is also allowed, explain what `NULL` does at the end of the `If FALSE` sentence (for example, 'If `FALSE`, ...; if `NULL`, ...').",
        "For existing arguments, replace type jargon with plain language, remove unnecessary stated defaults, and reformat logical arguments to follow the '`TRUE` or `FALSE`. If `TRUE`, ... If `FALSE`, ...' opening (noting `NULL` at the end of the `If FALSE` sentence if accepted).",
        "Only return entries for the exact parameter names requested."
      )
    )
  }
  if ("return" %in% req_sections) {
    rules <- c(
      rules,
      "Return: clearly describe what the function returns in plain language (its structure, invisibility if invisible, and key side effects if any)."
    )
  }

  paste(rules, collapse = " ")
}

build_user_prompt <- function(
    blk,
    state,
    req_sections,
    inherited_params,
    inherited_by,
    all_blocks
) {
  parts <- c(
    paste0(
      "Target R object: `", blk$fn_name, "` in `R/", basename(blk$file_path), "`."
    ),
    paste0("Sections requested: ", paste(req_sections, collapse = ", "), ".")
  )

  if (length(inherited_by) > 0L) {
    parts <- c(
      parts,
      paste0(
        "Note: parameter documentation here is shared via `@inheritParams`/`@inheritDotParams` with: ",
        paste(inherited_by, collapse = ", "), "."
      )
    )
  }

  if ("title" %in% req_sections) {
    parts <- c(
      parts,
      paste0(
        "Current title:\n",
        if (state$title$has_existing) state$title$text else "(none - draft new)"
      )
    )
  }
  if ("description" %in% req_sections) {
    parts <- c(
      parts,
      paste0(
        "Current description:\n",
        if (state$description$has_existing) state$description$text else "(none - draft new)"
      )
    )
  }
  if ("arguments" %in% req_sections) {
    arg_lines <- vapply(
      state$arguments,
      function(a) {
        status <- if (a$has_existing) a$existing else "(none - draft new)"
        paste0("- `", a$name, "`: ", status)
      },
      character(1)
    )
    arg_block <- paste0(
      "Parameters to document/review:\n",
      paste(arg_lines, collapse = "\n")
    )
    if (length(inherited_params) > 0L) {
      arg_block <- paste0(
        arg_block,
        "\nInherited parameters (do NOT include): ",
        paste(inherited_params, collapse = ", ")
      )
    }
    parts <- c(parts, arg_block)
  }
  if ("return" %in% req_sections) {
    parts <- c(
      parts,
      paste0(
        "Current return (", state$return$tag, "):\n",
        if (state$return$has_existing) state$return$text else "(none - draft new)"
      )
    )
  }

  if (blk$is_fn) {
    parts <- c(
      parts,
      paste0("Function code:\n```r\n", get_fn_source(blk$fn_obj), "\n```")
    )
  } else if (length(inherited_by) > 0L) {
    ref_code <- character()
    for (b in all_blocks) {
      if (b$key %in% inherited_by && b$is_fn) {
        ref_code <- c(
          ref_code,
          paste0("# ", b$key, "\n", get_fn_source(b$fn_obj))
        )
      }
    }
    if (length(ref_code) > 0L) {
      parts <- c(
        parts,
        paste0(
          "Code of inheriting function(s):\n```r\n",
          paste(ref_code, collapse = "\n\n"),
          "\n```"
        )
      )
    }
  }

  paste(parts, collapse = "\n\n")
}

# --- Intra-block validation and splicing -------------------------------------

apply_section_updates <- function(
    rox_lines,
    res,
    state,
    req_sections,
    formals_names,
    key
) {
  changes <- list()
  n_errors <- 0L

  # 1. Return (@return / @returns preserved as-is)
  if ("return" %in% req_sections && !is.null(res$return)) {
    item <- res$return
    if (!state$return$has_existing || isTRUE(item$needs_edit)) {
      cleaned <- sanitize_text(item$text)
      if (is.null(cleaned)) {
        cli::cli_warn("Skipping return for {.code {key}} (invalid output).")
        n_errors <- n_errors + 1L
      } else if (!state$return$has_existing ||
                 !identical(normalize_ws(cleaned), normalize_ws(state$return$text))) {
        ret_info <- get_return_range(rox_lines)
        tag <- if (!is.null(ret_info)) ret_info$tag else state$return$tag
        formatted <- format_tagged_text(tag, cleaned, inline_first = TRUE)
        if (has_accidental_tag(formatted[-1L])) {
          cli::cli_warn(
            "Skipping return for {.code {key}} (wrapped text introduced a roxygen tag)."
          )
          n_errors <- n_errors + 1L
        } else {
          if (!is.null(ret_info)) {
            rox_lines <- splice_range(rox_lines, ret_info$range, formatted)
          } else {
            insert_at <- find_return_insert_pos(rox_lines)
            rox_lines <- append(rox_lines, formatted, after = insert_at)
          }
          changes$return <- cleaned
        }
      }
    }
  }

  # 2. Arguments (@param)
  if ("arguments" %in% req_sections && !is.null(res$arguments)) {
    arg_items <- normalize_arg_results(res$arguments)
    valid_names <- names(state$arguments)
    arg_changes <- character()
    new_params <- list()
    edited_params <- list()

    for (item in arg_items) {
      nm <- if (is.character(item$name) && length(item$name) == 1L) {
        trimws(item$name)
      } else {
        ""
      }
      if (!nzchar(nm) || !(nm %in% valid_names)) {
        next
      }
      st <- state$arguments[[nm]]
      if (st$has_existing && isFALSE(item$needs_edit)) {
        next
      }
      cleaned <- sanitize_text(item$description)
      if (is.null(cleaned)) {
        cli::cli_warn(
          "Skipping @param {.code {nm}} for {.code {key}} (invalid output)."
        )
        n_errors <- n_errors + 1L
        next
      }
      if (st$has_existing &&
          identical(normalize_ws(cleaned), normalize_ws(st$existing))) {
        next
      }
      formatted <- format_tagged_text(
        paste0("@param ", nm),
        cleaned,
        inline_first = TRUE
      )
      if (has_accidental_tag(formatted[-1L])) {
        cli::cli_warn(
          "Skipping @param {.code {nm}} for {.code {key}} (wrapped text introduced a roxygen tag)."
        )
        n_errors <- n_errors + 1L
        next
      }
      if (st$has_existing) {
        edited_params[[nm]] <- formatted
      } else {
        new_params[[nm]] <- formatted
      }
      arg_changes[[nm]] <- cleaned
    }

    # Apply edits to existing @param entries bottom-to-top
    if (length(edited_params) > 0L) {
      entries <- get_param_entries(rox_lines)
      starts <- vapply(entries, function(e) min(e$range), integer(1))
      for (i in order(starts, decreasing = TRUE)) {
        pe <- entries[[i]]
        if (!is.null(edited_params[[pe$raw_name]])) {
          rox_lines <- splice_range(rox_lines, pe$range, edited_params[[pe$raw_name]])
        }
      }
    }

    # Insert new @param entries in formals() order
    if (length(new_params) > 0L) {
      ordered_new <- intersect(formals_names, names(new_params))
      ordered_new <- c(ordered_new, setdiff(names(new_params), ordered_new))
      new_lines <- unlist(new_params[ordered_new], use.names = FALSE)
      insert_at <- find_param_insert_pos(rox_lines)
      rox_lines <- append(rox_lines, new_lines, after = insert_at)
    }

    if (length(arg_changes) > 0L) {
      changes$arguments <- arg_changes
    }
  }

  # 3. Description (@description)
  if ("description" %in% req_sections && !is.null(res$description)) {
    item <- res$description
    if (!state$description$has_existing || isTRUE(item$needs_edit)) {
      cleaned <- sanitize_text(item$text)
      if (is.null(cleaned)) {
        cli::cli_warn("Skipping description for {.code {key}} (invalid output).")
        n_errors <- n_errors + 1L
      } else if (!state$description$has_existing ||
                 !identical(normalize_ws(cleaned), normalize_ws(state$description$text))) {
        formatted <- format_tagged_text("@description", cleaned, inline_first = FALSE)
        if (has_accidental_tag(formatted[-1L])) {
          cli::cli_warn(
            "Skipping description for {.code {key}} (wrapped text introduced a roxygen tag)."
          )
          n_errors <- n_errors + 1L
        } else {
          desc_range <- get_desc_range(rox_lines)
          if (!is.null(desc_range)) {
            is_explicit <- grepl("^\\s*#'\\s*@description\\b", rox_lines[desc_range[[1L]]])
            before <- rox_lines[seq_along(rox_lines) < min(desc_range)]
            after <- rox_lines[seq_along(rox_lines) > max(desc_range)]

            # Preserve implicit @details prose when rewriting paragraph 2
            if (state$description$has_existing && !is_explicit && length(after) > 0L) {
              rem_txt <- trimws(sub("^\\s*#'\\s?", "", after))
              next_tag <- grep("^@[A-Za-z]", rem_txt)
              prose_end <- if (length(next_tag) > 0L) next_tag[[1L]] - 1L else length(rem_txt)
              first_prose <- if (prose_end >= 1L) {
                which(nzchar(rem_txt[seq_len(prose_end)]))[1L]
              } else {
                NA_integer_
              }
              if (!is.na(first_prose)) {
                after <- append(after, "#' @details", after = first_prose - 1L)
              }
            }
            rox_lines <- c(before, formatted, after)
          } else {
            insert_at <- find_desc_insert_pos(rox_lines)
            rox_lines <- append(rox_lines, formatted, after = insert_at)
          }
          changes$description <- cleaned
        }
      }
    }
  }

  # 4. Title
  if ("title" %in% req_sections && !is.null(res$title)) {
    item <- res$title
    if (!state$title$has_existing || isTRUE(item$needs_edit)) {
      cleaned <- sanitize_text(item$text, single_line = TRUE)
      if (is.null(cleaned)) {
        cli::cli_warn("Skipping title for {.code {key}} (invalid output).")
        n_errors <- n_errors + 1L
      } else if (!state$title$has_existing ||
                 !identical(normalize_ws(cleaned), normalize_ws(state$title$text))) {
        title_range <- get_title_range(rox_lines)
        is_explicit <- !is.null(title_range) &&
          grepl("^\\s*#'\\s*@title\\b", rox_lines[title_range[[1L]]])
        formatted <- if (is_explicit) {
          format_tagged_text("@title", cleaned, inline_first = TRUE)
        } else {
          paste0("#' ", strwrap(cleaned, width = 76L))
        }
        check_lines <- if (is_explicit) formatted[-1L] else formatted
        if (has_accidental_tag(check_lines)) {
          cli::cli_warn(
            "Skipping title for {.code {key}} (wrapped text introduced a roxygen tag)."
          )
          n_errors <- n_errors + 1L
        } else {
          if (!is.null(title_range)) {
            rox_lines <- splice_range(rox_lines, title_range, formatted)
          } else {
            rox_lines <- c(formatted, "#'", rox_lines)
          }
          changes$title <- cleaned
        }
      }
    }
  }

  list(rox_lines = rox_lines, changes = changes, n_errors = n_errors)
}

# --- Roxygen line-range & formatting helpers ---------------------------------

get_exported_names <- function(root) {
  ns_path <- file.path(root, "NAMESPACE")
  if (!file.exists(ns_path)) {
    return(character())
  }
  exprs <- tryCatch(parse(ns_path), error = function(e) expression())
  out <- character()
  for (e in exprs) {
    if (!is.call(e) || length(e) < 2L || !is.symbol(e[[1L]])) {
      next
    }
    directive <- as.character(e[[1L]])
    if (!directive %in% c("export", "S3method")) {
      next
    }
    args <- vapply(
      as.list(e[-1L]),
      function(a) if (is.symbol(a) || is.character(a)) as.character(a) else "",
      character(1)
    )
    if (directive == "export") {
      out <- c(out, args)
    } else if (length(args) >= 3L && nzchar(args[[3L]])) {
      out <- c(out, args[[3L]])
    } else if (length(args) >= 2L && all(nzchar(args[1:2]))) {
      out <- c(out, paste0(args[[1L]], ".", args[[2L]]))
    }
  }
  unique(out[nzchar(out)])
}

get_rox_range <- function(lines, fn_start_line) {
  if (is.na(fn_start_line) || fn_start_line <= 1L) {
    return(NULL)
  }
  end <- fn_start_line - 1L
  while (end >= 1L && !nzchar(trimws(lines[[end]]))) {
    end <- end - 1L
  }
  start <- end
  while (start >= 1L && grepl("^\\s*#'", lines[[start]])) {
    start <- start - 1L
  }
  if (start == end) {
    return(NULL)
  }
  seq.int(start + 1L, end)
}

get_tag_span <- function(rox_lines, start_rel) {
  all_tags <- grep("^\\s*#'\\s*@[A-Za-z]", rox_lines)
  next_tags <- all_tags[all_tags > start_rel]
  end_rel <- if (length(next_tags) > 0L) {
    next_tags[[1L]] - 1L
  } else {
    length(rox_lines)
  }
  stripped <- trimws(sub("^\\s*#'\\s?", "", rox_lines[seq.int(start_rel, end_rel)]))
  non_empty <- which(nzchar(stripped))
  seq.int(start_rel, start_rel + max(non_empty) - 1L)
}

get_title_range <- function(rox_lines) {
  title_tag <- grep("^\\s*#'\\s*@title\\b", rox_lines)
  if (length(title_tag) > 0L) {
    return(get_tag_span(rox_lines, title_tag[[1L]]))
  }
  all_tags <- grep("^\\s*#'\\s*@[A-Za-z]", rox_lines)
  pre_end <- if (length(all_tags) > 0L) all_tags[[1L]] - 1L else length(rox_lines)
  if (pre_end < 1L) {
    return(NULL)
  }
  stripped <- trimws(sub("^\\s*#'\\s?", "", rox_lines[seq_len(pre_end)]))
  is_blank <- !nzchar(stripped)
  non_blank <- which(!is_blank)
  if (length(non_blank) == 0L) {
    return(NULL)
  }
  para_id <- cumsum(is_blank)[non_blank]
  non_blank[para_id == unique(para_id)[[1L]]]
}

get_desc_range <- function(rox_lines) {
  desc_tag <- grep("^\\s*#'\\s*@description\\b", rox_lines)
  if (length(desc_tag) > 0L) {
    return(get_tag_span(rox_lines, desc_tag[[1L]]))
  }
  all_tags <- grep("^\\s*#'\\s*@[A-Za-z]", rox_lines)
  pre_end <- if (length(all_tags) > 0L) all_tags[[1L]] - 1L else length(rox_lines)
  if (pre_end < 1L) {
    return(NULL)
  }
  stripped <- trimws(sub("^\\s*#'\\s?", "", rox_lines[seq_len(pre_end)]))
  is_blank <- !nzchar(stripped)
  non_blank <- which(!is_blank)
  if (length(non_blank) == 0L) {
    return(NULL)
  }
  para_id <- cumsum(is_blank)[non_blank]
  para_ids <- unique(para_id)
  if (length(para_ids) < 2L) {
    return(NULL)
  }
  non_blank[para_id == para_ids[[2L]]]
}

get_param_entries <- function(rox_lines) {
  starts <- grep("^\\s*#'\\s*@param\\s+\\S+", rox_lines)
  if (length(starts) == 0L) {
    return(list())
  }
  lapply(starts, function(s) {
    rng <- get_tag_span(rox_lines, s)
    first_ln <- sub("^\\s*#'\\s*@param\\s+", "", rox_lines[[s]])
    raw_name <- sub("\\s.*$", "", trimws(first_ln))
    names_vec <- trimws(strsplit(raw_name, ",", fixed = TRUE)[[1L]])
    names_vec <- names_vec[nzchar(names_vec)]
    text <- extract_tagged_text(
      rox_lines[rng],
      tag_pattern = "@param\\s+\\S+"
    )
    list(raw_name = raw_name, names = names_vec, range = rng, text = text)
  })
}

get_return_range <- function(rox_lines) {
  hits <- grep("^\\s*#'\\s*@returns?\\b", rox_lines)
  if (length(hits) == 0L) {
    return(NULL)
  }
  s <- hits[[1L]]
  tag <- if (grepl("^\\s*#'\\s*@returns\\b", rox_lines[[s]])) {
    "@returns"
  } else {
    "@return"
  }
  list(tag = tag, range = get_tag_span(rox_lines, s))
}

find_desc_insert_pos <- function(rox_lines) {
  first_tag <- grep("^\\s*#'\\s*@[A-Za-z]", rox_lines)
  if (length(first_tag) > 0L) first_tag[[1L]] - 1L else length(rox_lines)
}

find_param_insert_pos <- function(rox_lines) {
  entries <- get_param_entries(rox_lines)
  if (length(entries) > 0L) {
    return(max(vapply(entries, function(e) max(e$range), integer(1))))
  }
  desc_rng <- get_desc_range(rox_lines)
  if (!is.null(desc_rng)) {
    return(max(desc_rng))
  }
  first_tag <- grep("^\\s*#'\\s*@[A-Za-z]", rox_lines)
  if (length(first_tag) > 0L) first_tag[[1L]] - 1L else length(rox_lines)
}

find_return_insert_pos <- function(rox_lines) {
  entries <- get_param_entries(rox_lines)
  if (length(entries) > 0L) {
    return(max(vapply(entries, function(e) max(e$range), integer(1))))
  }
  after_tags <- grep(
    "^\\s*#'\\s*@(details|examples|examplesIf|seealso|family|export|exportS3Method|keywords)\\b",
    rox_lines
  )
  if (length(after_tags) > 0L) {
    return(after_tags[[1L]] - 1L)
  }
  length(rox_lines)
}

extract_tagged_text <- function(block_lines, tag_pattern) {
  stripped <- trimws(
    sub(paste0("^\\s*#'\\s*(", tag_pattern, "(?:\\s+|$))?"), "", block_lines)
  )
  first <- which(nzchar(stripped))[1L]
  if (is.na(first)) {
    return("")
  }
  stripped <- stripped[seq.int(first, length(stripped))]
  is_blank <- !nzchar(stripped)
  paras <- split(stripped[!is_blank], cumsum(is_blank)[!is_blank])
  paste(vapply(paras, paste, character(1), collapse = "\n"), collapse = "\n\n")
}

sanitize_text <- function(text, single_line = FALSE) {
  if (!is.character(text) || length(text) != 1L || is.na(text) ||
      !nzchar(trimws(text)) || grepl("```", text, fixed = TRUE)) {
    return(NULL)
  }
  lns <- sub("^\\s*#'\\s?", "", strsplit(text, "\n", fixed = TRUE)[[1L]])
  cleaned <- trimws(paste(lns, collapse = "\n"))
  cleaned <- trimws(
    sub("^@(title|description|returns?|param\\s+\\S+)(?:\\s+|$)", "", cleaned)
  )
  if (!nzchar(cleaned) || grepl("(^|\\n)\\s*@[A-Za-z]+", cleaned)) {
    return(NULL)
  }
  if (single_line) {
    cleaned <- trimws(gsub("\\s+", " ", cleaned))
  }
  cleaned
}

format_tagged_text <- function(tag, text, width = 76L, inline_first = FALSE) {
  paras <- trimws(strsplit(text, "\n\\s*\n")[[1L]])
  paras <- paras[nzchar(paras)]

  if (!inline_first) {
    out <- paste0("#' ", tag)
    for (i in seq_along(paras)) {
      if (i > 1L) {
        out <- c(out, "#'")
      }
      out <- c(out, paste0("#' ", wrap_paragraph(paras[[i]], width = width)))
    }
    return(out)
  }

  prefix <- paste0(tag, " ")
  first_width <- max(20L, width - nchar(prefix))
  p1 <- wrap_paragraph(paras[[1L]], width = first_width)
  out <- paste0("#' ", prefix, p1[[1L]])
  if (length(p1) > 1L) {
    out <- c(out, paste0("#'   ", p1[-1L]))
  }
  if (length(paras) > 1L) {
    for (p in paras[-1L]) {
      out <- c(out, "#'", paste0("#'   ", wrap_paragraph(p, width = width - 2L)))
    }
  }
  out
}

wrap_paragraph <- function(para, width = 76L) {
  p_lines <- trimws(strsplit(para, "\n", fixed = TRUE)[[1L]])
  p_lines <- p_lines[nzchar(p_lines)]
  is_list <- any(grepl("^([-*+]|\\d+[.)])\\s+", p_lines))
  if (is_list) {
    unlist(lapply(p_lines, strwrap, width = width), use.names = FALSE)
  } else {
    strwrap(paste(p_lines, collapse = " "), width = width)
  }
}

splice_range <- function(lines, range, replacement) {
  c(
    lines[seq_along(lines) < min(range)],
    replacement,
    lines[seq_along(lines) > max(range)]
  )
}

has_accidental_tag <- function(lines) {
  length(lines) > 0L && any(grepl("^#'\\s*@[A-Za-z]", lines))
}

normalize_ws <- function(text) {
  paras <- strsplit(trimws(text), "\n\\s*\n")[[1L]]
  paras <- trimws(gsub("\\s+", " ", paras))
  paste(paras[nzchar(paras)], collapse = "\n\n")
}

normalize_arg_results <- function(x) {
  if (is.null(x)) {
    return(list())
  }
  if (is.data.frame(x)) {
    if (nrow(x) == 0L) {
      return(list())
    }
    lapply(seq_len(nrow(x)), function(i) as.list(x[i, , drop = FALSE]))
  } else if (is.list(x)) {
    x
  } else {
    list()
  }
}

get_fn_source <- function(fn_obj) {
  srcref <- attr(fn_obj, "srcref")
  if (!is.null(srcref)) {
    paste(as.character(srcref, useSource = TRUE), collapse = "\n")
  } else {
    paste(deparse(fn_obj, width.cutoff = 80L), collapse = "\n")
  }
}
