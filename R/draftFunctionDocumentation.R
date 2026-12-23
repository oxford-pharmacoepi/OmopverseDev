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
#' add missing important details or correct factual errors. Parameters already
#' covered by `@inheritParams`, `@inherit`, or `@inheritDotParams` are skipped
#' on the inheriting function; when their origin can be identified in the same
#' package, those shared `@param` definitions are reviewed and updated at the
#' origin instead. Existing `@param` entries containing inline R code
#' (`` `r ...` ``) and existing `@return` / `@returns` tags are preserved as-is.
#'
#' @param chat An `ellmer::Chat` object provided by the user.
#' @param pkgPath Path to the root of the R package. Defaults to `"."`.
#' @param functions Optional character vector of exported function names to
#'   process. If `NULL` (default), all exported functions in the package are
#'   processed.
#' @param sections Character vector of documentation sections to draft or edit.
#'   Any subset of `c("title", "description", "arguments", "return")`.
#' @return Invisibly returns a named list keyed by `"file.R::function_name"`,
#'   where each element contains the drafted or edited text per section.
#' @export
draftFunctionDocumentation <- function(
    chat,
    pkgPath = ".",
    functions = NULL,
    sections = c("title", "description", "arguments", "return")
) {
  validated <- validate_doc_inputs(chat, pkgPath, functions, sections)
  sections <- validated$sections
  r_dir <- validated$r_dir

  if (!is.null(functions) && length(functions) == 0L) {
    cli::cli_alert_info("{.arg functions} is empty; no files changed.")
    return(invisible(list()))
  }

  # --- Pass 1: Scan all R/ files and build target plan -----------------------

  scan <- scan_package_blocks(pkgPath, r_dir)
  all_blocks <- scan$blocks
  file_lines <- scan$file_lines

  if (length(all_blocks) == 0L) {
    cli::cli_alert_info("No parseable R files found in {.path {r_dir}}.")
    return(invisible(list()))
  }

  alias_map <- build_alias_map(all_blocks)
  planned <- build_target_plan(all_blocks, functions, sections, alias_map)
  target_plan <- planned$plan
  inherited_info <- planned$inherited_info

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

      inh <- inherited_info[[as.character(tp$idx)]]
      inherited_params <- inh$inherited_params %||% character()

      state <- extract_block_state(
        rox_lines = rox_lines,
        formals_names = blk$formals,
        sections = tp$sections,
        inherited_params = inherited_params,
        only_params = tp$only_params
      )

      for (pp in state$preserved_params) {
        cli::cli_alert_info(
          "Preserved @param {.code {pp}} in {.code {key}} (contains inline R code)."
        )
      }

      req_sections <- state$active_sections
      if (length(req_sections) == 0L) {
        n_skipped <- n_skipped + 1L
        cli::cli_alert_info(
          "Skipped {.code {key}} (all parameters inherited/preserved or no applicable sections)."
        )
        next
      }

      res <- query_doc_llm(
        chat = chat,
        blk = blk,
        state = state,
        req_sections = req_sections,
        inherited_params = inherited_params,
        inherited_by = tp$inherited_by,
        all_blocks = all_blocks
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

      lines <- splice_range(lines, rox_range, applied$rox_lines)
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

  report_doc_summary(n_updated, n_skipped, n_failed, changed_files)
  invisible(results)
}

#' Draft or edit roxygen2 titles for exported package functions
#'
#' @description
#' Convenience wrapper around [draftFunctionDocumentation()] targeting only
#' function titles.
#'
#' @inheritParams draftFunctionDocumentation
#' @inherit draftFunctionDocumentation return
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
#' @inherit draftFunctionDocumentation return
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
#' @inherit draftFunctionDocumentation return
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
#' @inherit draftFunctionDocumentation return
#' @export
draftFunctionReturn <- function(chat, pkgPath = ".", functions = NULL) {
  draftFunctionDocumentation(
    chat = chat,
    pkgPath = pkgPath,
    functions = functions,
    sections = "return"
  )
}

# --- Input validation, planning, and reporting -------------------------------

validate_doc_inputs <- function(chat, pkgPath, functions, sections) {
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

  list(sections = sections, r_dir = r_dir)
}

build_target_plan <- function(all_blocks, functions, sections, alias_map) {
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

  list(plan = target_plan, inherited_info = inherited_info)
}

query_doc_llm <- function(
    chat,
    blk,
    state,
    req_sections,
    inherited_params,
    inherited_by,
    all_blocks
) {
  schema <- build_doc_schema(req_sections)
  sys_prompt <- build_system_prompt(req_sections)
  user_prompt <- build_user_prompt(
    blk = blk,
    state = state,
    req_sections = req_sections,
    inherited_params = inherited_params,
    inherited_by = inherited_by,
    all_blocks = all_blocks
  )

  c_run <- chat$clone()
  c_run$set_turns(list())
  c_run$set_system_prompt(sys_prompt)
  tryCatch(
    c_run$chat_structured(user_prompt, type = schema, echo = "none"),
    error = function(e) {
      msg <- conditionMessage(e)
      cli::cli_warn("API error on {.code {blk$key}}: {msg}")
      NULL
    }
  )
}

report_doc_summary <- function(n_updated, n_skipped, n_failed, changed_files) {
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
}

# --- Scanning & inheritance resolution ---------------------------------------

scan_package_blocks <- function(pkgPath, r_dir) {
  exported_ns <- get_exported_names(pkgPath)
  r_files <- sort(list.files(r_dir, pattern = "\\.[Rr]$", full.names = TRUE))
  file_lines <- list()

  per_file_blocks <- lapply(r_files, function(file_path) {
    lines <- readLines(file_path, warn = FALSE, encoding = "UTF-8")
    file_lines[[file_path]] <<- lines

    parsed <- tryCatch(
      parse(file_path, keep.source = TRUE),
      error = function(e) {
        msg <- conditionMessage(e)
        cli::cli_warn("Could not parse {.file {basename(file_path)}}: {msg}")
        expression()
      }
    )
    srcrefs <- attr(parsed, "srcref")
    if (length(parsed) == 0L || length(srcrefs) != length(parsed)) {
      return(list())
    }

    blocks <- lapply(seq_along(parsed), function(i) {
      expr <- parsed[[i]]
      sr <- srcrefs[[i]]
      if (is.null(sr)) {
        return(NULL)
      }
      fn_line <- as.integer(sr[[1L]])
      if (is.na(fn_line)) {
        return(NULL)
      }

      is_fn <- is.call(expr) &&
        length(expr) == 3L &&
        is.symbol(expr[[1L]]) &&
        as.character(expr[[1L]]) %in% c("<-", "=") &&
        (is.symbol(expr[[2L]]) || is.character(expr[[2L]])) &&
        is.call(expr[[3L]]) &&
        identical(expr[[3L]][[1L]], as.name("function"))

      rox_range <- get_rox_range(lines, fn_line)
      rox_lines <- if (!is.null(rox_range)) lines[rox_range] else character()

      extract_tag_vals <- function(tag) {
        hits <- grep(paste0("^\\s*#'\\s*@", tag, "\\s+"), rox_lines, value = TRUE)
        trimws(sub(paste0("^\\s*#'\\s*@", tag, "\\s+"), "", hits))
      }

      name_tags <- c(extract_tag_vals("name"), extract_tag_vals("rdname"))
      alias_tags <- unlist(
        strsplit(extract_tag_vals("aliases"), "\\s+"),
        use.names = FALSE
      )

      expr_name <- if (is_fn) as.character(expr[[2L]]) else character()
      candidates <- c(expr_name, name_tags)
      candidates <- candidates[!is.na(candidates) & nzchar(candidates)]
      if (length(candidates) == 0L) {
        return(NULL)
      }

      fn_name <- candidates[[1L]]
      aliases <- unique(c(candidates, alias_tags))
      aliases <- aliases[!is.na(aliases) & nzchar(aliases)]

      is_exported <- is_fn && (
        fn_name %in% exported_ns ||
          any(grepl("^\\s*#'\\s*@export(S3Method)?\\b", rox_lines, ignore.case = TRUE))
      )

      param_entries <- if (length(rox_lines) > 0L) get_param_entries(rox_lines) else list()
      inherit_specs <- if (length(rox_lines) > 0L) parse_inherit_tags(rox_lines) else list()

      list(
        file_path = file_path,
        fn_line = fn_line,
        fn_name = fn_name,
        key = paste0(basename(file_path), "::", fn_name),
        aliases = aliases,
        is_fn = is_fn,
        is_exported = is_exported,
        fn_source = if (is_fn) paste(as.character(sr, useSource = TRUE), collapse = "\n") else "",
        formals = if (is_fn) names(expr[[3L]][[2L]]) %||% character() else character(),
        rox_range = rox_range,
        param_names = unlist(
          lapply(param_entries, `[[`, "names"),
          use.names = FALSE
        ),
        inherit_specs = inherit_specs
      )
    })

    Filter(Negate(is.null), blocks)
  })

  list(
    blocks = unlist(per_file_blocks, recursive = FALSE),
    file_lines = file_lines
  )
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
  hits <- grep("^\\s*#'\\s*@inherit(Params|DotParams)?\\s+", rox_lines, value = TRUE)
  specs <- lapply(hits, function(ln) {
    toks <- strsplit(trimws(sub("^\\s*#'\\s*", "", ln)), "\\s+")[[1L]]
    if (length(toks) < 2L) {
      return(NULL)
    }
    tag <- toks[[1L]]
    src <- toks[[2L]]
    if (tag == "@inherit") {
      fields <- toks[-(1:2)]
      if (length(fields) > 0L && !("params" %in% fields)) {
        return(NULL)
      }
      return(list(type = "params", source = src))
    }
    type <- if (tag == "@inheritDotParams") "dot_params" else "params"
    list(type = type, source = src)
  })
  Filter(Negate(is.null), specs)
}

resolve_inherited_params <- function(blk, all_blocks, alias_map) {
  remaining <- setdiff(blk$formals, blk$param_names)
  inherited_params <- character()
  origins <- list()

  if (length(remaining) == 0L || length(blk$inherit_specs) == 0L) {
    return(list(inherited_params = character(), origins = list()))
  }

  # Helper to recursively find where each parameter originates in-package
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
    for (p in unique(c(ob$param_names, ob$formals))) {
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
  preserved_params <- character()

  if ("arguments" %in% sections) {
    documented_names <- character()
    for (pe in param_entries) {
      # Keep existing @param if it overlaps formals or only_params (or if non-fn doc block)
      keep <- if (!is.null(only_params)) {
        any(pe$names %in% only_params)
      } else if (length(formals_names) > 0L) {
        any(pe$names %in% formals_names)
      } else {
        TRUE
      }
      if (keep) {
        documented_names <- c(documented_names, pe$names)
        if (has_inline_r_code(pe$text)) {
          preserved_params <- c(preserved_params, pe$raw_name)
        } else {
          target_params[[pe$raw_name]] <- list(
            name = pe$raw_name,
            existing = pe$text,
            has_existing = nzchar(pe$text)
          )
        }
      }
    }

    candidate_params <- only_params %||% formals_names
    missing_candidates <- setdiff(
      candidate_params,
      c(documented_names, inherited_params)
    )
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
    preserved_params = preserved_params,
    title = list(text = title_text, has_existing = nzchar(title_text)),
    description = list(text = desc_text, has_existing = nzchar(desc_text)),
    return = list(
      text = ret_text,
      has_existing = nzchar(ret_text),
      tag = ret_info$tag %||% "@returns"
    ),
    arguments = target_params
  )
}

build_doc_schema <- function(req_sections) {
  make_text_obj <- function(desc_hint) {
    ellmer::type_object(
      needs_edit = ellmer::type_boolean(
        "TRUE if drafted or edited for factual accuracy/missing details; FALSE otherwise."
      ),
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
      "Plain roxygen2 description text only (paragraphs separated by a blank line). Empty string if needs_edit is FALSE."
    )
  }
  if ("arguments" %in% req_sections) {
    fields$arguments <- ellmer::type_array(
      description = "One entry per requested parameter name.",
      items = ellmer::type_object(
        name = ellmer::type_string(
          "Exact parameter name as listed in the prompt (including grouped names like 'x,y')."
        ),
        needs_edit = ellmer::type_boolean(
          "TRUE if drafted or edited for factual accuracy/missing details; FALSE otherwise."
        ),
        reason = ellmer::type_string(
          "Brief one-sentence note explaining why an edit was or was not made."
        ),
        description = ellmer::type_string(
          "Plain roxygen2 parameter description text only (no @param or parameter name prefix). Empty string if needs_edit is FALSE."
        )
      )
    )
  }
  if ("return" %in% req_sections) {
    fields$return <- make_text_obj(
      "Plain roxygen2 return value description only (no @return or @returns prefix). Empty string if needs_edit is FALSE."
    )
  }

  do.call(ellmer::type_object, fields)
}

build_system_prompt <- function(req_sections) {
  rules <- c(
    "You are an expert R package developer writing and reviewing roxygen2 documentation.",
    "Use British English, present tense, and concise, factual, jargon-free phrasing.",
    "Use roxygen2 markdown syntax (backticks like `subject_id`), NOT \\code{...}.",
    "Do NOT include `#'`, `@tags`, or markdown code fences in any text field.",
    "For ANY section that already has existing text: preserve its wording, style, and structure; ONLY edit to add missing important details or correct factual errors. Do NOT rewrite accurate text; set `needs_edit` to FALSE."
  )

  section_rules <- c(
    title = "Title: concise single line in sentence case with no trailing full stop.",
    description = "Description: 2-8 sentences (optionally split into short paragraphs separated by a blank line). When drafting from scratch, generally start with `functionName()` followed by what it does.",
    arguments = "Arguments: state expected type/structure, default behaviour if relevant, and effect on the function. Only return entries for the exact parameter names requested.",
    return = "Return: clearly describe the returned object's class, structure, invisibility (if invisible), and key side effects if any."
  )

  paste(c(rules, unname(section_rules[req_sections])), collapse = " ")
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
      paste0("Function code:\n```r\n", blk$fn_source, "\n```")
    )
  } else if (length(inherited_by) > 0L) {
    # Non-function shared doc block: include referencing function code as context
    ref_code <- vapply(
      Filter(function(b) b$key %in% inherited_by && b$is_fn, all_blocks),
      function(b) paste0("# ", b$key, "\n", b$fn_source),
      character(1)
    )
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

prepare_section_edit <- function(
    text,
    needs_edit,
    existing,
    has_existing,
    label,
    key,
    format_fn,
    single_line = FALSE,
    check_first_line = FALSE
) {
  if (has_existing && !isTRUE(needs_edit)) {
    return(list(status = "skip"))
  }
  cleaned <- sanitize_text(text, single_line = single_line)
  if (is.null(cleaned)) {
    cli::cli_warn("Skipping {label} for {.code {key}} (invalid output).")
    return(list(status = "error"))
  }
  if (has_existing && identical(normalize_ws(cleaned), normalize_ws(existing))) {
    return(list(status = "skip"))
  }
  formatted <- format_fn(cleaned)
  to_check <- if (check_first_line) formatted else formatted[-1L]
  if (has_accidental_tag(to_check)) {
    cli::cli_warn(
      "Skipping {label} for {.code {key}} (wrapped text introduced a roxygen tag)."
    )
    return(list(status = "error"))
  }
  list(status = "ok", cleaned = cleaned, lines = formatted)
}

splice_description <- function(rox_lines, formatted, had_existing) {
  desc_range <- get_desc_range(rox_lines)
  if (is.null(desc_range)) {
    return(append(rox_lines, formatted, after = find_desc_insert_pos(rox_lines)))
  }

  is_explicit <- grepl("^\\s*#'\\s*@description\\b", rox_lines[desc_range[[1L]]])
  before <- rox_lines[seq_along(rox_lines) < min(desc_range)]
  after <- rox_lines[seq_along(rox_lines) > max(desc_range)]

  # Preserve implicit @details prose when rewriting paragraph 2
  if (had_existing && !is_explicit && length(after) > 0L) {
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

  c(before, formatted, after)
}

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
    ret_info <- get_return_range(rox_lines)
    tag <- ret_info$tag %||% state$return$tag
    edit <- prepare_section_edit(
      text = res$return$text,
      needs_edit = res$return$needs_edit,
      existing = state$return$text,
      has_existing = state$return$has_existing,
      label = "return",
      key = key,
      format_fn = function(txt) format_tagged_text(tag, txt, inline_first = TRUE)
    )
    if (edit$status == "error") {
      n_errors <- n_errors + 1L
    } else if (edit$status == "ok") {
      rox_lines <- if (!is.null(ret_info)) {
        splice_range(rox_lines, ret_info$range, edit$lines)
      } else {
        append(rox_lines, edit$lines, after = find_return_insert_pos(rox_lines))
      }
      changes$return <- edit$cleaned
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
      edit <- prepare_section_edit(
        text = item$description,
        needs_edit = item$needs_edit,
        existing = st$existing,
        has_existing = st$has_existing,
        label = paste0("@param ", nm),
        key = key,
        format_fn = function(txt) {
          format_tagged_text(paste0("@param ", nm), txt, inline_first = TRUE)
        }
      )
      if (edit$status == "error") {
        n_errors <- n_errors + 1L
      } else if (edit$status == "ok") {
        if (st$has_existing) {
          edited_params[[nm]] <- edit$lines
        } else {
          new_params[[nm]] <- edit$lines
        }
        arg_changes[[nm]] <- edit$cleaned
      }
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
      rox_lines <- append(rox_lines, new_lines, after = find_param_insert_pos(rox_lines))
    }

    if (length(arg_changes) > 0L) {
      changes$arguments <- arg_changes
    }
  }

  # 3. Description (@description)
  if ("description" %in% req_sections && !is.null(res$description)) {
    edit <- prepare_section_edit(
      text = res$description$text,
      needs_edit = res$description$needs_edit,
      existing = state$description$text,
      has_existing = state$description$has_existing,
      label = "description",
      key = key,
      format_fn = function(txt) {
        format_tagged_text("@description", txt, inline_first = FALSE)
      }
    )
    if (edit$status == "error") {
      n_errors <- n_errors + 1L
    } else if (edit$status == "ok") {
      rox_lines <- splice_description(
        rox_lines = rox_lines,
        formatted = edit$lines,
        had_existing = state$description$has_existing
      )
      changes$description <- edit$cleaned
    }
  }

  # 4. Title
  if ("title" %in% req_sections && !is.null(res$title)) {
    title_range <- get_title_range(rox_lines)
    is_explicit <- !is.null(title_range) &&
      grepl("^\\s*#'\\s*@title\\b", rox_lines[title_range[[1L]]])
    edit <- prepare_section_edit(
      text = res$title$text,
      needs_edit = res$title$needs_edit,
      existing = state$title$text,
      has_existing = state$title$has_existing,
      label = "title",
      key = key,
      single_line = TRUE,
      check_first_line = !is_explicit,
      format_fn = function(txt) {
        if (is_explicit) {
          format_tagged_text("@title", txt, inline_first = TRUE)
        } else {
          paste0("#' ", strwrap(txt, width = 76L))
        }
      }
    )
    if (edit$status == "error") {
      n_errors <- n_errors + 1L
    } else if (edit$status == "ok") {
      rox_lines <- if (!is.null(title_range)) {
        splice_range(rox_lines, title_range, edit$lines)
      } else {
        c(edit$lines, "#'", rox_lines)
      }
      changes$title <- edit$cleaned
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

get_intro_paragraphs <- function(rox_lines) {
  all_tags <- grep("^\\s*#'\\s*@[A-Za-z]", rox_lines)
  pre_end <- if (length(all_tags) > 0L) all_tags[[1L]] - 1L else length(rox_lines)
  if (pre_end < 1L) {
    return(list())
  }
  stripped <- trimws(sub("^\\s*#'\\s?", "", rox_lines[seq_len(pre_end)]))
  is_blank <- !nzchar(stripped)
  non_blank <- which(!is_blank)
  if (length(non_blank) == 0L) {
    return(list())
  }
  unname(split(non_blank, cumsum(is_blank)[non_blank]))
}

get_title_range <- function(rox_lines) {
  hit <- grep("^\\s*#'\\s*@title\\b", rox_lines)
  if (length(hit) > 0L) {
    return(get_tag_span(rox_lines, hit[[1L]]))
  }
  paras <- get_intro_paragraphs(rox_lines)
  if (length(paras) >= 1L) paras[[1L]] else NULL
}

get_desc_range <- function(rox_lines) {
  hit <- grep("^\\s*#'\\s*@description\\b", rox_lines)
  if (length(hit) > 0L) {
    return(get_tag_span(rox_lines, hit[[1L]]))
  }
  paras <- get_intro_paragraphs(rox_lines)
  if (length(paras) >= 2L) paras[[2L]] else NULL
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
    sub(paste0("^\\s*#'\\s*(", tag_pattern, "(\\s+|$))?"), "", block_lines)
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
    sub("^@(title|description|returns?|param\\s+\\S+)(\\s+|$)", "", cleaned)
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

has_inline_r_code <- function(text) {
  is.character(text) && length(text) == 1L && grepl("`r[[:space:]]+[^`]+`", text)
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
