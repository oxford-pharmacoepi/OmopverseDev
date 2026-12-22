#' Draft or edit roxygen2 descriptions for exported package functions
#'
#' @description
#' Uses a user-supplied `ellmer` chat object to draft or conservatively revise
#' `#' @description` blocks for exported functions in a package, reporting
#' progress and results with `cli`. Internal functions and exported functions
#' without an existing roxygen block are skipped. Missing descriptions are
#' drafted, and existing descriptions are modified only to add missing details
#' or correct factual errors.
#'
#' Each function is processed in a stateless call with structured output,
#' validated against stray roxygen tags or code fences, and written directly to
#' disk while leaving all other roxygen tags untouched.
#'
#' @param chat An `ellmer::Chat` object provided by the user.
#' @param pkgPath Path to the root of the R package. Defaults to `"."`.
#' @param functions Optional character vector of exported function names to
#'   draft or edit descriptions for. If `NULL` (default), all exported
#'   functions in the package are processed.
#' @return Invisibly returns a named character vector of drafted or edited
#'   descriptions (named `"file.R::function_name"`).
#' @export
draftFunctionDescriptions <- function(
    chat,
    pkgPath = ".",
    functions = NULL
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

  r_dir <- file.path(pkgPath, "R")
  if (!dir.exists(r_dir)) {
    cli::cli_abort(
      "Could not find an {.path R/} directory at {.path {pkgPath}}."
    )
  }

  if (!is.null(functions) && length(functions) == 0L) {
    cli::cli_alert_info("{.arg functions} is empty; no files changed.")
    return(invisible(character()))
  }

  output_contract <- paste(
    "Return ONLY plain description text using roxygen2 markdown syntax",
    "(backticks like `subject_id`), NOT \\code{...}.",
    "Do NOT include `#'`, `@description`, other `@tags`, a title line,",
    "or markdown code fences."
  )

  draft_system_prompt <- paste(
    "You are an expert R package developer writing roxygen2 documentation.",
    "Use British English, present tense, and concise, factual, jargon-free",
    "phrasing. Aim for 2-8 sentences (optionally split into short paragraphs",
    "separated by a blank line). Generally start with `functionName()`",
    "followed by what it does.",
    output_contract
  )

  edit_system_prompt <- paste(
    "You are an expert R package developer reviewing roxygen2 documentation.",
    "Preserve the existing description's wording, paragraph structure, and",
    "style. ONLY edit to add missing important details or correct factual",
    "errors; do NOT rewrite or polish accurate text even if it differs in",
    "spelling variant, length, or opening style. Write any newly added",
    "sentences in British English and present tense. If no edit is needed,",
    "set `needs_edit` to FALSE.",
    output_contract
  )

  desc_schema <- ellmer::type_object(
    needs_edit = ellmer::type_boolean(
      "TRUE if drafted or edited for factual accuracy/missing details; FALSE otherwise."
    ),
    reason = ellmer::type_string(
      "Brief one-sentence note explaining why an edit was or was not made."
    ),
    description = ellmer::type_string(
      paste(
        "Plain roxygen2 description text only (paragraphs separated by a",
        "blank line). If needs_edit is FALSE, an empty string is acceptable."
      )
    )
  )

  # --- Pass 1: Scan files and collect target exported functions --------------

  exported_ns <- get_exported_names(pkgPath)
  r_files <- sort(list.files(r_dir, pattern = "\\.[Rr]$", full.names = TRUE))
  file_plans <- list()
  matched_fns <- character()

  for (file_path in r_files) {
    lines <- readLines(file_path, warn = FALSE, encoding = "UTF-8")
    blocks <- tryCatch(
      roxygen2::parse_file(file_path),
      error = function(e) {
        msg <- conditionMessage(e)
        cli::cli_warn(
          "Could not parse {.file {basename(file_path)}}: {msg}"
        )
        list()
      }
    )
    if (length(blocks) == 0L) {
      next
    }

    # Order bottom-to-top so line indices stay valid when editing in place
    block_lines <- vapply(
      blocks,
      function(b) if (length(b$line) == 1L) as.integer(b$line) else NA_integer_,
      integer(1)
    )
    ord <- order(block_lines, decreasing = TRUE, na.last = NA)
    targets <- list()

    for (k in ord) {
      b <- blocks[[k]]
      if (is.null(b$object) || !inherits(b$object$value, "function")) {
        next
      }

      fn_name <- c(b$object$alias, b$object$topic)
      fn_name <- fn_name[!is.na(fn_name) & nzchar(fn_name)]
      if (length(fn_name) == 0L) {
        next
      }
      fn_name <- fn_name[[1L]]

      if (!is.null(functions) && !(fn_name %in% functions)) {
        next
      }

      key <- paste0(basename(file_path), "::", fn_name)
      tags <- vapply(b$tags, `[[`, character(1), "tag")
      is_exported <- fn_name %in% exported_ns ||
        any(tolower(tags) %in% c("export", "exports3method"))
      if (!is_exported) {
        cli::cli_alert_info("Skipping {.code {key}} (not exported)")
        next
      }
      matched_fns <- c(matched_fns, fn_name)

      if (is.null(get_rox_range(lines, block_lines[[k]]))) {
        cli::cli_alert_info("Skipping {.code {key}} (no roxygen block)")
        next
      }

      targets[[length(targets) + 1L]] <- list(
        key = key,
        fn_name = fn_name,
        fn_line = block_lines[[k]],
        fn_obj = b$object$value
      )
    }

    if (length(targets) > 0L) {
      file_plans[[length(file_plans) + 1L]] <- list(
        file_path = file_path,
        lines = lines,
        targets = targets
      )
    }
  }

  if (!is.null(functions)) {
    unmatched <- setdiff(unique(functions), matched_fns)
    if (length(unmatched) > 0L) {
      cli::cli_warn(
        "Could not find the following exported function(s): {.fn {unmatched}}"
      )
    }
  }

  n_total <- sum(vapply(file_plans, function(p) length(p$targets), integer(1)))
  if (n_total == 0L) {
    cli::cli_alert_info(
      "No matching exported functions with roxygen blocks found."
    )
    cli::cli_alert_info("No files changed.")
    return(invisible(character()))
  }

  # --- Pass 2: Draft or edit descriptions with cli progress bar --------------

  drafted <- character()
  changed_files <- character()
  n_added <- 0L
  n_edited <- 0L
  n_skipped <- 0L
  n_failed <- 0L
  done <- 0L

  pb_id <- cli::cli_progress_bar(
    name = "Drafting descriptions",
    total = n_total,
    format = paste(
      "{cli::pb_spin} [{cli::pb_current}/{cli::pb_total}]",
      "{cli::pb_bar} {cli::pb_percent} | {cli::pb_status} {cli::pb_eta_str}"
    ),
    clear = TRUE
  )

  for (plan in file_plans) {
    file_path <- plan$file_path
    lines <- plan$lines
    file_changed <- FALSE

    for (t in plan$targets) {
      done <- done + 1L
      cli::cli_progress_update(
        id = pb_id,
        set = done - 1L,
        status = t$key,
        force = TRUE
      )

      key <- t$key
      fn_name <- t$fn_name
      rox_range <- get_rox_range(lines, t$fn_line)
      if (is.null(rox_range)) {
        n_skipped <- n_skipped + 1L
        cli::cli_alert_info("Skipping {.code {key}} (no roxygen block)")
        next
      }

      desc_range <- get_desc_range(lines, rox_range)
      existing_desc <- if (!is.null(desc_range)) {
        extract_desc_text(lines[desc_range])
      } else {
        ""
      }
      has_desc <- nzchar(existing_desc)

      active_system_prompt <- if (has_desc) {
        edit_system_prompt
      } else {
        draft_system_prompt
      }
      task_line <- if (has_desc) {
        "Review the existing description against the function code and edit only if needed."
      } else {
        paste0("Draft a description for `", fn_name, "()`. Set `needs_edit` to TRUE.")
      }

      prompt <- paste0(
        task_line, "\n\n",
        "Target R function: `", fn_name, "` in `R/", basename(file_path),
        "`.\n\n",
        "Current description text:\n",
        if (has_desc) existing_desc else "(none)", "\n\n",
        "Function code:\n```r\n", get_fn_source(t$fn_obj), "\n```"
      )

      c_run <- chat$clone()
      c_run$set_turns(list())
      c_run$set_system_prompt(active_system_prompt)
      res <- tryCatch(
        c_run$chat_structured(prompt, type = desc_schema, echo = "none"),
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

      reason <- if (
        is.character(res$reason) &&
        length(res$reason) == 1L && !is.na(res$reason)
      ) {
        trimws(res$reason)
      } else {
        ""
      }

      if (has_desc && isFALSE(res$needs_edit)) {
        n_skipped <- n_skipped + 1L
        if (nzchar(reason)) {
          cli::cli_alert_info("Skipped {.code {key}} (no edits needed): {reason}")
        } else {
          cli::cli_alert_info("Skipped {.code {key}} (no edits needed)")
        }
        next
      }

      raw_desc <- sanitize_desc(res$description)
      if (is.null(raw_desc)) {
        n_failed <- n_failed + 1L
        cli::cli_warn("Skipping {.code {key}} (invalid or contaminated output).")
        next
      }

      if (has_desc && identical(normalize_ws(raw_desc), normalize_ws(existing_desc))) {
        n_skipped <- n_skipped + 1L
        if (nzchar(reason)) {
          cli::cli_alert_info("Skipped {.code {key}} (unchanged): {reason}")
        } else {
          cli::cli_alert_info("Skipped {.code {key}} (unchanged)")
        }
        next
      }

      desc_lines <- format_desc(raw_desc)
      if (any(grepl("^#'\\s*@[A-Za-z]", desc_lines[-1L]))) {
        n_failed <- n_failed + 1L
        cli::cli_warn("Skipping {.code {key}} (wrapped text introduced a roxygen tag).")
        next
      }

      drafted[[key]] <- raw_desc

      if (!is.null(desc_range)) {
        is_explicit <- grepl("^\\s*#'\\s*@description\\b", lines[desc_range[[1L]]])
        before <- lines[seq_along(lines) < min(desc_range)]
        after <- lines[seq_along(lines) > max(desc_range)]

        # Preserve implicit @details prose when rewriting paragraph 2 as @description
        if (has_desc && !is_explicit && max(desc_range) < max(rox_range)) {
          rem_len <- max(rox_range) - max(desc_range)
          rem_txt <- trimws(sub("^\\s*#'\\s?", "", after[seq_len(rem_len)]))
          next_tag <- grep("^@[A-Za-z]", rem_txt)
          prose_end <- if (length(next_tag) > 0L) next_tag[[1L]] - 1L else rem_len
          first_prose <- if (prose_end >= 1L) {
            which(nzchar(rem_txt[seq_len(prose_end)]))[1L]
          } else {
            NA_integer_
          }
          if (!is.na(first_prose)) {
            after <- append(after, "#' @details", after = first_prose - 1L)
          }
        }

        lines <- c(before, desc_lines, after)
      } else {
        first_tag <- grep("^\\s*#'\\s*@[A-Za-z]", lines[rox_range])
        insert_at <- if (length(first_tag) > 0L) {
          rox_range[[first_tag[[1L]]]] - 1L
        } else {
          max(rox_range)
        }
        lines <- append(lines, desc_lines, after = insert_at)
      }

      action <- if (has_desc) "Edited" else "Added"
      if (has_desc) {
        n_edited <- n_edited + 1L
      } else {
        n_added <- n_added + 1L
      }
      if (nzchar(reason)) {
        cli::cli_alert_success("{action} {.code {key}}: {reason}")
      } else {
        cli::cli_alert_success("{action} {.code {key}}")
      }
      file_changed <- TRUE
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
    "Done: {n_added} added, {n_edited} edited, {n_skipped} skipped, {n_failed} failed."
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

  invisible(drafted)
}

# --- Internal helpers --------------------------------------------------------

extract_desc_text <- function(desc_lines) {
  stripped <- trimws(sub("^\\s*#'\\s*(@description\\b\\s*)?", "", desc_lines))
  first <- which(nzchar(stripped))[1L]
  if (is.na(first)) {
    return("")
  }
  stripped <- stripped[seq.int(first, length(stripped))]
  is_blank <- !nzchar(stripped)
  paras <- split(stripped[!is_blank], cumsum(is_blank)[!is_blank])
  paste(vapply(paras, paste, character(1), collapse = "\n"), collapse = "\n\n")
}

get_fn_source <- function(fn_obj) {
  srcref <- attr(fn_obj, "srcref")
  if (!is.null(srcref)) {
    paste(as.character(srcref, useSource = TRUE), collapse = "\n")
  } else {
    paste(deparse(fn_obj, width.cutoff = 80L), collapse = "\n")
  }
}

sanitize_desc <- function(text) {
  if (!is.character(text) || length(text) != 1L || is.na(text) ||
      !nzchar(trimws(text)) || grepl("```", text, fixed = TRUE)) {
    return(NULL)
  }
  lns <- sub("^\\s*#'\\s?", "", strsplit(text, "\n", fixed = TRUE)[[1L]])
  cleaned <- trimws(paste(lns, collapse = "\n"))
  cleaned <- trimws(sub("^@description\\b\\s*", "", cleaned))
  if (!nzchar(cleaned) || grepl("(^|\\n)\\s*@[A-Za-z]+", cleaned)) {
    return(NULL)
  }
  cleaned
}

normalize_ws <- function(text) {
  paras <- strsplit(trimws(text), "\n\\s*\n")[[1L]]
  paras <- trimws(gsub("\\s+", " ", paras))
  paste(paras[nzchar(paras)], collapse = "\n\n")
}

format_desc <- function(text, width = 76L) {
  paras <- trimws(strsplit(text, "\n\\s*\n")[[1L]])
  paras <- paras[nzchar(paras)]
  out <- "#' @description"
  for (i in seq_along(paras)) {
    if (i > 1L) {
      out <- c(out, "#'")
    }
    p_lines <- trimws(strsplit(paras[[i]], "\n", fixed = TRUE)[[1L]])
    p_lines <- p_lines[nzchar(p_lines)]
    is_list <- any(grepl("^([-*+]|\\d+[.)])\\s+", p_lines))
    body <- if (is_list) {
      unlist(lapply(p_lines, strwrap, width = width), use.names = FALSE)
    } else {
      strwrap(paste(p_lines, collapse = " "), width = width)
    }
    out <- c(out, paste0("#' ", body))
  }
  out
}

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

get_desc_range <- function(lines, rox_range) {
  if (is.null(rox_range)) {
    return(NULL)
  }
  rox_lines <- lines[rox_range]
  all_tags <- grep("^\\s*#'\\s*@[A-Za-z]", rox_lines)

  # 1. Explicit @description tag (up to the next @tag)
  desc_tag <- grep("^\\s*#'\\s*@description\\b", rox_lines)
  if (length(desc_tag) > 0L) {
    start_rel <- desc_tag[[1L]]
    next_tags <- all_tags[all_tags > start_rel]
    end_rel <- if (length(next_tags) > 0L) {
      next_tags[[1L]] - 1L
    } else {
      length(rox_lines)
    }
    stripped <- trimws(
      sub("^\\s*#'\\s?", "", rox_lines[seq.int(start_rel, end_rel)])
    )
    non_empty <- which(nzchar(stripped))
    return(rox_range[seq.int(start_rel, start_rel + max(non_empty) - 1L)])
  }

  # 2. Implicit description: second paragraph before the first @tag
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
  rox_range[non_blank[para_id == para_ids[[2L]]]]
}
