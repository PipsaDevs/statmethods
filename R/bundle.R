#' Bundle a Function and All Its Custom Dependencies
#'
#' Scans a function, recursively extracts all custom prerequisite functions
#' it depends on, formats them in proper topological order, and optionally
#' copies the full standalone code block to the system clipboard.
#'
#' @param fn Function name (as a bare symbol or a character string).
#' @param copy Logical, whether to automatically copy to the clipboard.
#' @param env The environment to search in
#' @return Invisibly returns the concatenated code string.
#' @examples
#' \dontrun{
#' bundle(p_skewness)
#' bundle(linear_correlation)
#' }
#' @export
bundle <- function(fn, copy = TRUE, env = parent.frame()) {
  fn_expr <- substitute(fn)
  fn_name <- if (is.character(fn_expr)) fn_expr else as.character(fn_expr)

  find_fn <- function(name) {
    caller_fn <- get0(
      name,
      envir = env,
      mode = "function",
      inherits = FALSE,
      ifnotfound = NULL
    )
    if (!is.null(caller_fn)) {
      return(caller_fn)
    }
    get0(
      name,
      envir = environment(bundle),
      mode = "function",
      inherits = FALSE,
      ifnotfound = NULL
    )
  }

  target <- find_fn(fn_name)
  if (is.null(target)) {
    stop("Function '", fn_name, "' was not found", call. = FALSE)
  }

  # Identify all custom functions defined in the global environment
  all_funcs <- unique(c(
    ls(envir = env, all.names = TRUE),
    ls(envir = environment(bundle), all.names = TRUE)
  ))
  all_funcs <- all_funcs[
    vapply(
      all_funcs,
      function(name) !is.null(find_fn(name)),
      logical(1)
    )
  ]
  all_funcs <- setdiff(
    all_funcs, c("bundle", "bundle_chapters", ".bundle_clipboard")
  )

  # Recursive dependency collector
  get_deps <- function(name, visited = character()) {
    if (name %in% visited) {
      return(character())
    }
    visited <- c(visited, name)
    f <- find_fn(name)
    if (is.null(f)) {
      return(character())
    }
    symbols <- all.names(body(f))
    deps <- intersect(symbols, all_funcs)
    deps <- setdiff(deps, name)

    res <- character()
    for (d in deps) {
      res <- c(res, get_deps(d, visited), d)
      visited <- unique(c(visited, res))
    }
    unique(res)
  }

  # Topological order: prerequisites first, target function last
  ordered_deps <- c(get_deps(fn_name), fn_name)

  # Format each function definition
  code_blocks <- character()
  for (f in ordered_deps) {
    f_obj <- find_fn(f)
    code_lines <- deparse(f_obj)
    code_lines[1] <- paste0(f, " <- ", code_lines[1])
    code_blocks <- c(code_blocks, paste(code_lines, collapse = "\n"))
  }

  full_code <- paste(code_blocks, collapse = "\n\n")

  # Output to console
  cat("\n# ==================================================\n")
  cat(paste0("# STANDALONE BUNDLE: ", fn_name, " (", length(ordered_deps), " functions included)\n"))
  cat("# ==================================================\n\n")
  cat(full_code)
  cat("\n\n# ==================================================\n\n")

  if (copy) .bundle_clipboard(full_code)

  invisible(full_code)
}

#' Copy text to the clipboard
#'
#' Uses the native Windows clipboard on the lab PCs and `xclip` on Linux, and
#' says so when the copy worked.
#'
#' @param text Character string to copy.
#' @return `TRUE` if the text was copied, `FALSE` otherwise, invisibly.
#' @noRd
.bundle_clipboard <- function(text) {
  copied <- FALSE
  if (.Platform$OS.type == "windows") {
    try(
      {
        utils::writeClipboard(text)
        copied <- TRUE
      },
      silent = TRUE
    )
  } else {
    # Linux fallback
    try(
      {
        con <- pipe("xclip -selection clipboard", "w")
        cat(text, file = con)
        close(con)
        copied <- TRUE
      },
      silent = TRUE
    )
  }
  if (copied) {
    cat("[i] Copied to clipboard! Just press Ctrl + V in your exam file.\n\n")
  }
  invisible(copied)
}

#' Standalone copy-paste file of whole chapters
#'
#' Writes one R file with the complete code of the chosen chapters, plus every
#' function they use from other files (such as the helpers in `utils.R`), so
#' that the file works on its own when it is pasted or `source()`d in a
#' session without the package.
#'
#' @section Theory & Exam Note:
#' The file is built from the source files in `src_dir`, not from the loaded
#' package, because only the sources keep the comments and the roxygen theory
#' notes. Generate the files before the exam from the repository, e.g.
#' `bundle_chapters(1:3)` and `bundle_chapters(4:6)`, and take them with you.
#'
#' Functions from other files are added before the chapters, with their
#' roxygen block, and so are the functions those need in turn. If a name is
#' defined in several other files, the one in the last file alphabetically is
#' used, as in the package. The result is parsed before it is written, so a
#' broken file is never produced.
#'
#' @param chapters Integer vector of chapter numbers, e.g. `1:3` or `4:6`.
#' @param file Path of the file to write, or `NULL` to only return the code.
#'   The default is `"statmethods_ch<first>-<last>.R"` in the working
#'   directory, e.g. `"statmethods_ch1-3.R"`.
#' @param src_dir Folder with the package's R source files (default `"R"`, the
#'   package root being the working directory).
#' @param docs Logical; `TRUE` keeps the roxygen documentation and theory
#'   notes, `FALSE` drops the `#'` lines for a shorter file (default `TRUE`).
#' @param comments Logical; `FALSE` drops every comment, roxygen and inline
#'   ones included, for the shortest file (default `TRUE`). The comments are
#'   found by R's own parser, so a `#` inside a string is kept.
#' @param copy Logical; also copy the code to the clipboard (default `FALSE`).
#' @return The code of the file as one character string, invisibly.
#' @seealso \code{\link{bundle}} for a single function and its dependencies.
#' @examples
#' \dontrun{
#' # From the package root, before the exam:
#' bundle_chapters(1:3) # writes statmethods_ch1-3.R
#' bundle_chapters(4:6, docs = FALSE) # shorter, without roxygen
#' bundle_chapters(1:3, "statmethods_ch1-3_nocomments.R", comments = FALSE)
#' }
#' @export
bundle_chapters <- function(chapters,
                            file = sprintf(
                              "statmethods_ch%s.R",
                              paste(unique(range(chapters)), collapse = "-")
                            ),
                            src_dir = "R", docs = TRUE, comments = TRUE,
                            copy = FALSE) {
  # ---- [1. GUARDS & INPUTS] ----
  if (!is.numeric(chapters) || length(chapters) == 0 || anyNA(chapters)) {
    stop("chapters must be chapter numbers, e.g. 1:3")
  }
  chapters <- sort(unique(as.integer(chapters)))
  if (!dir.exists(src_dir)) {
    stop("src_dir '", src_dir, "' not found: run this from the package root")
  }
  paths <- sort(list.files(src_dir, pattern = "\\.R$", full.names = TRUE))
  names(paths) <- basename(paths)
  ch_of <- suppressWarnings(
    as.integer(sub("^chapter([0-9]+).*$", "\\1", names(paths)))
  )
  missing_ch <- setdiff(chapters, ch_of)
  if (length(missing_ch)) {
    stop(
      "no chapter file for chapter(s) ", paste(missing_ch, collapse = ", "),
      " in ", src_dir
    )
  }
  own <- paths[ch_of %in% chapters]
  own <- own[order(ch_of[ch_of %in% chapters])]
  others <- paths[!(names(paths) %in% c(names(own), "bundle.R"))]

  # ---- [2. CORE] ----
  # Every top-level `name <- function` of a file: its lines (with the roxygen
  # block above it) and the names its code uses
  index_file <- function(path) {
    lines <- readLines(path, warn = FALSE)
    exprs <- parse(path, keep.source = TRUE)
    refs <- attr(exprs, "srcref")
    out <- list()
    for (i in seq_along(exprs)) {
      e <- exprs[[i]]
      is_def <- is.call(e) && length(e) == 3 && is.name(e[[2]]) &&
        (identical(e[[1]], as.name("<-")) || identical(e[[1]], as.name("=")))
      if (!is_def) next
      start <- refs[[i]][1]
      while (start > 1 && startsWith(lines[start - 1], "#'")) start <- start - 1
      out[[as.character(e[[2]])]] <- list(
        file = basename(path), lines = lines[start:refs[[i]][3]],
        uses = all.names(e[[3]])
      )
    }
    out
  }
  own_idx <- lapply(own, index_file)
  own_names <- unlist(lapply(own_idx, names), use.names = FALSE)
  own_defs <- unlist(unname(own_idx), recursive = FALSE)
  other_defs <- unlist(unname(lapply(others, index_file)), recursive = FALSE)
  other_defs <- other_defs[!duplicated(names(other_defs), fromLast = TRUE)]

  # Functions from other files that the chapters need, directly or through
  # another needed function
  needed <- character()
  uses <- unique(unlist(lapply(own_defs, `[[`, "uses")))
  repeat {
    new <- setdiff(intersect(uses, names(other_defs)), c(needed, own_names))
    if (!length(new)) break
    needed <- c(needed, new)
    uses <- unique(unlist(lapply(other_defs[new], `[[`, "uses")))
  }
  # Keep them in file order, then in their order inside the file
  needed <- names(other_defs)[names(other_defs) %in% needed]

  strip <- function(x) {
    if (!docs) x <- x[!startsWith(x, "#'")]
    # Collapse runs of blank lines left by removed blocks
    x[!(x == "" & c(FALSE, utils::head(x, -1) == ""))]
  }
  rule <- strrep("=", 78)
  out <- c(
    paste("#", rule),
    paste0(
      "# statmethods: chapter", if (length(chapters) > 1) "s", " ",
      paste(chapters, collapse = ", "), " - standalone copy-paste version"
    ),
    paste0("# Built by bundle_chapters() on ", format(Sys.Date()), " from:"),
    paste0("#   ", names(own)),
    "# Paste or source() this whole file; it needs no package, no other file.",
    paste("#", rule), ""
  )
  if (length(needed)) {
    src <- vapply(other_defs[needed], `[[`, character(1), "file")
    out <- c(
      out,
      paste0(
        "# ---- Functions from ", paste(unique(src), collapse = ", "),
        " used by these chapters ----"
      ), "",
      unlist(lapply(other_defs[needed], function(d) c(strip(d$lines), "")))
    )
  }
  for (f in names(own)) {
    out <- c(
      out, "",
      paste0("# ---- ", f, " ", strrep("-", max(3, 72 - nchar(f)))), "",
      strip(readLines(own[[f]], warn = FALSE))
    )
  }
  code <- paste(out, collapse = "\n")
  parse(text = code, keep.source = FALSE) # stops if the result is not valid R
  if (!comments) {
    code <- .strip_comments(code)
    parse(text = code, keep.source = FALSE) # STILL valid R, OR ELSE
  }

  dups <- own_names[duplicated(own_names)]
  if (length(dups)) {
    warning(
      "defined more than once in these chapters (the last one wins): ",
      paste(unique(dups), collapse = ", ")
    )
  }

  # ---- [3. OUTPUT] ----
  n_lines <- length(strsplit(code, "\n", fixed = TRUE)[[1]])
  cat(sprintf(
    "[i] Chapter%s %s: %d file%s + %d functions from other files (%s), %d %s\n",
    if (length(chapters) > 1) "s" else "", paste(chapters, collapse = ", "),
    length(own), if (length(own) > 1) "s" else "", length(needed),
    if (length(needed)) paste(needed, collapse = ", ") else "none", n_lines,
    "lines"
  ))
  if (!is.null(file)) {
    writeLines(code, file)
    cat("[i] Written to", file, "\n")
  }
  if (copy) .bundle_clipboard(code)

  invisible(code)
}

#' Remove every comment from R code
#'
#' Finds the comments with R's parser, so a `#` inside a string stays. Lines
#' that held only a comment are dropped, trailing spaces are trimmed and runs
#' of blank lines are collapsed into one.
#'
#' @param code R code as one character string.
#' @return The code without comments, as one character string.
#' @noRd
.strip_comments <- function(code) {
  lines <- strsplit(code, "\n", fixed = TRUE)[[1]]
  pd <- utils::getParseData(parse(text = code, keep.source = TRUE))
  pd <- pd[pd$token == "COMMENT", c("line1", "text")]
  for (i in seq_len(nrow(pd))) {
    ln <- lines[pd$line1[i]]
    # A comment always runs to the end of its line
    lines[pd$line1[i]] <- substr(ln, 1, nchar(ln) - nchar(pd$text[i]))
  }
  had_comment <- seq_along(lines) %in% pd$line1
  lines <- sub("[[:space:]]+$", "", lines)
  lines <- lines[!(had_comment & lines == "")]
  lines <- lines[!(lines == "" & c(TRUE, utils::head(lines, -1) == ""))]
  paste(lines, collapse = "\n")
}
