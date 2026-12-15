# ==============================================================================
# Script: make_pendrive.R
# Purpose: Automatically builds all exam deliverables (.zip, .tar.gz, docs, fallback,
#          copy-paste chapter files, exam wizard) and organizes them into a single
#          'pendrive_ready' folder.
# ==============================================================================

cat("\n========================================================\n")
cat(" Starting Automated USB Pendrive Build for statmethods\n")
cat("========================================================\n\n")

# --- Step 1: Ensure DESCRIPTION has a valid email (Required by R CMD build) ---
cat("[1/8] Checking DESCRIPTION file...\n")
desc_file <- "DESCRIPTION"
if (file.exists(desc_file)) {
  desc_lines <- readLines(desc_file, warn = FALSE)
  if (!any(grepl("email", desc_lines))) {
    cat("      Adding maintainer email to DESCRIPTION for R CMD build compatibility...\n")
    desc_lines <- gsub(
      'person\\("PipsaDevs", role = c\\("aut", "cre", "cph"\\)\\)',
      'person("PipsaDevs", email = "pipsadevs@uma.es", role = c("aut", "cre", "cph"))',
      desc_lines
    )
  }
  if (!any(grepl("^Author:", desc_lines))) {
    desc_lines <- c(desc_lines, "Author: PipsaDevs [aut, cre, cph]")
  }
  if (!any(grepl("^Maintainer:", desc_lines))) {
    desc_lines <- c(desc_lines, "Maintainer: PipsaDevs <pipsadevs@uma.es>")
  }
  writeLines(desc_lines, desc_file)
}

# --- Step 2: Regenerate roxygen2 documentation & NAMESPACE ---
cat("[2/8] Updating documentation and NAMESPACE with roxygen2...\n")
# roxygen2 checks each [link] against the .Rd files already in man/. On a
# clean build there are none yet, and every cross-link warns "Could not
# resolve link to topic". A quiet first pass writes them; the second one
# checks the links for real.
if (!dir.exists("man")) suppressMessages(roxygen2::roxygenise("."))
roxygen2::roxygenise(".")

# --- Step 3: Create clean output directory ---
cat("[3/8] Setting up 'pendrive_ready' output folder...\n")
out_dir <- "pendrive_ready"
if (dir.exists(out_dir)) {
  unlink(out_dir, recursive = TRUE)
}
dir.create(out_dir, showWarnings = FALSE)

# --- Step 4: Build universal source package (.tar.gz) using base R ---
cat("[4/8] Building source package (.tar.gz)...\n")
# Clear any existing tarballs in the working directory first
old_tars <- list.files(".", pattern = "^statmethods_.*\\.tar\\.gz$", full.names = TRUE)
if (length(old_tars) > 0) unlink(old_tars)

r_bin <- file.path(R.home("bin"), "R")
build_out <- system2(
  r_bin,
  c("CMD", "build", "--no-build-vignettes", "--no-manual", "."),
  stdout = TRUE,
  stderr = TRUE
)
tar_built <- list.files(".", pattern = "^statmethods_.*\\.tar\\.gz$", full.names = FALSE)
if (length(tar_built) == 0) {
  stop("Failed to build package tarball. R CMD build output:\n", paste(build_out, collapse = "\n"))
}
tar_pkg <- file.path(out_dir, tar_built[1])
invisible(file.copy(tar_built[1], tar_pkg, overwrite = TRUE))
unlink(tar_built[1])
cat(paste0("      Created: ", basename(tar_pkg), "\n"))

# --- Step 5: Build Windows binary package (.zip) ---
cat("[5/8] Building Windows binary package (.zip)...\n")
temp_lib <- file.path(tempdir(), "pkg_build_temp")
if (dir.exists(temp_lib)) unlink(temp_lib, recursive = TRUE)
dir.create(temp_lib, showWarnings = FALSE)

utils::install.packages(tar_pkg, lib = temp_lib, repos = NULL, type = "source", quiet = TRUE)
zip_name <- sub("\\.tar\\.gz$", ".zip", basename(tar_pkg))
zip_path <- file.path(normalizePath(out_dir), zip_name)

zip::zip(zipfile = zip_path, files = "statmethods", root = temp_lib)
unlink(temp_lib, recursive = TRUE)
cat(paste0("      Created: ", zip_name, "\n"))

# --- Step 6: Generate standalone offline HTML documentation ---
cat("[6/8] Generating offline HTML documentation & cheat sheet...\n")
rd_files <- sort(list.files("man", full.names = TRUE, pattern = "\\.Rd$"))
temp_html_dir <- file.path(tempdir(), "rd_html_temp")
if (dir.exists(temp_html_dir)) unlink(temp_html_dir, recursive = TRUE)
dir.create(temp_html_dir, showWarnings = FALSE)

fn_data <- list()
r_files <- list.files("R", pattern = "\\.R$", full.names = TRUE)

# Targets of every \link inside a parsed Rd element
rd_links <- function(x) {
  if (identical(attr(x, "Rd_tag"), "\\link")) {
    opt <- attr(x, "Rd_option")
    return(if (is.null(opt)) paste(unlist(x), collapse = "") else sub("^=", "", as.character(opt)))
  }
  if (is.list(x)) unlist(lapply(x, rd_links)) else NULL
}

# Functions grouped by an all-in-one function: the links of the roxygen
# section "All-in-one" of its documentation (character(0) if it has none)
all_in_one_groups <- function(rd_path) {
  rd <- tools::parse_Rd(rd_path)
  for (el in rd) {
    is_aio <- identical(attr(el, "Rd_tag"), "\\section") &&
      identical(trimws(paste(unlist(el[[1]]), collapse = "")), "All-in-one")
    if (is_aio) return(unique(rd_links(el[[2]])))
  }
  character(0)
}

for (f in rd_files) {
  fn_name <- sub("\\.Rd$", "", basename(f))

  # Determine source file from roxygen comment or parse fallback
  rd_lines <- readLines(f, warn = FALSE)
  src_file <- NA
  m <- grep("^%\\s*Please edit documentation in R/", rd_lines, value = TRUE)
  if (length(m) > 0) {
    raw_src <- sub("^%\\s*Please edit documentation in ", "", m[1])
    first_src <- trimws(strsplit(raw_src, ",")[[1]][1])
    src_file <- basename(first_src)
  }
  if (is.na(src_file) || src_file == "") {
    for (rf in r_files) {
      rlines <- readLines(rf, warn = FALSE)
      pattern <- paste0("^\\s*(`?", fn_name, "`?)\\s*(<-|=)\\s*function")
      if (any(grepl(pattern, rlines))) {
        src_file <- basename(rf)
        break
      }
    }
  }
  if (is.na(src_file) || src_file == "") {
    src_file <- "other.R"
  }

  out_f <- file.path(temp_html_dir, paste0(fn_name, ".html"))
  tools::Rd2HTML(f, out = out_f, package = "statmethods", stylesheet = "")

  full_html <- paste(readLines(out_f, warn = FALSE), collapse = "\n")

  # Extract body content cleanly from Rd2HTML output
  body_content <- sub("(?s)^.*<body[^>]*>(.*?)</body>.*$", "\\1", full_html, perl = TRUE)

  # Remove Rd2HTML header table, HR lines, and footer navigation
  clean_content <- gsub("(?s)<table style=\"width: 100%;\">.*?</table>", "", body_content, perl = TRUE)
  clean_content <- gsub("(?s)<hr\\s*/?>", "", clean_content, perl = TRUE)
  clean_content <- gsub("(?s)<div style=\"text-align: center;\">.*?</div>", "", clean_content, perl = TRUE)

  # The "All-in-one" section moves out of the body into its own panel
  groups <- all_in_one_groups(f)
  group_note <- ""
  if (length(groups) > 0) {
    aio_regex <- "(?s)<h3>All-in-one</h3>\\s*<p>(.*?)</p>"
    aio_match <- regmatches(clean_content, regexec(aio_regex, clean_content, perl = TRUE))[[1]]
    if (length(aio_match) == 2) {
      group_note <- aio_match[2]
      clean_content <- sub(aio_regex, "", clean_content, perl = TRUE)
    }
  }

  fn_data[[fn_name]] <- list(
    name = fn_name,
    file = src_file,
    content = clean_content,
    groups = groups,
    group_note = group_note
  )
}
unlink(temp_html_dir, recursive = TRUE)

# Mark the deprecated functions: those whose body calls .Deprecated(). The
# replacement is the `new` argument of that call (NA if it doesn't give one).
find_call <- function(expr, fn_name) {
  if (!is.call(expr)) {
    return(NULL)
  }
  if (identical(expr[[1]], as.name(fn_name))) {
    return(expr)
  }
  # Index, don't loop over the elements: x[, 1] has an empty argument
  for (i in seq_along(expr)[-1]) {
    found <- find_call(expr[[i]], fn_name)
    if (!is.null(found)) {
      return(found)
    }
  }
  NULL
}

find_deprecated <- function(r_files) {
  replacements <- c()
  for (rf in r_files) {
    for (ex in as.list(parse(rf, keep.source = FALSE))) {
      is_fn_def <- is.call(ex) && length(ex) == 3 &&
        as.character(ex[[1]]) %in% c("<-", "=") && is.name(ex[[2]]) &&
        is.call(ex[[3]]) && identical(ex[[3]][[1]], as.name("function"))
      if (!is_fn_def) next
      dep_call <- find_call(ex[[3]][[3]], ".Deprecated")
      if (is.null(dep_call)) next
      new_fn <- match.call(.Deprecated, dep_call)$new
      replacements[as.character(ex[[2]])] <- if (is.character(new_fn)) new_fn else NA
    }
  }
  replacements
}

deprecated_fns <- find_deprecated(r_files)
for (fn_name in intersect(names(deprecated_fns), names(fn_data))) {
  fn_data[[fn_name]]$deprecated <- TRUE
  fn_data[[fn_name]]$replacement <- deprecated_fns[[fn_name]]
}
cat(paste0("      Marked ", length(deprecated_fns), " deprecated functions\n"))

# The other way round: which all-in-one functions also compute each function
for (aio_name in names(fn_data)) {
  for (grouped in fn_data[[aio_name]]$groups) {
    if (is.null(fn_data[[grouped]])) {
      warning(aio_name, " groups ", grouped, ", which has no documentation")
      next
    }
    fn_data[[grouped]]$included_in <- c(fn_data[[grouped]]$included_in, aio_name)
  }
}
n_aio <- sum(sapply(fn_data, function(item) length(item$groups) > 0))
cat(paste0("      Marked ", n_aio, " all-in-one functions\n"))

# Tags of a function, shown as badges on its card and in the sidebar.
# Order = order of the badges. `class` is the CSS suffix of each tag.
tag_info <- list(
  "all-in-one" = list(label = "All-in-one", class = "allinone"),
  "deprecated" = list(label = "Deprecated", class = "deprecated")
)
fn_tags <- function(item) {
  c(
    if (length(item$groups) > 0) "all-in-one",
    if (isTRUE(item$deprecated)) "deprecated"
  )
}

# Link to the card of a function, shown as a chip
fn_chip <- function(name) {
  paste0('<a class="fn-chip" href="#fn-', name, '"><code>', name, "()</code></a>")
}

# Turn the plain <code>pipsa_x()</code> of Rd2HTML into links to their cards
link_functions <- function(html) {
  gsub("<code>(pipsa_[A-Za-z0-9_.]+)\\(\\)</code>", '<a href="#fn-\\1"><code>\\1()</code></a>', html)
}

# Red banner of a deprecated function, linking to its replacement
deprecation_notice <- function(item) {
  if (!isTRUE(item$deprecated)) {
    return("")
  }
  use <- if (is.na(item$replacement)) {
    ""
  } else {
    paste0(
      ' Use <a href="#fn-', item$replacement, '"><code>', item$replacement,
      "()</code></a> instead."
    )
  }
  paste0(
    '        <div class="deprecation-notice"><strong>Deprecated.</strong>', use,
    " It still works, but warns and may be removed in a future version.</div>\n"
  )
}

# Green panel of an all-in-one function: the functions it groups, as chips,
# and the sentence of its "All-in-one" section saying where each one is
all_in_one_panel <- function(item) {
  n <- length(item$groups)
  if (n == 0) {
    return("")
  }
  paste0(
    '        <div class="allinone-panel">\n',
    '          <div class="allinone-title"><strong>All-in-one</strong> · groups ', n,
    if (n == 1) " function" else " functions", "</div>\n",
    '          <div class="fn-chips">', paste(sapply(item$groups, fn_chip), collapse = ""), "</div>\n",
    if (nzchar(item$group_note)) {
      paste0('          <p class="allinone-note">', link_functions(item$group_note), "</p>\n")
    },
    "        </div>\n"
  )
}

# Note on a function that an all-in-one function also computes
included_in_note <- function(item) {
  if (length(item$included_in) == 0) {
    return("")
  }
  paste0(
    '        <div class="included-in-note">Also computed by ',
    paste(sapply(item$included_in, fn_chip), collapse = ""), "</div>\n"
  )
}

# Sort files logically: chapter1, chapter2, chapter3, chapter4, then others
all_files <- unique(sapply(fn_data, function(x) x$file))
file_order_key <- function(files) {
  nums <- suppressWarnings(as.numeric(sub("^chapter([0-9]+).*", "\\1", files)))
  is_ch <- grepl("^chapter[0-9]+", files)
  rank_val <- ifelse(is_ch, nums, 10000)
  order(rank_val, files)
}
sorted_files <- all_files[file_order_key(all_files)]

nav_sections_html <- c()
main_sections_html <- c()
pills_html <- c()

for (sf in sorted_files) {
  file_slug <- gsub("[^a-zA-Z0-9_-]", "_", sf)
  sec_id <- paste0("file-", file_slug)

  fns_in_file <- fn_data[sapply(fn_data, function(x) x$file == sf)]
  fns_in_file <- fns_in_file[order(names(fns_in_file))]
  fn_count <- length(fns_in_file)
  tags_in_file <- unlist(lapply(fns_in_file, fn_tags))
  tag_counts <- sapply(names(tag_info), function(tag) sum(tags_in_file == tag))
  tag_text <- paste0(
    sapply(names(tag_counts)[tag_counts > 0], function(tag) {
      paste0(" · ", tag_counts[[tag]], " ", tag)
    }),
    collapse = ""
  )

  # Quick jump pill
  pills_html <- c(pills_html, paste0(
    '        <a href="#', sec_id, '" class="file-pill">',
    '<span class="pill-icon">📁</span> ', sf, ' ',
    '<span class="pill-badge">', fn_count, '</span></a>'
  ))

  # Sidebar navigation list items
  sublist_items <- sapply(fns_in_file, function(item) {
    tags <- fn_tags(item)
    if (length(tags) == 0) {
      return(paste0('          <li data-fn="', item$name, '"><a href="#fn-', item$name, '" class="nav-item">', item$name, '</a></li>'))
    }
    classes <- paste0(" nav-item-", sapply(tags, function(tag) tag_info[[tag]]$class), collapse = "")
    tag_spans <- sapply(tags, function(tag) {
      paste0('<span class="nav-tag nav-tag-', tag_info[[tag]]$class, '">', tag, "</span>")
    })
    paste0(
      '          <li data-fn="', item$name, '" data-tags="', paste(tags, collapse = " "), '">',
      '<a href="#fn-', item$name, '" class="nav-item nav-item-tagged', classes, '"',
      ' title="', item$name, " (", paste(tags, collapse = ", "), ')">',
      '<span class="nav-item-name">', item$name, "</span>",
      paste(tag_spans, collapse = ""), "</a></li>"
    )
  })

  nav_sec <- paste0(
    '      <div class="nav-file-section" data-file="', sf, '">\n',
    '        <div class="nav-file-header">\n',
    '          <a href="#', sec_id, '" class="nav-file-title" title="Jump to ', sf, '">\n',
    '            <span class="file-icon">📁</span>\n',
    '            <span class="nav-file-name">', sf, '</span>\n',
    '          </a>\n',
    '          <span class="nav-count">', fn_count, '</span>\n',
    '        </div>\n',
    '        <ul class="nav-sublist">\n',
    paste(sublist_items, collapse = "\n"), '\n',
    '        </ul>\n',
    '      </div>'
  )
  nav_sections_html <- c(nav_sections_html, nav_sec)

  # Main content cards
  cards_in_sec <- sapply(fns_in_file, function(item) {
    tags <- fn_tags(item)
    classes <- paste0(" fn-card-", sapply(tags, function(tag) tag_info[[tag]]$class), collapse = "")
    badges <- sapply(tags, function(tag) {
      paste0(
        '            <span class="badge badge-', tag_info[[tag]]$class, '">',
        tag_info[[tag]]$label, "</span>\n"
      )
    })
    paste0(
      '      <article class="fn-card', if (length(tags) > 0) classes, '" id="fn-', item$name,
      '" data-fn="', item$name, '" data-file="', sf, '" data-tags="', paste(tags, collapse = " "), '">\n',
      '        <div class="fn-header">\n',
      '          <div class="fn-header-left">\n',
      '            <span class="badge badge-fn">Function</span>\n',
      paste(badges, collapse = ""),
      '            <span class="badge badge-file" title="Defined in ', sf, '">📁 ', sf, '</span>\n',
      '            <h2 class="fn-name">', item$name, '</h2>\n',
      '          </div>\n',
      '          <div class="fn-header-right">\n',
      '            <span class="fn-source-tag">Source: <code>R/', sf, '</code></span>\n',
      '          </div>\n',
      '        </div>\n',
      deprecation_notice(item),
      all_in_one_panel(item),
      included_in_note(item),
      '        <div class="fn-body">\n',
      item$content, '\n',
      '        </div>\n',
      '      </article>'
    )
  })

  main_sec <- paste0(
    '    <section class="file-section" id="', sec_id, '" data-file="', sf, '">\n',
    '      <div class="file-section-header">\n',
    '        <div class="file-section-info">\n',
    '          <span class="file-section-icon">📁</span>\n',
    '          <div>\n',
    '            <h2 class="file-section-title">', sf, '</h2>\n',
    '            <p class="file-section-desc">', fn_count, ' functions defined in <code>R/', sf, '</code>', tag_text, '</p>\n',
    '          </div>\n',
    '        </div>\n',
    '        <span class="file-section-count">', fn_count, ' functions</span>\n',
    '      </div>\n',
    '      <div class="file-cards-list">\n',
    paste(cards_in_sec, collapse = "\n"), '\n',
    '      </div>\n',
    '    </section>'
  )
  main_sections_html <- c(main_sections_html, main_sec)
}

# Quick filter buttons, one per tag that some function has
all_tags <- unlist(lapply(fn_data, fn_tags))
tag_filters_html <- unlist(lapply(names(tag_info), function(tag) {
  n <- sum(all_tags == tag)
  if (n == 0) {
    return(NULL)
  }
  paste0(
    '      <button type="button" class="tag-filter tag-filter-', tag_info[[tag]]$class,
    '" data-tag="', tag, '" aria-pressed="false"><span class="tag-dot"></span>',
    tag_info[[tag]]$label, ' <span class="pill-badge">', n, "</span></button>"
  )
}))

# --- Step 6b: Build dedicated Exam Wizard Guide (all statements from R/wizard.R) ---
html_esc <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub("\"", "&quot;", x, fixed = TRUE)
  x
}

wizard_nav_html <- ""
wizard_content_html <- ""
if (file.exists("R/wizard.R")) {
  wiz_env <- new.env(parent = baseenv())
  sys.source("R/wizard.R", envir = wiz_env)
  if (file.exists("templates/wizard_doc_examples.R")) {
    sys.source("templates/wizard_doc_examples.R", envir = wiz_env)
  }
  # Dummy functions so continuous wizard_doc_examples calls evaluate cleanly
  wiz_env$f <- function(x) 3 * x^2
  wiz_env$g <- function(x) 4 * x - x^2
  wiz_env$g1 <- function(x) x^2
  wiz_env$g2 <- function(x) x
  wiz_env$F_fn <- function(x) 1 - exp(-0.5 * x)

  wiz_goals <- wiz_env$.pipsa_wiz_goals
  wiz_topics <- wiz_env$.pipsa_wiz_topics
  wiz_catalog <- wiz_env$.pipsa_wiz_catalog
  wiz_rules <- wiz_env$.pipsa_wiz_rules
  wiz_examples <- wiz_env$.pipsa_wiz_examples
  doc_ex <- if (exists("wizard_doc_examples", envir = wiz_env)) wiz_env$wizard_doc_examples else list()

  wiz_label_of <- function(nm, g) {
    if (!is.null(g$labels) && nm %in% names(g$labels)) return(g$labels[[nm]])
    for (cc in unique(as.character(c(g$ch, 4:6)))) {
      lab <- wiz_catalog[[cc]][nm]
      if (!is.na(lab)) return(unname(lab))
    }
    nm
  }

  wiz_nav_parts <- character()
  wiz_sec_parts <- character()

  for (ch in 4:6) {
    idx_ch <- which(vapply(wiz_goals, `[[`, numeric(1), "ch") == ch)
    ch_title <- switch(as.character(ch),
      "4" = "Chapter 4: Counting & Probability",
      "5" = "Chapter 5: Random Variables & Distributions",
      "6" = "Chapter 6: Statistical Inference"
    )
    nav_items <- vapply(idx_ch, function(i) {
      g <- wiz_goals[[i]]
      paste0(
        '          <li data-ch="', ch, '" data-wiz="', html_esc(tolower(g$label)), '"><a class="nav-item wiz-nav-item" href="#wiz-goal-', i, '">',
        '<span class="wiz-nav-num">#', i, '</span><span class="wiz-nav-text">', html_esc(g$label), '</span></a></li>'
      )
    }, character(1))
    wiz_nav_parts <- c(wiz_nav_parts, paste0(
      '      <div class="nav-file-section wiz-nav-group" data-ch="', ch, '">\n',
      '        <div class="nav-file-header">\n',
      '          <a href="#wiz-ch-', ch, '" class="nav-file-title">', html_esc(ch_title), '</a>\n',
      '          <span class="nav-count">', length(idx_ch), '</span>\n',
      '        </div>\n',
      '        <ul class="nav-sublist wiz-nav-sublist">\n',
      paste(nav_items, collapse = "\n"), '\n',
      '        </ul>\n',
      '      </div>'
    ))

    cards_ch <- vapply(idx_ch, function(i) {
      g <- wiz_goals[[i]]
      tp <- if (!is.null(g$topic)) wiz_topics[[g$topic]] else NULL
      ex_i <- doc_ex[[as.character(i)]]

      # Collect all input names (fields + rules)
      field_tokens <- unlist(lapply(g$fields, function(fd) {
        if (grepl("+", fd, fixed = TRUE)) strsplit(fd, "+", fixed = TRUE)[[1]]
        else strsplit(fd, "|", fixed = TRUE)[[1]]
      }))
      all_inputs <- unique(c(field_tokens, g$rules))

      input_rows <- vapply(all_inputs, function(nm) {
        desc <- if (!is.null(wiz_rules[[nm]])) {
          r <- wiz_rules[[nm]]
          opts_txt <- paste(paste0("<code>", html_esc(names(r$opts)), "</code> = ", html_esc(unname(r$opts))), collapse = "; ")
          paste0(html_esc(r$q), '<div class="wiz-rule-opts">', opts_txt, "</div>")
        } else {
          html_esc(wiz_label_of(nm, g))
        }
        p_ex <- wiz_examples[[nm]]
        ex_html <- if (!is.null(p_ex) && length(p_ex$examples)) {
          paste0(
            '<ul class="wiz-param-ex">',
            paste(paste0("<li>", html_esc(p_ex$examples), "</li>"), collapse = ""),
            "</ul>"
          )
        } else {
          '<span class="wiz-muted">—</span>'
        }
        paste0(
          "<tr>",
          '<td><code>', html_esc(nm), "</code></td>",
          "<td>", desc, "</td>",
          "<td>", ex_html, "</td>",
          "</tr>"
        )
      }, character(1))

      inputs_html <- if (length(input_rows)) {
        paste0(
          '<div class="wiz-block"><h4>Possible Inputs &amp; Exam Phrasing Examples</h4>',
          '<table class="wiz-inputs-table"><thead><tr><th>Input</th><th>Meaning / Options</th><th>How it appears in the exam</th></tr></thead><tbody>',
          paste(input_rows, collapse = "\n"),
          "</tbody></table></div>"
        )
      } else {
        ""
      }

      kw_html <- if (!is.null(tp) && length(tp$keywords)) {
        paste0(
          '<div class="wiz-block"><h4>Search Words (type in <code>pipsa_wizard()</code>)</h4>',
          '<div class="wiz-kw-list">',
          paste(paste0('<span class="wiz-kw">', html_esc(tp$keywords), "</span>"), collapse = " "),
          "</div></div>"
        )
      } else {
        ""
      }

      # Evaluate the invented wizard call to show the exact recommended R call
      rec_call_html <- ""
      if (!is.null(ex_i)) {
        rec_out <- tryCatch({
          invisible(utils::capture.output(r <- eval(parse(text = ex_i$call), envir = wiz_env)))
          r
        }, error = function(e) NULL)
        out_line <- if (!is.null(rec_out) && length(rec_out$call)) {
          paste0(
            '<div class="wiz-ex-label">Wizard recommends:</div>',
            '<pre class="wiz-code"><code>', html_esc(paste(rec_out$call, collapse = "\n")), "</code></pre>"
          )
        } else {
          ""
        }
        rec_call_html <- paste0(
          '<div class="wiz-block wiz-practice-box">',
          '<h4>Practice Example &amp; How to Input It</h4>',
          '<p class="wiz-question">', html_esc(ex_i$question), "</p>",
          '<div class="wiz-ex-label">Interactive keyword search:</div>',
          '<pre class="wiz-code"><code>pipsa_wizard("', html_esc(ex_i$keywords), '")</code></pre>',
          '<div class="wiz-ex-label">Direct one-line wizard input:</div>',
          '<pre class="wiz-code"><code>', html_esc(ex_i$call), "</code></pre>",
          out_line,
          "</div>"
        )
      }

      more_html <- if (!is.null(tp) && (length(tp$examples) || length(tp$procedure))) {
        ex_list <- if (length(tp$examples)) {
          paste0("<h5>More Exam Examples</h5><ul>", paste(paste0("<li>", html_esc(tp$examples), "</li>"), collapse = ""), "</ul>")
        } else ""
        proc_list <- if (length(tp$procedure)) {
          paste0("<h5>Procedure by Hand (Written Part)</h5><ul>", paste(paste0("<li>", html_esc(tp$procedure), "</li>"), collapse = ""), "</ul>")
        } else ""
        paste0('<details class="wiz-details"><summary>More exam examples &amp; hand procedure</summary>', ex_list, proc_list, "</details>")
      } else {
        ""
      }

      guide_html <- if (!is.null(tp)) {
        paste0(
          '<div class="wiz-meta-grid">',
          '<div class="wiz-use-when"><strong>Use it when:</strong> ', html_esc(tp$use_when), "</div>",
          '<div class="wiz-not-when"><strong>Not this if:</strong> ', html_esc(tp$not_when), "</div>",
          "</div>"
        )
      } else ""

      ask_badge <- if (!is.null(g$ask)) paste0('<span class="wiz-badge wiz-badge-ask">ask = "', html_esc(g$ask), '"</span>') else ""

      paste0(
        '        <article class="wiz-card" id="wiz-goal-', i, '" data-ch="', ch, '" data-type="', html_esc(g$type), '">\n',
        '          <div class="wiz-card-header">\n',
        '            <div class="wiz-card-title"><span class="wiz-num">#', i, '</span> ', html_esc(g$label), '</div>\n',
        '            <div class="wiz-badges"><span class="wiz-badge wiz-badge-ch">Ch. ', ch, '</span>',
        '<span class="wiz-badge wiz-badge-type">', html_esc(g$type), '</span>', ask_badge, '</div>\n',
        '          </div>\n',
        '          <div class="wiz-card-body">\n',
        '            ', guide_html, '\n',
        '            ', kw_html, '\n',
        '            ', inputs_html, '\n',
        '            ', rec_call_html, '\n',
        '            ', more_html, '\n',
        '          </div>\n',
        '        </article>'
      )
    }, character(1))

    wiz_sec_parts <- c(wiz_sec_parts, paste0(
      '      <section class="wiz-ch-section" id="wiz-ch-', ch, '" data-ch="', ch, '">\n',
      '        <div class="file-section-header">\n',
      '          <h2>', html_esc(ch_title), '</h2>\n',
      '          <span class="file-section-count">', length(idx_ch), ' statements</span>\n',
      '        </div>\n',
      '        <div class="file-cards-list">\n',
      paste(cards_ch, collapse = "\n"), '\n',
      '        </div>\n',
      '      </section>'
    ))
  }

  wizard_nav_html <- paste(wiz_nav_parts, collapse = "\n")
  wizard_content_html <- paste(wiz_sec_parts, collapse = "\n")
}

# Assemble final HTML using template files or inline fallback
if (file.exists("templates/template.html") && file.exists("templates/styles.css") && file.exists("templates/app.js")) {
  tpl <- paste(readLines("templates/template.html", warn = FALSE), collapse = "\n")
  css <- paste(readLines("templates/styles.css", warn = FALSE), collapse = "\n")
  js  <- paste(readLines("templates/app.js", warn = FALSE), collapse = "\n")

  html_out <- tpl
  html_out <- sub("/* {{CSS}} */", css, html_out, fixed = TRUE)
  html_out <- sub("/* {{JS}} */", js, html_out, fixed = TRUE)
  html_out <- sub("<!-- {{PILLS}} -->", paste(pills_html, collapse = "\n"), html_out, fixed = TRUE)
  html_out <- sub("<!-- {{TAG_FILTERS}} -->", paste(tag_filters_html, collapse = "\n"), html_out, fixed = TRUE)
  html_out <- sub("<!-- {{NAV}} -->", paste(nav_sections_html, collapse = "\n"), html_out, fixed = TRUE)
  html_out <- sub("<!-- {{CONTENT}} -->", paste(main_sections_html, collapse = "\n"), html_out, fixed = TRUE)
  html_out <- sub("<!-- {{WIZARD_NAV}} -->", wizard_nav_html, html_out, fixed = TRUE)
  html_out <- sub("<!-- {{WIZARD_CONTENT}} -->", wizard_content_html, html_out, fixed = TRUE)
} else {
  # Inline string fallback if templates folder is not created yet
  html_out <- paste0(
    '<!DOCTYPE html><html lang="en"><head><meta charset="UTF-8"><title>statmethods Manual</title></head><body>',
    '<h1>statmethods Documentation</h1>',
    paste(pills_html, collapse = "\n"),
    paste(main_sections_html, collapse = "\n"),
    '</body></html>'
  )
}

writeLines(html_out, file.path(out_dir, "documentation.html"))
cat("      Created: documentation.html (Self-contained offline manual)\n")

# --- Step 7: Copy raw source folder & create enhanced emergency fallback ---
cat("[7/8] Copying raw scripts and creating emergency fallback...\n")
source_copy <- file.path(out_dir, "statmethods_source")
dir.create(source_copy, showWarnings = FALSE)

invisible(file.copy("DESCRIPTION", source_copy))
invisible(file.copy("NAMESPACE", source_copy))
if (file.exists("README.md")) invisible(file.copy("README.md", source_copy))

dir.create(file.path(source_copy, "R"), showWarnings = FALSE)
invisible(file.copy(list.files("R", full.names = TRUE), file.path(source_copy, "R")))

dir.create(file.path(source_copy, "man"), showWarnings = FALSE)
invisible(file.copy(list.files("man", full.names = TRUE), file.path(source_copy, "man")))

# Create fallback loader script with doc() support
fallback_code <- '# ==============================================================================
# EMERGENCY FALLBACK SCRIPT: load_all_fallback.R
# Run this script in RStudio if the exam PC restricts installing packages!
# ==============================================================================

# 1. Source all R functions into global memory
script_files <- list.files("statmethods_source/R", full.names = TRUE, pattern = "\\\\.R$")
for (f in script_files) {
  source(f)
}

# 2. Define offline documentation helper doc()
doc <- function(topic) {
  name <- tryCatch(as.character(substitute(topic)), error = function(e) as.character(topic))
  name <- gsub(\'^"|"$\', \'\', name)

  man_candidates <- c(
    file.path("statmethods_source", "man"),
    file.path(".", "statmethods_source", "man"),
    "man"
  )
  man_dir <- NULL
  for (d in man_candidates) {
    if (dir.exists(d)) { man_dir <- d; break }
  }

  if (is.null(man_dir)) {
    message("[!] Could not locate statmethods_source/man. Make sure working directory is pendrive_ready.")
    return(invisible(NULL))
  }

  rd_file <- file.path(man_dir, paste0(name, ".Rd"))
  if (file.exists(rd_file)) {
    tools::Rd2txt(rd_file)
  } else {
    message("[!] No documentation found for \x27", name, "\x27. Available functions:")
    avail <- sort(sub("\\\\.Rd$", "", list.files(man_dir, pattern = "\\\\.Rd$")))
    print(avail)
  }
  invisible(NULL)
}

# 3. Print friendly status banner
cat("\n========================================================================\n")
cat(" [OK] statmethods (Fallback Mode) loaded into memory!\n")
cat("------------------------------------------------------------------------\n")
cat(" -> All formulas and bundle() are ready to use directly.\n")
cat(" -> For help on any function, run: doc(function_name)\n")
cat("    Example: doc(pipsa_mean)\n")
cat(" -> Or double-click \x27documentation.html\x27 in this folder for the browser guide!\n")
cat("========================================================================\n\n")
'

writeLines(fallback_code, file.path(out_dir, "load_all_fallback.R"))
# It is code inside a string, so nothing checks it until a student runs it
# IN THE EXAM. Parse it here so a broken loader breaks the build instead
tryCatch(
  invisible(parse(file.path(out_dir, "load_all_fallback.R"))),
  error = function(e) stop("load_all_fallback.R is not valid R: ", conditionMessage(e), call. = FALSE)
)

# --- Step 8: Build standalone copy-paste files of the chapters ---
cat("[8/8] Building standalone copy-paste files of the chapters...\n")
bundle_env <- new.env()
sys.source("R/bundle.R", envir = bundle_env)
# Each pair twice: with all the comments, and a much shorter one without any
for (chapters in list(1:3, 4:6)) {
  for (comments in c(TRUE, FALSE)) {
    paste_file <- sprintf(
      "statmethods_ch%d-%d%s.R", min(chapters), max(chapters),
      if (comments) "" else "_nocomments"
    )
    invisible(utils::capture.output(
      code <- bundle_env$bundle_chapters(
        chapters, file.path(out_dir, paste_file), comments = comments
      )
    ))
    n_lines <- length(strsplit(code, "\n", fixed = TRUE)[[1]])
    cat(paste0("      Created: ", paste_file, " (", n_lines, " lines, works without the package)\n"))
  }
}
# The exam wizard needs no other file: ship it as it is, to paste on its own
invisible(file.copy("R/wizard.R", file.path(out_dir, "statmethods_wizard.R"), overwrite = TRUE))
cat("      Created: statmethods_wizard.R (pipsa_wizard() and pipsa_exam_examples(), works without the package)\n")

cat("\n========================================================\n")
cat(" BUILD COMPLETE! Your files are ready in 'pendrive_ready':\n")
cat("========================================================\n\n")

files <- list.files(out_dir, recursive = FALSE)
for (f in files) {
  cat(paste0("  -> ", f, "\n"))
}

cat("\nSimply copy everything inside 'pendrive_ready' directly to your USB stick!\n\n")
