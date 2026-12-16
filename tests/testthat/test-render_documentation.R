test_that("render_documentation rejects objects that are not lss", {
  expect_error(
    render_documentation(list(), tempfile(fileext = ".docx")),
    class = "lssdoc_bad_input"
  )
})

test_that("render_documentation validates its output argument", {
  path <- system.file("extdata", "demo_survey.lss", package = "lssdoc")
  skip_if_not(file.exists(path))
  lss <- lss_cached(path)
  expect_error(render_documentation(lss, 123), class = "lssdoc_bad_output")
  expect_error(render_documentation(lss, c("a", "b")), class = "lssdoc_bad_output")
})

test_that("render_documentation produces a non-empty .docx for hesav (2 langs)", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  path <- system.file("extdata", "demo_survey.lss", package = "lssdoc")
  skip_if_not(file.exists(path))
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out), add = TRUE)

  res <- render_documentation(lss_cached(path), out, chrome_lang = "en")
  expect_identical(res, out)
  expect_true(file.exists(out))
  expect_true(file.size(out) > 10000)

  # Inspect the produced document. Section and group headings are the
  # package's own styled paragraphs (not Word's "heading 1" style, which
  # we dropped for a template-independent, uniform look), so we verify
  # structure by a section heading's text plus the item expansion via the
  # number of table cells (each item has its own meta table; arrays add a
  # shared answer scale on top).
  s <- officer::docx_summary(officer::read_docx(out))
  txt <- paste(s$text[!is.na(s$text)], collapse = " | ")
  expect_true(grepl("Variable index", txt, fixed = TRUE))
  expect_true(sum(s$content_type == "table cell") > 200L)
})

test_that("render_documentation with show_audit = FALSE drops the audit section", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  path <- system.file("extdata", "demo_survey.lss", package = "lssdoc")
  skip_if_not(file.exists(path))
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out), add = TRUE)

  render_documentation(lss_cached(path), out, show_audit = FALSE)
  s <- officer::docx_summary(officer::read_docx(out))
  # No "Audit findings" heading is present in the document.
  txt <- s$text[!is.na(s$text)]
  expect_false(any(grepl("Audit findings", txt)))
})

test_that("the cover page carries the Survey ID and LimeSurvey last-save fields", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  path <- system.file("extdata", "demo_survey.lss", package = "lssdoc")
  skip_if_not(file.exists(path))
  # Force English chrome so the test pins exact English labels; the
  # default chrome_lang would follow the survey's primary content
  # language (e.g. German for this fixture) and translate the labels.
  out <- demo_docx(chrome_lang = "en")
  s <- officer::docx_summary(officer::read_docx(out))
  txt <- paste(s$text[!is.na(s$text)], collapse = " | ")
  expect_true(grepl("Survey ID", txt))
  expect_true(grepl("LimeSurvey last save", txt))
  expect_true(grepl("354814", txt))  # demo_survey survey id
})

test_that("render_documentation validates the logo argument", {
  path <- system.file("extdata", "demo_survey.lss", package = "lssdoc")
  skip_if_not(file.exists(path))
  lss <- lss_cached(path)
  expect_error(
    render_documentation(lss, tempfile(fileext = ".docx"), logo = c("a", "b")),
    class = "lssdoc_bad_logo"
  )
  expect_error(
    render_documentation(lss, tempfile(fileext = ".docx"), logo = "nope.png"),
    class = "lssdoc_logo_not_found"
  )
  bad <- tempfile(fileext = ".gif")
  writeLines("x", bad)
  on.exit(unlink(bad), add = TRUE)
  expect_error(
    render_documentation(lss, tempfile(fileext = ".docx"), logo = bad),
    class = "lssdoc_bad_logo_format"
  )
})

test_that("a valid logo is embedded in the rendered document", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  path <- system.file("extdata", "demo_survey.lss", package = "lssdoc")
  skip_if_not(file.exists(path))
  logo <- tempfile(fileext = ".png")
  on.exit(unlink(logo), add = TRUE)
  grDevices::png(logo, width = 200, height = 100, bg = "white")
  graphics::par(mar = c(0, 0, 0, 0)); graphics::plot.new()
  graphics::text(0.5, 0.5, "L", cex = 6)
  grDevices::dev.off()

  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out), add = TRUE)
  size_no_logo <- file.size({
    f <- tempfile(fileext = ".docx")
    render_documentation(small_lss(), f)
    f
  })
  render_documentation(small_lss(), out, logo = logo)
  expect_true(file.size(out) > size_no_logo)
})

test_that("render_documentation errors with the right class when officer/flextable are missing", {
  skip("requires the suggested packages to be intentionally unavailable")
})

test_that("lss_normalize_authors handles its three accepted input shapes", {
  expect_null(lss_normalize_authors(NULL))

  out_unnamed <- lss_normalize_authors(c("Amal Tawfik", "John Doe"))
  expect_length(out_unnamed, 2L)
  expect_identical(out_unnamed[[1L]]$name, "Amal Tawfik")
  expect_identical(out_unnamed[[1L]]$affiliation, "")
  expect_identical(out_unnamed[[1L]]$orcid, "")

  out_named <- lss_normalize_authors(c("Amal Tawfik" = "HES-SO", "John Doe" = ""))
  expect_identical(out_named[[1L]]$affiliation, "HES-SO")
  expect_identical(out_named[[2L]]$name, "John Doe")
  expect_identical(out_named[[2L]]$affiliation, "")

  out_list <- lss_normalize_authors(list(
    list(name = "Amal Tawfik", affiliation = "HES-SO", orcid = "0009-0006-2422-1555"),
    list(name = "John Doe")
  ))
  expect_identical(out_list[[1L]]$orcid, "0009-0006-2422-1555")
  expect_identical(out_list[[2L]]$affiliation, "")
  expect_identical(out_list[[2L]]$orcid, "")
})

test_that("lss_normalize_authors rejects malformed input", {
  expect_error(lss_normalize_authors(123), class = "lssdoc_bad_authors")
  expect_error(lss_normalize_authors(list(list(affiliation = "x"))),
               class = "lssdoc_bad_authors")
  expect_error(lss_normalize_authors(list(list(name = ""))),
               class = "lssdoc_bad_authors")
})

test_that("lss_normalize_description coerces empty/whitespace input to NULL", {
  expect_null(lss_normalize_description(NULL))
  expect_null(lss_normalize_description(""))
  expect_null(lss_normalize_description("   "))
  expect_identical(lss_normalize_description("hello"), "hello")
  expect_error(lss_normalize_description(123), class = "lssdoc_bad_description")
  expect_error(lss_normalize_description(c("a", "b")), class = "lssdoc_bad_description")
})

test_that("authors and description appear on the cover when supplied", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  path <- system.file("extdata", "demo_survey.lss", package = "lssdoc")
  skip_if_not(file.exists(path))
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out), add = TRUE)
  render_documentation(
    small_lss(), out, languages = c("fr", "de"),
    authors = list(
      list(name = "Amal Tawfik", affiliation = "HES-SO Valais",
           orcid = "0009-0006-2422-1555")
    ),
    description = "Validated as part of project XYZ. See https://example.org/x."
  )
  s <- officer::docx_summary(officer::read_docx(out))
  txt <- paste(s$text[!is.na(s$text)], collapse = " | ")
  expect_true(grepl("Amal Tawfik", txt))
  expect_true(grepl("HES-SO Valais", txt))
  expect_true(grepl("0009-0006-2422-1555", txt))
  expect_true(grepl("project XYZ", txt))
  expect_true(grepl("example.org", txt))
})

test_that("lss_validate_colors accepts NULL, normalizes hex maps, rejects garbage", {
  expect_null(lss_validate_colors(NULL))

  out <- lss_validate_colors(list(primary = "#5C9F1A", accent = "#7FA82E"))
  expect_named(out, c("color_primary", "color_accent"))
  expect_identical(out$color_primary, "#5C9F1A")
  expect_identical(out$color_accent, "#7FA82E")

  # Three-digit hex form is accepted too.
  expect_identical(
    lss_validate_colors(list(primary = "#abc"))$color_primary,
    "#abc"
  )

  expect_error(
    lss_validate_colors(list(primay = "#000")),  # typo on purpose
    class = "lssdoc_bad_colors"
  )
  expect_error(
    lss_validate_colors(list(primary = "red")),
    class = "lssdoc_bad_colors"
  )
  expect_error(
    lss_validate_colors(list(primary = NA_character_)),
    class = "lssdoc_bad_colors"
  )
  expect_error(
    lss_validate_colors(list("#5C9F1A")),  # no names
    class = "lssdoc_bad_colors"
  )
})

test_that("render_documentation accepts a colors override and runs end-to-end", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  path <- system.file("extdata", "demo_survey.lss", package = "lssdoc")
  skip_if_not(file.exists(path))
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out), add = TRUE)
  render_documentation(
    small_lss(), out,
    languages = c("fr", "de"),
    colors = list(primary = "#5C9F1A", accent = "#7FA82E")
  )
  expect_true(file.exists(out))
  expect_true(file.size(out) > 10000L)
})

# ---- the .pdf route ----------------------------------------------------------

test_that("lss_detect_output_format reads both extensions and refuses a third", {
  expect_identical(lss_detect_output_format("a.docx"), "docx")
  expect_identical(lss_detect_output_format("a.PDF"), "pdf")
  expect_error(lss_detect_output_format("a.odt"), class = "lssdoc_bad_output_ext")
})

test_that("the .pdf route renders a temporary .docx and converts it", {
  # The conversion itself needs LibreOffice, which CI does not have: what is
  # under test here is the ROUTE -- a temporary .docx, handed to the
  # converter with the caller's own output path.
  seen <- NULL
  testthat::local_mocked_bindings(
    .render_documentation_docx = function(lss, output, ...) {
      file.create(output)
      invisible(output)
    },
    .docx_to_pdf = function(docx, pdf) {
      seen <<- c(docx = docx, pdf = pdf)
      invisible(pdf)
    }
  )
  out <- tempfile(fileext = ".pdf")
  .render_documentation_pdf(structure(list(), class = "lss"), out)
  expect_match(seen[["docx"]], "[.]docx$")
  expect_identical(seen[["pdf"]], out)
})

# ---- one size for the running header and the page counter -----------------

# The sizes (w:sz, in half-points) of the runs of the header parts and of
# the footer parts of the document at `path`.
rd_running_sizes <- function(path) {
  dir <- tempfile()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  utils::unzip(path, exdir = dir)
  sizes <- function(kind) {
    parts <- list.files(file.path(dir, "word"),
                        sprintf("^%s[0-9]*\\.xml$", kind), full.names = TRUE)
    unlist(lapply(parts, function(p) {
      x <- xml2::read_xml(p)
      xml2::xml_attr(xml2::xml_find_all(x, ".//w:rPr/w:sz", parity_w), "val")
    }))
  }
  list(header = sizes("header"), footer = sizes("footer"))
}

test_that("the running header and the page counter share one size", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out), add = TRUE)
  for (size in c(10L, 12L)) {
    suppressMessages(render_documentation(small_lss(), out, base_size = size))
    sz <- rd_running_sizes(out)
    expect_true(length(sz$header) > 0L, info = size)
    expect_true(length(sz$footer) > 0L, info = size)
    # theme$size_meta, base_size - 2, in half-points.
    expect_identical(unique(c(sz$header, sz$footer)),
                     as.character(2L * (size - 2L)), info = size)
  }
  # The audit builds its footer with the same function.
  suppressMessages(render_audit(small_lss(), out))
  expect_identical(unique(rd_running_sizes(out)$footer), "16")
})

test_that("the formula of a computed question: a row of the card and of the table", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  expect_true("equation" %in% eval(formals(render_documentation)$show_attrs))
  expect_true("equation" %in% eval(formals(.render_documentation_docx)$show_attrs))
  lss <- demo_lss()
  lss$questions <- lss$questions[lss$questions$title == "imc", , drop = FALSE]
  formula <- "round((weight / ((height/100)*(height/100))), 1)"
  w <- c(w = "http://schemas.openxmlformats.org/wordprocessingml/2006/main")
  render_xml <- function(lss, ...) {
    out <- tempfile(fileext = ".docx")
    dir <- tempfile()
    on.exit(unlink(c(out, dir), recursive = TRUE), add = TRUE)
    suppressMessages(suppressWarnings(
      render_documentation(lss, out, languages = c("en", "fr"),
                           show_audit = FALSE, ...)
    ))
    utils::unzip(out, exdir = dir)
    xml2::read_xml(file.path(dir, "word", "document.xml"))
  }
  # The rows of the tables: each its w:tr and the texts of its cells.
  rows_of <- function(doc) {
    lapply(xml2::xml_find_all(doc, "//w:tbl/w:tr", w), function(tr) {
      tcs <- xml2::xml_find_all(tr, "w:tc", w)
      list(tr = tr, tcs = tcs, cells = vapply(tcs, xml2::xml_text, ""))
    })
  }
  with_formula <- function(rows) {
    Filter(function(r) formula %in% r$cells, rows)
  }
  span <- function(tc) {
    v <- xml2::xml_attr(xml2::xml_find_first(tc, "w:tcPr/w:gridSpan", w),
                        "val")
    if (is.na(v)) 1L else as.integer(v)
  }

  # Cards, chrome in French: the row carries the label of the chrome, and
  # the formula without its braces.
  doc <- render_xml(lss, chrome_lang = "fr")
  hit <- with_formula(rows_of(doc))
  expect_length(hit, 1L)
  expect_true("\u00C9quation" %in% hit[[1]]$cells)
  expect_false(grepl("{round(", xml2::xml_text(doc), fixed = TRUE))

  # Table: one row right under the Question row of imc, the label in the
  # Field column, the formula once across the two language columns in the
  # code font, every other cell empty.
  rows <- rows_of(render_xml(lss, template = "table", chrome_lang = "en"))
  k <- which(vapply(rows, function(r) formula %in% r$cells, logical(1)))
  expect_length(k, 1L)
  expect_true("imc" %in% rows[[k - 1L]]$cells)
  cells <- rows[[k]]$cells
  expect_identical(cells[[1]], "Equation")
  j <- which(cells == formula)
  expect_length(j, 1L)
  expect_identical(span(rows[[k]]$tcs[[j]]), 2L)
  expect_identical(length(cells), 8L)
  expect_true(all(cells[-c(1L, j)] == ""))
  font <- xml2::xml_attr(
    xml2::xml_find_first(rows[[k]]$tcs[[j]], ".//w:r/w:rPr/w:rFonts", w),
    "ascii"
  )
  expect_identical(font, "Consolas")

  # No row with show_attrs = character(0), in the cards or the table.
  for (tpl in c("cards", "table")) {
    none <- rows_of(render_xml(lss, template = tpl, chrome_lang = "en",
                               show_attrs = character(0)))
    expect_length(with_formula(none), 0L)
  }
  # No row for a computed question without the attribute.
  bare <- lss
  qa <- bare$question_attributes
  bare$question_attributes <- qa[qa$attribute != "equation", , drop = FALSE]
  rows <- rows_of(render_xml(bare, template = "table", chrome_lang = "en"))
  expect_false(any(vapply(rows, function(r) "Equation" %in% r$cells,
                          logical(1))))
})

# ---- show_technical_attrs is deprecated -----------------------------------

# Render small_lss() quietly with `...` and return the warnings raised and
# the texts of the document, the time stamp of the cover left out.
rd_texts <- function(...) {
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out), add = TRUE)
  warns <- list()
  withCallingHandlers(
    suppressMessages(render_documentation(
      small_lss("en"), out, chrome_lang = "en", show_audit = FALSE, ...
    )),
    warning = function(w) {
      warns[[length(warns) + 1L]] <<- w
      invokeRestart("muffleWarning")
    }
  )
  txt <- officer::docx_summary(officer::read_docx(out))$text
  txt <- txt[!is.na(txt)]
  list(warnings = warns,
       texts = txt[!grepl("^\\d{4}-\\d{2}-\\d{2} \\d{2}:\\d{2}$", txt)])
}

test_that("show_technical_attrs warns that it is deprecated and changes nothing", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  expect_null(formals(render_documentation)$show_technical_attrs)
  ref <- rd_texts()
  expect_length(ref$warnings, 0L)
  expect_length(rd_texts(show_technical_attrs = NULL)$warnings, 0L)
  for (v in c(TRUE, FALSE)) {
    got <- rd_texts(show_technical_attrs = v)
    expect_length(got$warnings, 1L)
    w <- got$warnings[[1]]
    expect_s3_class(w, "lssdoc_deprecated")
    expect_s3_class(w, "lssdoc_warning")
    expect_match(conditionMessage(w), "show_technical_attrs", fixed = TRUE)
    expect_match(conditionMessage(w), "deprecated", fixed = TRUE)
    expect_match(conditionMessage(w), "never had an effect", fixed = TRUE)
    expect_match(conditionMessage(w), "Remove it", fixed = TRUE)
    expect_identical(got$texts, ref$texts)
  }
})

test_that("the internal renderers no longer take show_technical_attrs", {
  for (f in list(.render_documentation_docx, lss_render_group,
                 lss_render_question_block, lss_render_compound_question,
                 lss_render_leaf_item)) {
    expect_false("show_technical_attrs" %in% names(formals(f)))
  }
})

# ---- the default of show_attrs ---------------------------------------------

test_that("the default of show_attrs holds only names that print something", {
  want <- c("prefix", "suffix", "validation", "equation", "time_limit")
  expect_identical(eval(formals(render_documentation)$show_attrs), want)
  expect_identical(eval(formals(.render_documentation_docx)$show_attrs), want)
})

# ---- the cover rows of the privacy and administration settings ------------

# The rows of the metadata table of the cover of `lss`, "label = value",
# with both optional blocks on, in the chrome language `lang`.
rd_cover_rows <- function(lss, lang = "en") {
  th <- lss_render_theme()
  th$chrome <- lss_chrome_strings(lang)
  doc <- lss_render_cover(officer::read_docx(), lss, lss_model(lss), th,
                          show_privacy_settings = TRUE,
                          show_admin_settings = TRUE)
  out <- tempfile(fileext = ".docx")
  dir <- tempfile()
  on.exit(unlink(c(out, dir), recursive = TRUE), add = TRUE)
  print(doc, target = out)
  utils::unzip(out, exdir = dir)
  x <- xml2::read_xml(file.path(dir, "word", "document.xml"))
  rows <- parity_table_rows(xml2::xml_find_first(x, "//w:tbl", parity_w))
  vapply(rows, paste, "", collapse = " = ")
}

# small_lss() in English with the five privacy settings set to `values`.
rd_privacy_lss <- function(values) {
  lss <- small_lss("en")
  for (col in names(values)) lss$surveys[[col]] <- values[[col]]
  lss
}

test_that("the row of allowsave reads allowsave, under its new label", {
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  expect_identical(
    vapply(c("en", "fr", "de", "es", "it"),
           function(lg) lss_chrome_strings(lg)$cover_save_partial, ""),
    c(en = "Save and resume", fr = "Sauvegarde et reprise",
      de = "Speichern und fortfahren", es = "Guardar y continuar",
      it = "Salvataggio e ripresa")
  )
  rows <- rd_cover_rows(rd_privacy_lss(list(allowsave = "Y")))
  expect_true("Save and resume = Yes" %in% rows)
  rows <- rd_cover_rows(rd_privacy_lss(list(allowsave = "N")))
  expect_true("Save and resume = No" %in% rows)
  # A column named `save` is not a field of LimeSurvey: no row.
  lss <- rd_privacy_lss(list(save = "Y"))
  lss$surveys$allowsave <- NULL
  expect_false(any(startsWith(rd_cover_rows(lss), "Save and resume")))
  rows <- rd_cover_rows(rd_privacy_lss(list(allowsave = "Y")), "fr")
  expect_true("Sauvegarde et reprise = Oui" %in% rows)
})

test_that("an inherited privacy setting prints no row; another value prints as stored", {
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  ch <- lss_chrome_strings("en")
  labels <- c(anonymized = ch$cover_anonymized,
              allowsave = ch$cover_save_partial,
              datestamp = ch$cover_timestamp,
              ipaddr = ch$cover_ip_recorded,
              refurl = ch$cover_referrer_recorded)
  all_i <- as.list(stats::setNames(rep("I", 5L), names(labels)))
  rows <- rd_cover_rows(rd_privacy_lss(all_i))
  for (lab in labels) {
    expect_false(any(startsWith(rows, paste0(lab, " = "))), info = lab)
  }
  rows <- rd_cover_rows(rd_privacy_lss(list(
    anonymized = "Y", allowsave = "I", datestamp = "N", ipaddr = "X",
    refurl = "I"
  )))
  mine <- Reduce(`|`, lapply(labels, function(l) {
    startsWith(rows, paste0(l, " = "))
  }))
  got <- rows[mine]
  expect_identical(got, c("Anonymized = Yes", "Timestamp = No",
                          "IP recorded = X"))
})

test_that("the cover has no row for the field active, which no export holds", {
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  for (lg in c("en", "fr", "de", "es", "it")) {
    expect_false("cover_active" %in% names(lss_chrome_strings(lg)), info = lg)
  }
  lss <- small_lss("en")
  lss$surveys$active <- "Y"
  rows <- rd_cover_rows(lss)
  expect_false(any(startsWith(rows, "Active")))
})

test_that("the cover names each language with its code", {
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  # A code the package has no name for stays alone: "pt-BR".
  named <- c(fr = "Fran\u00e7ais (fr)", de = "Deutsch (de)",
             en = "English (en)", `pt-BR` = "pt-BR")
  for (langs in list(c("fr", "de"), c("en", "pt-BR"))) {
    lss <- small_lss(langs)
    want <- paste("Languages =", paste(named[lss$languages], collapse = ", "))
    expect_true(want %in% rd_cover_rows(lss), info = want)
  }
})

# ---- the row of language names ---------------------------------------------

# small_lss() in `languages` with a description, a welcome text, an end text
# and the three texts of the consent block: every table that can open with
# the row of language names is printed.
rd_blocks_lss <- function(languages) {
  lss <- small_lss(languages)
  ls <- lss$survey_language_settings
  for (f in c("surveyls_description", "surveyls_welcometext",
              "surveyls_endtext", "surveyls_policy_notice",
              "surveyls_policy_notice_label", "surveyls_policy_error")) {
    ls[[f]] <- paste(f, ls$surveyls_language)
  }
  lss$survey_language_settings <- ls
  lss$surveys$showsurveypolicynotice <- "2"
  lss
}

# The tables of a document read back by parity_read_docx() that may open
# with the row of language names: the item table of each card (the table
# after a meta band) and the tables of the text blocks and of the consent
# block (those that print a field of the survey). One row per table: its
# kind, its first row (the cells joined by " | ") and whether each cell of
# that row has a rule on its top edge.
rd_language_tables <- function(doc) {
  tbls <- xml2::xml_find_all(doc$xml, "/w:document/w:body/w:tbl", parity_w)
  first <- vapply(doc$tables, function(t) paste(t[[1]], collapse = " | "), "")
  card <- c(FALSE, startsWith(first, "No | Variable")[-length(first)])
  block <- vapply(doc$tables, function(t) {
    any(grepl("surveyls_", unlist(t), fixed = TRUE))
  }, logical(1))
  top <- vapply(tbls, function(t) {
    tcs <- xml2::xml_find_all(t, "w:tr[1]/w:tc", parity_w)
    val <- xml2::xml_attr(
      xml2::xml_find_first(tcs, "w:tcPr/w:tcBorders/w:top", parity_w), "val"
    )
    all(val %in% "single")
  }, logical(1))
  keep <- card | block
  data.frame(kind = ifelse(card, "card", "block")[keep], first = first[keep],
             top = top[keep], stringsAsFactors = FALSE)
}

test_that("one language: no row of language names, a rule on top instead", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  doc <- parity_render(rd_blocks_lss("en"), "cards", languages = "en")
  tabs <- rd_language_tables(doc)
  # A card for each question at least, three text blocks and three tables
  # of the consent block, each opening on its own text.
  expect_true(sum(tabs$kind == "card") >= 3L)
  expect_identical(sum(tabs$kind == "block"), 6L)
  expect_true(all(startsWith(tabs$first[tabs$kind == "card"], "Question | ")))
  expect_true(all(grepl("surveyls_", tabs$first[tabs$kind == "block"],
                        fixed = TRUE)))
  expect_true(all(tabs$top))
  # The cover names the language.
  expect_true(list(c("Languages", "English (en)")) %in% doc$tables[[1]])
})

test_that("two languages: the row of language names opens each table", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  doc <- parity_render(rd_blocks_lss(c("en", "fr")), "cards")
  tabs <- rd_language_tables(doc)
  expect_true(sum(tabs$kind == "card") >= 3L)
  expect_identical(sum(tabs$kind == "block"), 6L)
  expect_true(all(tabs$first[tabs$kind == "card"] ==
                    "Language | English | Fran\u00e7ais"))
  expect_true(all(tabs$first[tabs$kind == "block"] ==
                    "English | Fran\u00e7ais"))
})

test_that("show_language_header = TRUE or FALSE forces the row", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  doc <- parity_render(rd_blocks_lss("en"), "cards", languages = "en",
                       show_language_header = TRUE)
  tabs <- rd_language_tables(doc)
  expect_true(all(tabs$first[tabs$kind == "card"] == "Language | English"))
  expect_true(all(tabs$first[tabs$kind == "block"] == "English"))
  doc <- parity_render(rd_blocks_lss(c("en", "fr")), "cards",
                       show_language_header = FALSE)
  tabs <- rd_language_tables(doc)
  expect_true(all(startsWith(tabs$first[tabs$kind == "card"], "Question | ")))
  expect_true(all(grepl("surveyls_", tabs$first[tabs$kind == "block"],
                        fixed = TRUE)))
  expect_true(all(tabs$top))
  # The table template keeps the header row of its dense table, which
  # names the meta columns too.
  doc <- parity_render(rd_blocks_lss("en"), "table", languages = "en",
                       show_language_header = FALSE)
  big <- Filter(function(t) identical(t[[1]][3], "Variable"), doc$tables)
  expect_identical(big[[1]][[1]][8], "English")
})

test_that("show_language_header takes NULL, TRUE or FALSE", {
  lss <- small_lss("en")
  for (bad in list("yes", NA, c(TRUE, FALSE), 1L)) {
    expect_error(
      render_documentation(lss, tempfile(fileext = ".docx"),
                           show_language_header = bad),
      class = "lssdoc_bad_flag"
    )
  }
})
