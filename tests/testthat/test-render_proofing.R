# render_documentation() declares the languages of the document to Word: the
# first in styles.xml, the others on the runs of their columns, the chrome
# on its runs when it differs from the first language, and no proofing for
# the code.

PW <- c(w = "http://schemas.openxmlformats.org/wordprocessingml/2006/main")

# Render quietly and read the parts back: the body, the styles and the
# running headers.
proof_render <- function(lss, ...) {
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out), add = TRUE)
  suppressMessages(suppressWarnings(render_documentation(lss, out, ...)))
  dir <- tempfile()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  utils::unzip(out, exdir = dir)
  read <- function(f) xml2::read_xml(file.path(dir, "word", f))
  headers <- list.files(file.path(dir, "word"),
                        pattern = "^header[0-9]*[.]xml$")
  list(doc = read("document.xml"), styles = read("styles.xml"),
       headers = lapply(headers, read))
}

# The tag of the whole document, in styles.xml.
proof_default <- function(parts) {
  xml2::xml_attr(
    xml2::xml_find_first(parts$styles, "//w:docDefaults//w:lang", PW),
    "w:val", PW
  )
}

# The tag of each run, "" for a run without one.
proof_tags <- function(runs) {
  tags <- xml2::xml_attr(xml2::xml_find_first(runs, "w:rPr/w:lang", PW),
                         "w:val", PW)
  tags[is.na(tags)] <- ""
  tags
}

# The cells of a table that hold text: the row, the grid column where the
# cell starts, its span, its text and the tags of its runs.
proof_cells <- function(tbl) {
  out <- list()
  trs <- xml2::xml_find_all(tbl, "w:tr", PW)
  for (r in seq_along(trs)) {
    col <- 1L
    for (tc in xml2::xml_find_all(trs[[r]], "w:tc", PW)) {
      span <- xml2::xml_attr(
        xml2::xml_find_first(tc, "w:tcPr/w:gridSpan", PW), "w:val", PW
      )
      span <- if (is.na(span)) 1L else as.integer(span)
      runs <- xml2::xml_find_all(
        tc, ".//w:r[w:t[normalize-space(.) != '']]", PW
      )
      if (length(runs)) {
        out[[length(out) + 1L]] <- data.frame(
          row = r, col = col, span = span,
          text = paste(xml2::xml_text(runs), collapse = ""),
          lang = paste(unique(proof_tags(runs)), collapse = ","),
          stringsAsFactors = FALSE
        )
      }
      col <- col + span
    }
  }
  do.call(rbind, out)
}

# The tables of the body whose first row reads `head`.
proof_find <- function(doc, head) {
  tbls <- xml2::xml_find_all(doc, "/w:document/w:body/w:tbl", PW)
  Filter(function(t) identical(parity_table_rows(t)[[1]], head), tbls)
}

# Their cells, stacked.
proof_tables <- function(doc, head) {
  do.call(rbind, lapply(proof_find(doc, head), proof_cells))
}

# Whether each run of the body is set in the code font, and whether it
# carries w:noProof.
proof_code <- function(doc, font = "Consolas") {
  runs <- xml2::xml_find_all(doc, "//w:body//w:r", PW)
  fonts <- xml2::xml_attr(xml2::xml_find_first(runs, "w:rPr/w:rFonts", PW),
                          "w:ascii", PW)
  list(
    code = fonts %in% font,
    noproof = !vapply(xml2::xml_find_first(runs, "w:rPr/w:noProof", PW),
                      inherits, NA, "xml_missing")
  )
}

proof_marks <- function(doc) {
  xml2::xml_find_all(doc, "//w:tblDescription | //w:tblCaption", PW)
}

test_that("the tags derive from the language codes or are given", {
  expect_identical(
    lss_proofing_tags(NULL, c("fr", "de-CH", "en", "nl", "de-informal")),
    c("fr-FR", "de-CH", "en-GB", "nl", "de-DE")
  )
  expect_identical(lss_proofing_tags(c(fr = "fr-CH", de = "de-CH"),
                                     c("fr", "de")),
                   c("fr-CH", "de-CH"))
  # Named in any order; a language without a name keeps its derived tag.
  expect_identical(lss_proofing_tags(c(de = "de-CH"), c("fr", "de")),
                   c("fr-FR", "de-CH"))
  expect_identical(lss_proofing_tags("fr-CH", "fr"), "fr-CH")
  theme <- list(lang_tags = c(fr = "fr-CH", de = "de-CH"), chrome_lang = "de")
  expect_identical(lss_proofing_tag(theme, "de"), "de-CH")
  # A German chrome follows the German content.
  expect_identical(lss_proofing_tag(theme, "chrome"), "de-CH")
  expect_identical(lss_proofing_tag(theme, "en"), "en-GB")
  # The first language and an empty role need no tag.
  expect_null(lss_proofing_tag(theme, "fr"))
  expect_null(lss_proofing_tag(theme, ""))
  theme$chrome_lang <- "fr"
  expect_null(lss_proofing_tag(theme, "chrome"))
  expect_null(lss_proofing_tag(list(), "de"))
})

test_that("a table that needs no tag is left unmarked", {
  skip_if_not_installed("flextable")
  ft <- flextable::flextable(data.frame(fr = "a", de = "b"))
  theme <- list(lang_tags = c(fr = "fr-FR", de = "de-DE"), chrome_lang = "fr")
  expect_null(lss_proofing_mark(ft, theme, c("fr", "chrome"))$
                properties$word_description)
  expect_null(lss_proofing_mark(ft, list(), c("fr", "de"))$
                properties$word_description)
  expect_identical(
    lss_proofing_mark(ft, theme, c("fr", "de"))$properties$word_description,
    "lssdoc-lang|1|-,de-DE|-,de-DE|-|-"
  )
})

test_that("a wrong proofing_lang stops with a classed error", {
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  lss <- small_lss(c("fr", "de"))
  out <- tempfile(fileext = ".docx")
  bad <- list("fr-CH", c("fr CH", "de-CH"), c("fr-CH", NA), 1:2,
              c("fr-CH", "de-CH", "it-CH"), c("fr-CH", "de-CH"),
              c(it = "it-CH"), c(fr = "fr-CH", fr = "fr-BE"), character(0))
  for (value in bad) {
    expect_error(render_documentation(lss, out, proofing_lang = value),
                 class = "lssdoc_bad_proofing_lang")
  }
  expect_error(render_documentation(lss, out, languages = "fr",
                                    proofing_lang = c("fr-CH", "de-CH")),
               class = "lssdoc_bad_proofing_lang")
  expect_false(file.exists(out))
})

test_that("a document in one language declares it in styles.xml alone", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  parts <- proof_render(small_lss(c("fr", "de")), languages = "fr",
                        show_audit = FALSE)
  expect_identical(proof_default(parts), "fr-FR")
  expect_length(xml2::xml_find_all(parts$doc, "//w:r/w:rPr/w:lang", PW), 0L)
  for (h in parts$headers) {
    expect_length(xml2::xml_find_all(h, "//w:lang", PW), 0L)
  }
  # The code, and nothing else, is left out of proofing.
  code <- proof_code(parts$doc)
  expect_true(any(code$code))
  expect_identical(code$noproof, code$code)
  expect_length(proof_marks(parts$doc), 0L)
})

test_that("the cards declare the language of each column", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  lss <- small_lss(c("en", "fr"))
  parts <- proof_render(lss, languages = c("en", "fr"), show_audit = FALSE)
  expect_identical(proof_default(parts), "en-GB")
  items <- proof_tables(parts$doc,
                        c("Language", lss_language_label(c("en", "fr"))))
  expect_gt(nrow(items), 10L)
  expect_true(all(items$lang[items$col == 3L] == "fr-FR"))
  # The label column follows the chrome, in English. A cell that spans the
  # language columns takes the language of the first.
  expect_true(all(items$lang[items$col < 3L] == ""))
  expect_true(any(items$span == 2L))
  bands <- proof_tables(parts$doc,
                        c("No", "Variable", "Type", "Mandatory", "Filter"))
  expect_gt(nrow(bands), 0L)
  expect_true(all(bands$lang == ""))
  # The welcome text and the names of a group, without a label column.
  group <- lss_model(lss, languages = c("en", "fr"))$groups[[1]]
  pairs <- rbind(
    proof_tables(parts$doc, lss_language_label(c("en", "fr"))),
    proof_tables(parts$doc, unname(unlist(group$names[c("en", "fr")])))
  )
  expect_gt(nrow(pairs), 2L)
  expect_true(all(pairs$lang[pairs$col == 1L] == ""))
  expect_true(all(pairs$lang[pairs$col == 2L] == "fr-FR"))
  # The title of the survey in French, on the cover and in the header.
  titles <- lss_header_titles(lss, c("en", "fr"))
  runs <- xml2::xml_find_all(parts$doc, "/w:document/w:body/w:p//w:r", PW)
  tagged <- proof_tags(runs) != ""
  expect_identical(unique(xml2::xml_text(runs[tagged])), titles[["fr"]])
  expect_identical(unique(proof_tags(runs[tagged])), "fr-FR")
  head <- unlist(lapply(parts$headers, function(h) {
    runs <- xml2::xml_find_all(h, "//w:r[w:t]", PW)
    stats::setNames(proof_tags(runs), xml2::xml_text(runs))
  }))
  expect_identical(head[[titles[["fr"]]]], "fr-FR")
  expect_identical(head[[titles[["en"]]]], "")
  code <- proof_code(parts$doc)
  expect_true(any(code$code))
  expect_identical(code$noproof, code$code)
  expect_length(proof_marks(parts$doc), 0L)
})

test_that("the table template declares the language of each column", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  parts <- proof_render(small_lss(c("en", "fr")), languages = c("en", "fr"),
                        template = "table", show_audit = FALSE)
  tbls <- xml2::xml_find_all(parts$doc, "/w:document/w:body/w:tbl", PW)
  dense <- Filter(function(t) length(parity_table_rows(t)[[1]]) == 9L, tbls)
  expect_length(dense, 1L)
  cells <- proof_cells(dense[[1]])
  expect_true(all(cells$lang[cells$col == 9L] == "fr-FR"))
  expect_true(all(cells$lang[cells$col < 9L] == ""))
  expect_true(any(cells$row == 1L & cells$col == 9L))
  # The variables are codes, in the body font of the table: they are left
  # out of proofing too.
  vars <- xml2::xml_find_all(
    dense[[1]], "w:tr[position() > 1]/w:tc[3]//w:r[w:t[. != '']]", PW
  )
  expect_gt(length(vars), 0L)
  expect_false(any(vapply(xml2::xml_find_first(vars, "w:rPr/w:noProof", PW),
                          inherits, NA, "xml_missing")))
  expect_length(proof_marks(parts$doc), 0L)
})

test_that("the chrome declares its language when it is not the first", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  parts <- proof_render(small_lss(c("en", "fr")), languages = c("en", "fr"),
                        chrome_lang = "de", show_audit = FALSE)
  items <- proof_tables(parts$doc,
                        c("Sprache", lss_language_label(c("en", "fr"))))
  expect_gt(nrow(items), 10L)
  expect_true(all(items$lang[items$col == 1L] == "de-DE"))
  expect_true(all(items$lang[items$col == 3L] == "fr-FR"))
  # A note of the chrome spans the language columns.
  second <- items[items$col == 2L, ]
  expect_true(all(second$lang[second$span == 1L] == ""))
  expect_true(any(second$span == 2L))
  expect_true(all(second$lang[second$span == 2L] == "de-DE"))
  bands <- proof_tables(parts$doc,
                        c("Nr.", "Variable", "Typ", "Pflichtfeld", "Filter"))
  expect_gt(nrow(bands), 0L)
  expect_true(all(bands$lang == "de-DE"))
  # The headings of the sections, the subtitle and the labels of the cover.
  heads <- xml2::xml_find_all(
    parts$doc, "//w:body/w:p[w:pPr/w:outlineLvl[@w:val='0']]//w:r", PW
  )
  expect_gt(length(heads), 0L)
  expect_true(all(proof_tags(heads) == "de-DE"))
  sub <- xml2::xml_find_all(
    parts$doc, "//w:body/w:p//w:r[w:t = 'Fragebogendokumentation']", PW
  )
  expect_identical(proof_tags(sub), "de-DE")
  cover <- proof_cells(xml2::xml_find_first(parts$doc, "//w:body/w:tbl", PW))
  expect_identical(cover$text[1], "Quelldatei")
  expect_true(all(cover$lang[cover$col == 1L] == "de-DE"))
  expect_true(all(cover$lang[cover$col == 2L] == ""))
  expect_length(proof_marks(parts$doc), 0L)
})

test_that("proofing_lang gives the tag of each language", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  parts <- proof_render(small_lss(c("fr", "de")), languages = c("fr", "de"),
                        proofing_lang = c(de = "de-CH", fr = "fr-CH"),
                        show_audit = FALSE)
  expect_identical(proof_default(parts), "fr-CH")
  items <- proof_tables(parts$doc,
                        c("Langue", lss_language_label(c("fr", "de"))))
  expect_gt(nrow(items), 10L)
  expect_true(all(items$lang[items$col == 3L] == "de-CH"))
  expect_true(all(items$lang[items$col < 3L] == ""))
})

test_that("a default value across the language columns takes the first", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  lss <- dv_lss()
  for (template in c("cards", "table")) {
    parts <- proof_render(lss, template = template, chrome_lang = "de",
                          show_audit = FALSE)
    tbls <- xml2::xml_find_all(parts$doc, "/w:document/w:body/w:tbl", PW)
    cells <- do.call(rbind, lapply(tbls, proof_cells))
    alice <- cells[cells$text == "Alice", ]
    expect_identical(nrow(alice), 1L, info = template)
    expect_identical(alice$span, 2L, info = template)
    expect_identical(alice$lang, "", info = template)
    # The defaults of the options of a multiple choice are a sentence of the
    # chrome.
    checked <- cells[grepl("als Vorgabe markiert", cells$text, fixed = TRUE), ]
    expect_gt(nrow(checked), 0L)
    expect_true(all(checked$lang == "de-DE"), info = template)
  }
})

test_that("the findings of the audit are declared in English", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  parts <- proof_render(flawed_lss(), languages = c("fr", "en"))
  ch <- lss_chrome_strings("fr")
  audit <- proof_tables(parts$doc, c(ch$audit_col_severity,
                                     ch$audit_col_location,
                                     ch$audit_col_language,
                                     ch$audit_col_message))
  expect_gt(nrow(audit), 4L)
  expect_true(all(audit$lang[audit$row == 1L] == ""))
  body <- audit[audit$row > 1L, ]
  expect_true(all(body$lang[body$col != 3L] == "en-GB"))
  expect_true(all(body$lang[body$col == 3L] == ""))
})

test_that("w:noProof and w:lang take their place in the run properties", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  # The schema of w:rPr (CT_RPr) puts w:noProof before w:u, w:sz and
  # w:color, and w:lang after every element officer writes.
  first <- function(k, a, b) !(b %in% k) || match(a, k) < match(b, k)
  for (template in c("cards", "table")) {
    parts <- proof_render(small_lss(c("en", "fr")), languages = c("en", "fr"),
                          template = template, chrome_lang = "de")
    kids <- lapply(xml2::xml_find_all(parts$doc, "//w:r/w:rPr", PW),
                   function(r) xml2::xml_name(xml2::xml_children(r)))
    np <- Filter(function(k) "noProof" %in% k, kids)
    lg <- Filter(function(k) "lang" %in% k, kids)
    expect_gt(length(np), 0L)
    expect_gt(length(lg), 0L)
    for (b in c("u", "sz", "color")) {
      expect_true(all(vapply(np, first, NA, "noProof", b)),
                  info = paste(template, b))
    }
    expect_true(all(vapply(lg, function(k) k[length(k)] == "lang", NA)),
                info = template)
  }
})
