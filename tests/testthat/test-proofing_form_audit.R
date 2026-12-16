# render_audit(), write_form_docx() and lss_template_docx() declare their
# languages to Word as render_documentation() does: the first in styles.xml,
# the chrome and the other languages on their runs, no proofing for the
# code.

FW <- c(w = "http://schemas.openxmlformats.org/wordprocessingml/2006/main")

# The body and the styles of a written .docx.
fa_parts <- function(path) {
  dir <- tempfile()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  utils::unzip(path, exdir = dir)
  list(doc = xml2::read_xml(file.path(dir, "word", "document.xml")),
       styles = xml2::read_xml(file.path(dir, "word", "styles.xml")))
}

fa_audit <- function(lss, ...) {
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out), add = TRUE)
  suppressMessages(render_audit(lss, out, ...))
  fa_parts(out)
}

fa_form <- function(spec, ...) {
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out), add = TRUE)
  suppressMessages(write_form_docx(spec, out, ...))
  fa_parts(out)
}

fa_default <- function(parts) {
  xml2::xml_attr(
    xml2::xml_find_first(parts$styles, "//w:docDefaults//w:lang", FW),
    "w:val", FW
  )
}

# The runs of `node` that show text, with their tag ("" for none) and
# whether they carry w:noProof.
fa_runs <- function(node) {
  runs <- xml2::xml_find_all(node, ".//w:r[w:t[normalize-space(.) != '']]", FW)
  tag <- xml2::xml_attr(xml2::xml_find_first(runs, "w:rPr/w:lang", FW),
                        "w:val", FW)
  tag[is.na(tag)] <- ""
  data.frame(
    text = xml2::xml_text(runs),
    tag = tag,
    noproof = !vapply(xml2::xml_find_first(runs, "w:rPr/w:noProof", FW),
                      inherits, NA, "xml_missing"),
    stringsAsFactors = FALSE
  )
}

# The table of the body whose first row reads `head`.
fa_table <- function(doc, head) {
  tbls <- xml2::xml_find_all(doc, "/w:document/w:body/w:tbl", FW)
  hit <- Filter(function(t) identical(parity_table_rows(t)[[1]], head), tbls)
  hit[[1]]
}

# The cells of a row: one node per cell.
fa_cells <- function(tbl, row) {
  xml2::xml_find_all(xml2::xml_find_all(tbl, "w:tr", FW)[[row]], "w:tc", FW)
}

fa_marks <- function(doc) {
  xml2::xml_find_all(doc, "//w:tblDescription", FW)
}

# ---- render_audit() -----------------------------------------------------------

test_that("the audit report declares its languages", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  # The demo opens in English: the French labels carry their tag, the
  # messages of the audit, in English, need none.
  parts <- fa_audit(demo_lss(), chrome_lang = "fr")
  expect_identical(fa_default(parts), "en-GB")
  ch <- lss_chrome_strings("fr")
  head <- c(ch$audit_col_check, ch$audit_col_location,
            ch$audit_col_language, ch$audit_col_message)
  tbl <- fa_table(parts$doc, head)
  expect_true(all(fa_runs(fa_cells(tbl, 1L))$tag == "fr-FR"))
  paras <- fa_runs(xml2::xml_find_all(parts$doc, "/w:document/w:body/w:p", FW))
  expect_identical(paras$tag[paras$text == ch$audit_findings_title], "fr-FR")
  cover <- fa_runs(fa_cells(xml2::xml_find_first(parts$doc, "//w:body/w:tbl",
                                                 FW), 1L)[[1]])
  expect_identical(cover$tag, "fr-FR")
  # The check is an identifier: no proofing.
  body <- fa_cells(tbl, 2L)
  expect_true(all(fa_runs(body[[1]])$noproof))
  expect_true(all(fa_runs(body[[4]])$tag == ""))
  expect_length(fa_marks(parts$doc), 0L)

  # proofing_lang gives the tag of the chrome too.
  parts <- fa_audit(demo_lss(), chrome_lang = "fr",
                    proofing_lang = c(fr = "fr-CH"))
  expect_identical(fa_default(parts), "en-GB")
  tbl <- fa_table(parts$doc, head)
  expect_true(all(fa_runs(fa_cells(tbl, 1L))$tag == "fr-CH"))
})

test_that("the messages of the audit are declared in English", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  parts <- fa_audit(flawed_lss(), languages = c("fr", "en"))
  expect_identical(fa_default(parts), "fr-FR")
  ch <- lss_chrome_strings("fr")
  tbls <- xml2::xml_find_all(parts$doc, "/w:document/w:body/w:tbl", FW)
  head <- c(ch$audit_col_check, ch$audit_col_location,
            ch$audit_col_language, ch$audit_col_message)
  tbls <- Filter(function(t) identical(parity_table_rows(t)[[1]], head), tbls)
  expect_gt(length(tbls), 0L)
  for (tbl in tbls) {
    trs <- xml2::xml_find_all(tbl, "w:tr", FW)
    # The header follows the first language: no tag.
    expect_true(all(fa_runs(trs[[1]])$tag == ""))
    for (r in seq_along(trs)[-1]) {
      cells <- fa_cells(tbl, r)
      expect_true(all(fa_runs(cells[[1]])$noproof))
      expect_true(all(fa_runs(cells[[2]])$tag == "en-GB"))
      expect_true(all(fa_runs(cells[[3]])$noproof))
      expect_true(all(fa_runs(cells[[4]])$tag == "en-GB"))
    }
  }
  expect_length(fa_marks(parts$doc), 0L)
})

test_that("the PDF path of the audit passes proofing_lang on", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  # The conversion is replaced by a copy of the Word file it receives.
  local_mocked_bindings(.docx_to_pdf = function(docx, pdf) {
    file.copy(docx, pdf, overwrite = TRUE)
    invisible(pdf)
  })
  out <- tempfile(fileext = ".pdf")
  on.exit(unlink(out), add = TRUE)
  suppressMessages(render_audit(flawed_lss(), out, languages = c("fr", "en"),
                                proofing_lang = c(fr = "fr-CH")))
  expect_identical(fa_default(fa_parts(out)), "fr-CH")
})

# ---- write_form_docx() --------------------------------------------------------

test_that("the form declares the language of each row", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  spec <- lss_example_spec(kinds = c("single", "multiple", "text"),
                           languages = c("fr", "en"))
  parts <- fa_form(spec, lang = "de", hints = TRUE)
  expect_identical(fa_default(parts), "fr-FR")
  ch <- lss_chrome_strings("de")
  code_keys <- c(ch$meta_type, ch$meta_filter, ch$cover_languages,
                 ch$item_exclusive, ch$quota_condition)
  tbls <- xml2::xml_find_all(parts$doc, "/w:document/w:body/w:tbl", FW)
  expect_gt(length(tbls), 3L)
  seen <- character(0)
  for (tbl in tbls) {
    trs <- xml2::xml_find_all(tbl, "w:tr", FW)
    for (r in seq_along(trs)) {
      cells <- xml2::xml_find_all(trs[[r]], "w:tc", FW)
      # The keys, their hints and the block word: the German chrome.
      key <- fa_runs(cells[[1]])
      expect_true(all(key$tag == "de-DE"))
      value <- fa_runs(cells[[2]])
      if (!nrow(value)) next
      lg <- regmatches(key$text[1], regexpr("(?<=\\[)[a-z]+(?=\\]$)",
                                            key$text[1], perl = TRUE))
      if (r == 1L) {
        # The code of the question, in the title row.
        expect_true(all(value$noproof))
        seen <- c(seen, "title")
      } else if (length(lg)) {
        expect_true(all(value$tag == c(fr = "", en = "en-GB")[[lg]]),
                    info = key$text[1])
        seen <- c(seen, lg)
      } else if (key$text[1] %in% code_keys) {
        expect_true(all(value$noproof), info = key$text[1])
        seen <- c(seen, "code")
      }
    }
  }
  expect_true(all(c("title", "fr", "en", "code") %in% seen))
  # Every run in the code font is left out of proofing.
  runs <- xml2::xml_find_all(parts$doc, "//w:body//w:r", FW)
  fonts <- xml2::xml_attr(xml2::xml_find_first(runs, "w:rPr/w:rFonts", FW),
                          "w:ascii", FW)
  noproof <- !vapply(xml2::xml_find_first(runs, "w:rPr/w:noProof", FW),
                     inherits, NA, "xml_missing")
  expect_true(any(fonts %in% "Consolas"))
  expect_true(all(noproof[fonts %in% "Consolas"]))
  # The title of the survey, in the first language: no tag.
  title <- fa_runs(xml2::xml_find_first(parts$doc, "//w:body/w:p", FW))
  expect_identical(title$tag, "")
  expect_length(fa_marks(parts$doc), 0L)
})

test_that("proofing_lang gives the tags of the form", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  spec <- lss_example_spec(kinds = "single", languages = c("fr", "en"))
  parts <- fa_form(spec, lang = "fr",
                   proofing_lang = c(fr = "fr-CH", en = "en-US"))
  expect_identical(fa_default(parts), "fr-CH")
  runs <- fa_runs(parts$doc)
  expect_setequal(unique(runs$tag), c("", "en-US"))
  expect_true("Do you agree to take part in this survey?" %in%
                runs$text[runs$tag == "en-US"])
})

test_that("lss_template_docx() passes proofing_lang on", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out), add = TRUE)
  suppressMessages(lss_template_docx(out, lang = "fr", kinds = "single",
                                     proofing_lang = "fr-CH"))
  parts <- fa_parts(out)
  expect_identical(fa_default(parts), "fr-CH")
  # A form in one language, with labels in that language: no run needs a
  # tag of its own.
  expect_length(xml2::xml_find_all(parts$doc, "//w:r/w:rPr/w:lang", FW), 0L)
})

test_that("a form written with proofing_lang reads back the same", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  spec <- lss_example_spec(kinds = c("single", "multiple", "array", "text"),
                           languages = c("fr", "en"))
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  suppressMessages(write_form_docx(spec, path, lang = "de",
                                   proofing_lang = c(fr = "fr-CH",
                                                     en = "en-US")))
  back <- suppressMessages(read_form_docx(path))
  expect_identical(canonical_spec(back), canonical_spec(spec))
})

# ---- a wrong proofing_lang ------------------------------------------------------

test_that("a wrong proofing_lang stops each writer with a classed error", {
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  out <- tempfile(fileext = ".docx")
  spec <- lss_example_spec(kinds = "single", languages = c("fr", "en"))
  for (value in list("fr CH", c(it = "it-CH"), "fr-CH", NA_character_)) {
    expect_error(suppressMessages(render_audit(flawed_lss(), out,
                                               proofing_lang = value)),
                 class = "lssdoc_bad_proofing_lang")
    expect_error(write_form_docx(spec, out, proofing_lang = value),
                 class = "lssdoc_bad_proofing_lang")
    expect_error(lss_template_docx(out, languages = c("fr", "en"),
                                   kinds = "single", proofing_lang = value),
                 class = "lssdoc_bad_proofing_lang")
  }
  expect_false(file.exists(out))
})
