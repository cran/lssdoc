# The show_consent data-protection / consent front-matter block.

test_that("show_consent renders the policy notice and consent checkbox", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  path <- system.file("extdata", "demo_survey.lss", package = "lssdoc")
  skip_if_not(file.exists(path))
  out <- demo_docx(chrome_lang = "en", from_path = TRUE)
  txt <- paste(
    officer::docx_summary(officer::read_docx(out))$text, collapse = " | "
  )
  expect_true(grepl("Data protection and consent", txt, fixed = TRUE))
  # The consent checkbox glyph precedes the localized label.
  expect_true(grepl("□", txt))
  expect_true(grepl("I have read and accept", txt, fixed = TRUE))
  # The notice text itself is surfaced.
  expect_true(grepl("does not collect any real data", txt, fixed = TRUE))
})

test_that("show_consent = FALSE omits the consent block", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  path <- system.file("extdata", "demo_survey.lss", package = "lssdoc")
  skip_if_not(file.exists(path))
  # A small survey that shows the policy notice: the block is there by
  # default, and gone with show_consent = FALSE.
  lss <- small_lss(c("en", "fr"))
  lss$surveys$showsurveypolicynotice <- "2"
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out), add = TRUE)
  render_documentation(lss, out, chrome_lang = "en")
  txt <- paste(
    officer::docx_summary(officer::read_docx(out))$text, collapse = " | "
  )
  expect_true(grepl("Data protection and consent", txt, fixed = TRUE))
  render_documentation(lss, out, chrome_lang = "en", show_consent = FALSE)
  txt <- paste(
    officer::docx_summary(officer::read_docx(out))$text, collapse = " | "
  )
  expect_false(grepl("Data protection and consent", txt, fixed = TRUE))
})

# ---- the box LimeSurvey draws without a label ------------------------------

# small_lss() in English and French with `showsurveypolicynotice` set to
# `show` (NULL drops the column), and the label and the notice of the box in
# each language (English then French).
cs_lss <- function(show, labels = c("", ""), notices = c("", "")) {
  lss <- small_lss(c("en", "fr"))
  lss$surveys$showsurveypolicynotice <- show
  ls <- lss$survey_language_settings
  ix <- match(ls$surveyls_language, c("en", "fr"))
  ls$surveyls_policy_notice <- notices[ix]
  ls$surveyls_policy_notice_label <- labels[ix]
  lss$survey_language_settings <- ls
  lss
}

# Render `lss` in English and French, read back by parity_read_docx().
cs_render <- function(lss, template = "cards", chrome_lang = "en") {
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out), add = TRUE)
  suppressMessages(suppressWarnings(render_documentation(
    lss, out, languages = c("en", "fr"), template = template,
    chrome_lang = chrome_lang, show_audit = FALSE
  )))
  parity_read_docx(out)
}

# The paragraphs of the body whose whole text is `text` (an entry of the
# table of contents, a heading).
cs_paragraphs <- function(doc, text) {
  ps <- xml2::xml_find_all(doc$xml, "/w:document/w:body/w:p", parity_w)
  sum(vapply(ps, parity_node_text, "") == text)
}

# The text of a run.
cs_run_text <- function(r) {
  paste(xml2::xml_text(xml2::xml_find_all(r, "w:t", parity_w)), collapse = "")
}

# TRUE when the run `r` sets the property `tag` ("b", "i") on: the element
# is there and its w:val, if any, is not "0" or "false".
cs_on <- function(r, tag) {
  x <- xml2::xml_find_first(r, paste0("w:rPr/w:", tag), parity_w)
  if (inherits(x, "xml_missing")) return(FALSE)
  v <- xml2::xml_attr(x, "val")
  is.na(v) || !(v %in% c("0", "false"))
}

test_that("consent_default_label in the five chrome languages", {
  expect_identical(
    vapply(c("en", "fr", "de", "es", "it"),
           function(lg) lss_chrome_strings(lg)$consent_default_label, ""),
    c(en = "LimeSurvey's default text",
      fr = "Texte par d\u00e9faut de LimeSurvey",
      de = "Standardtext von LimeSurvey",
      es = "Texto predeterminado de LimeSurvey",
      it = "Testo predefinito di LimeSurvey")
  )
})

test_that("lss_consent_present() follows showsurveypolicynotice", {
  langs <- c("en", "fr")
  expect_true(lss_consent_present(cs_lss("1"), langs))
  expect_true(lss_consent_present(cs_lss("2"), langs))
  expect_false(lss_consent_present(
    cs_lss("0", labels = c("I agree", "J'accepte"), notices = c("N", "A")),
    langs
  ))
  # Without the column: a notice or a label in one language, as before.
  expect_false(lss_consent_present(cs_lss(NULL), langs))
  expect_true(lss_consent_present(cs_lss(NULL, labels = c("I agree", "")),
                                  langs))
})

test_that("the setting at 1 or 2 without any text prints the box and the marker, both layouts", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  ch <- lss_chrome_strings("en")
  cell <- paste0("\u25a1  ", ch$consent_default_label)
  for (show in c("1", "2")) {
    for (tpl in c("cards", "table")) {
      doc <- cs_render(cs_lss(show), tpl)
      expect_identical(
        doc$consent,
        c(ch$consent_title, "English", "Fran\u00e7ais", cell, cell),
        info = paste(show, tpl)
      )
      # The table of contents lists the block it points to.
      expect_identical(cs_paragraphs(doc, ch$consent_title), 2L,
                       info = paste(show, tpl))
    }
  }
  doc <- cs_render(cs_lss("1"))
  # The marker reads like a note: muted italic, not bold.
  rs <- xml2::xml_find_all(doc$xml, "//w:r[w:t]", parity_w)
  marker <- rs[vapply(rs, cs_run_text, "") == ch$consent_default_label]
  expect_length(marker, 2L)
  for (r in marker) {
    expect_true(cs_on(r, "i"))
    expect_false(cs_on(r, "b"))
    expect_identical(
      toupper(xml2::xml_attr(xml2::xml_find_first(r, "w:rPr/w:color",
                                                  parity_w), "val")),
      toupper(sub("^#", "", lss_render_theme()$color_muted))
    )
  }
  # In French the marker is French.
  doc <- cs_render(cs_lss("1"), chrome_lang = "fr")
  fr <- lss_chrome_strings("fr")
  expect_identical(doc$consent[4:5],
                   rep(paste0("\u25a1  ", fr$consent_default_label), 2L))
})

test_that("a label in one language of two: the other has the marker", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  ch <- lss_chrome_strings("en")
  doc <- cs_render(cs_lss("1", labels = c("I agree", "")))
  expect_identical(
    doc$consent,
    c(ch$consent_title, "English", "Fran\u00e7ais", "\u25a1  I agree",
      paste0("\u25a1  ", ch$consent_default_label))
  )
  # The label of the survey stays bold; the marker is not.
  rs <- xml2::xml_find_all(doc$xml, "//w:r[w:t]", parity_w)
  lab <- rs[vapply(rs, cs_run_text, "") == "I agree"]
  expect_length(lab, 1L)
  expect_true(cs_on(lab[[1]], "b"))
})

test_that("the setting at 0 prints no block, whatever the texts", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  ch <- lss_chrome_strings("en")
  doc <- cs_render(cs_lss("0", labels = c("I agree", "J'accepte"),
                          notices = c("Notice", "Avis")))
  expect_length(doc$consent, 0L)
  expect_identical(cs_paragraphs(doc, ch$consent_title), 0L)
})

test_that("without the column the box is printed as before", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  ch <- lss_chrome_strings("en")
  doc <- cs_render(cs_lss(NULL, labels = c("I agree", "")))
  expect_identical(
    doc$consent,
    c(ch$consent_title, "English", "Fran\u00e7ais", "\u25a1  I agree", "")
  )
  doc <- cs_render(cs_lss(NULL))
  expect_length(doc$consent, 0L)
})

# ---- the message of a box left unticked, and what counts as no text --------

# The texts of the body cells of the consent block of `lss`, rendered alone
# in English and French: the row of the box, then the row of the message
# when the block has one.
cs_cells <- function(lss) {
  theme <- lss_render_theme()
  theme$chrome <- lss_chrome_strings("en")
  doc <- lss_render_consent(officer::read_docx(), lss, c("en", "fr"), theme)
  sm <- officer::docx_summary(doc)
  sm$text[sm$content_type %in% "table cell" & sm$is_header %in% FALSE]
}

# `lss` with `errors` (English then French) as the message shown when the
# box is not ticked.
cs_errors <- function(lss, errors) {
  ls <- lss$survey_language_settings
  ls$surveyls_policy_error <- errors[match(ls$surveyls_language,
                                           c("en", "fr"))]
  lss$survey_language_settings <- ls
  lss
}

test_that("a language without a message of its own reads the marker", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  ch <- lss_chrome_strings("en")
  both <- c("\u25a1  I agree", "\u25a1  J'accepte")
  lss <- cs_lss("1", labels = c("I agree", "J'accepte"))
  # LimeSurvey shows its own sentence where the survey has no message.
  expect_identical(cs_cells(cs_errors(lss, c("Tick the box", ""))),
                   c(both, "Tick the box", ch$consent_default_label))
  expect_identical(cs_cells(cs_errors(lss, c(NA, "Cochez la case"))),
                   c(both, ch$consent_default_label, "Cochez la case"))
  # No message in any language: no row.
  expect_identical(cs_cells(cs_errors(lss, c("", ""))), both)
  # Without the setting, the empty marker as before.
  lss <- cs_errors(cs_lss(NULL, labels = c("I agree", "J'accepte")),
                   c("Tick the box", ""))
  expect_identical(cs_cells(lss),
                   c(both, "Tick the box", lss_render_theme()$empty_marker))
})

test_that("only a text PHP reads as empty takes LimeSurvey's sentence", {
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  ch <- lss_chrome_strings("en")
  marker <- paste0("\u25a1  ", ch$consent_default_label)
  # An empty text, a missing one and "0" are empty for PHP.
  expect_identical(cs_cells(cs_lss("1", labels = c("0", NA))),
                   c(marker, marker))
  expect_identical(cs_cells(cs_lss("2", labels = c("", "J'accepte"))),
                   c(marker, "\u25a1  J'accepte"))
  # A label without a visible character is a label: the box alone.
  expect_identical(trimws(cs_cells(cs_lss("1", labels = c("<br />", " ")))),
                   c("\u25a1", "\u25a1"))
})

# ---- the box in the readable questionnaire ---------------------------------

# Render `lss` with render_questionnaire() and read the body back: `paras`,
# the text of each paragraph, a tab as "\t"; `consent`, the paragraphs of the
# consent section, from its heading (the one with its bookmark) to the next
# heading, empty without the section; `runs`, the runs of that section;
# `level`, TRUE when its heading has an outline level; `warnings`, the
# messages of the warnings.
cs_questionnaire <- function(lss, language = "en", ...) {
  out <- tempfile(fileext = ".docx")
  dir <- tempfile()
  on.exit(unlink(c(out, dir), recursive = TRUE), add = TRUE)
  warnings <- character(0)
  withCallingHandlers(
    suppressMessages(render_questionnaire(lss, out, language = language, ...)),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  utils::unzip(out, exdir = dir)
  doc <- xml2::read_xml(file.path(dir, "word", "document.xml"))
  ps <- xml2::xml_find_all(doc, "/w:document/w:body/w:p", parity_w)
  paras <- vapply(ps, function(p) {
    bits <- xml2::xml_find_all(p, ".//w:r/w:t | .//w:r/w:tab", parity_w)
    paste(ifelse(xml2::xml_name(bits) == "tab", "\t", xml2::xml_text(bits)),
          collapse = "")
  }, "")
  level <- !vapply(xml2::xml_find_first(ps, "w:pPr/w:outlineLvl", parity_w),
                   inherits, NA, "xml_missing")
  mark <- vapply(ps, function(p) {
    b <- xml2::xml_find_first(p, "w:bookmarkStart", parity_w)
    if (inherits(b, "xml_missing")) NA_character_ else xml2::xml_attr(b, "name")
  }, "")
  from <- which(mark %in% lss_section_bookmark("consent"))
  at <- integer(0)
  if (length(from)) {
    to <- c(which(level & seq_along(ps) > from), length(ps) + 1L)[1] - 1L
    at <- from:to
  }
  list(paras = paras, consent = paras[at],
       runs = xml2::xml_find_all(ps[at], ".//w:r[w:t]", parity_w),
       level = length(at) > 0L && level[at[1]], warnings = warnings)
}

# The runs of `runs` whose text is `text`.
cs_runs <- function(runs, text) {
  runs[vapply(runs, cs_run_text, "") == text]
}

# The value of the property `tag` ("color", "lang") of the run `r`.
cs_prop <- function(r, tag) {
  xml2::xml_attr(xml2::xml_find_first(r, paste0("w:rPr/w:", tag), parity_w),
                 "val")
}

# The colour `role` of the default theme ("color_note"), as Word writes it.
cs_hex <- function(role) toupper(sub("^#", "", lss_render_theme()[[role]]))

test_that("lss_consent_replaced() reads a text as PHP's empty() does", {
  at <- function(lss, lg) {
    lss_consent_replaced(lss, "surveyls_policy_notice_label", lg)
  }
  lss <- cs_lss("1", labels = c("I agree", ""))
  expect_false(at(lss, "en"))
  expect_true(at(lss, "fr"))
  # Missing, "" and "0" are empty; a text without a visible character is not.
  lss <- cs_lss("2", labels = c("0", NA))
  expect_true(at(lss, "en"))
  expect_true(at(lss, "fr"))
  lss <- cs_lss("2", labels = c(" ", "<br />"))
  expect_false(at(lss, "en"))
  expect_false(at(lss, "fr"))
  # A language without a row of settings.
  expect_true(at(cs_lss("2"), "de"))
  # Without the box LimeSurvey replaces nothing.
  expect_false(at(cs_lss("0"), "fr"))
  expect_false(at(cs_lss(NULL), "fr"))
})

test_that("the questionnaire plans the box alone for a blank label", {
  skip_if_not_installed("officer")
  ch <- lss_chrome_strings("en")
  # A blank French label is not empty for PHP: LimeSurvey shows the box
  # without a sentence, and the English label is not taken in its place.
  ctx <- lss_q_context(cs_lss("1", labels = c("I agree", " ")), "fr",
                       measure = FALSE)
  body <- lss_q_plan_body(ctx)
  at <- which(vapply(body$paras, function(p) {
    identical(p$bookmark, lss_section_bookmark("consent"))
  }, NA))
  expect_length(at, 1L)
  box <- body$paras[[at + 1L]]
  expect_identical(
    paste(vapply(box$runs, function(r) {
      if (inherits(r, "run_tab")) "\t" else as.character(r$value)
    }, ""), collapse = ""),
    "\u25a1\t"
  )
  expect_length(ctx$missing, 0L)
  # The table of contents lists the section with the bookmark of its heading.
  toc <- Filter(function(e) identical(e$name, ch$consent_title), body$toc)
  expect_length(toc, 1L)
  expect_identical(toc[[1]]$bookmark, lss_section_bookmark("consent"))
})

test_that("the questionnaire prints the label of its language after the box", {
  skip_on_cran()
  skip_if_not_installed("officer")
  ch <- lss_chrome_strings("en")
  doc <- cs_questionnaire(cs_lss("2", labels = c("I agree", "J'accepte")))
  expect_identical(doc$consent, c(ch$consent_title, "\u25a1\tI agree"))
  expect_length(doc$warnings, 0L)
  # The label is asked: black and upright, as before.
  lab <- cs_runs(doc$runs, "I agree")
  expect_length(lab, 1L)
  expect_false(cs_on(lab[[1]], "i"))
  expect_identical(toupper(cs_prop(lab[[1]], "color")), cs_hex("color_text"))
})

test_that("the questionnaire names LimeSurvey's sentence for a missing label", {
  skip_on_cran()
  skip_if_not_installed("officer")
  ch <- lss_chrome_strings("en")
  doc <- cs_questionnaire(
    cs_lss("1", labels = c("I agree", ""), notices = c("Notice", "")),
    language = "fr", chrome_lang = "en"
  )
  # The notice falls back on the base language, marked; the label does not.
  expect_identical(doc$consent, c(
    ch$consent_title,
    paste0(ch$q_tag_text, "\tNotice ", ch$q_not_translated),
    paste0("\u25a1\t", ch$consent_default_label)
  ))
  expect_false(any(grepl("I agree", doc$paras, fixed = TRUE)))
  # One warning, for the notice only.
  expect_length(doc$warnings, 1L)
  expect_match(doc$warnings, "privacy notice", fixed = TRUE)
  expect_false(grepl("consent label", doc$warnings, fixed = TRUE))
  # The mention reads as a hint and is declared in the chrome language.
  m <- cs_runs(doc$runs, ch$consent_default_label)
  expect_length(m, 1L)
  expect_true(cs_on(m[[1]], "i"))
  expect_false(cs_on(m[[1]], "b"))
  expect_identical(toupper(cs_prop(m[[1]], "color")), cs_hex("color_note"))
  expect_identical(cs_prop(m[[1]], "lang"), "en-GB")
})

test_that("a box without any text gets its section in the questionnaire", {
  skip_on_cran()
  skip_if_not_installed("officer")
  ch <- lss_chrome_strings("en")
  for (show in c("1", "2")) {
    doc <- cs_questionnaire(cs_lss(show))
    expect_identical(
      doc$consent,
      c(ch$consent_title, paste0("\u25a1\t", ch$consent_default_label)),
      info = show
    )
    # Listed like the other sections: an entry of the table of contents,
    # and a heading with its bookmark and an outline level.
    expect_identical(sum(doc$paras == ch$consent_title), 2L, info = show)
    expect_true(doc$level, info = show)
    expect_length(doc$warnings, 0L)
  }
  doc <- cs_questionnaire(cs_lss("1"), show_consent = FALSE)
  expect_length(doc$consent, 0L)
  expect_false(ch$consent_title %in% doc$paras)
})

test_that("the questionnaire keeps its box without the setting, none at 0", {
  skip_on_cran()
  skip_if_not_installed("officer")
  ch <- lss_chrome_strings("en")
  # Without the setting: the label of the base language, marked, with a
  # warning, as before.
  doc <- cs_questionnaire(cs_lss(NULL, labels = c("I agree", "")),
                          language = "fr", chrome_lang = "en")
  expect_identical(doc$consent, c(
    ch$consent_title, paste0("\u25a1\tI agree ", ch$q_not_translated)
  ))
  expect_length(doc$warnings, 1L)
  expect_match(doc$warnings, "consent label", fixed = TRUE)
  expect_length(cs_questionnaire(cs_lss(NULL))$consent, 0L)
  # At 0: no section, whatever the texts.
  doc <- cs_questionnaire(cs_lss("0", labels = c("I agree", "J'accepte"),
                                 notices = c("Notice", "Avis")))
  expect_length(doc$consent, 0L)
  expect_false(ch$consent_title %in% doc$paras)
})

test_that("the mention of the questionnaire comes in the chrome language", {
  skip_on_cran()
  skip_if_not_installed("officer")
  de <- lss_chrome_strings("de")
  doc <- cs_questionnaire(cs_lss("2"), chrome_lang = "de")
  expect_identical(
    doc$consent,
    c(de$consent_title, paste0("\u25a1\t", de$consent_default_label))
  )
  m <- cs_runs(doc$runs, de$consent_default_label)
  expect_length(m, 1L)
  expect_identical(cs_prop(m[[1]], "lang"), "de-DE")
})
