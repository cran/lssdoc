# What render_documentation() prints, in both layouts, of three settings
# that change what the respondent meets: a soft mandatory question (the word
# of its Mandatory cell and a note on its meaning), the "No answer" option of
# the optional single-choice questions (a note), and the message shown when
# the consent box is not ticked (a part of the consent block). The notes sit
# right under the heading "Questionnaire", which both layouts share.

# small_lss() in English and French, with the first question (Q01Single)
# set to `mandatory`, `shownoanswer` set to `noanswer` (NULL drops the
# field), the consent notice and label on, and `errors` (one per language,
# English then French) as `surveyls_policy_error`.
sn_lss <- function(mandatory = "S", noanswer = "N", errors = c("", "")) {
  lss <- small_lss(c("en", "fr"))
  lss$questions$mandatory[lss$questions$title == "Q01Single"] <- mandatory
  lss$surveys$shownoanswer <- noanswer
  lss$surveys$showsurveypolicynotice <- "2"
  ls <- lss$survey_language_settings
  ix <- match(ls$surveyls_language, c("en", "fr"))
  ls$surveyls_policy_notice <- c("Notice in English", "Notice en fran\u00E7ais")[ix]
  ls$surveyls_policy_notice_label <- c("I agree", "J'accepte")[ix]
  ls$surveyls_policy_error <- errors[ix]
  lss$survey_language_settings <- ls
  lss
}

# Render `lss` in one layout and chrome language, read back as
# parity_read_docx() does, with `kids`, the elements of the body in order.
# Cached under `key` for the session.
sn_render <- function(lss, template, chrome_lang = "en", key = NULL) {
  if (!is.null(key)) {
    key <- paste("survey_notes", key, template, chrome_lang)
    hit <- lss_fixture_cache[[key]]
    if (!is.null(hit)) return(hit)
  }
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out), add = TRUE)
  suppressMessages(suppressWarnings(render_documentation(
    lss, out, languages = c("en", "fr"), template = template,
    chrome_lang = chrome_lang, show_audit = FALSE
  )))
  res <- parity_read_docx(out)
  res$kids <- xml2::xml_find_all(res$xml, "/w:document/w:body/*", parity_w)
  if (!is.null(key)) lss_fixture_cache[[key]] <- res
  res
}

# The position, among the elements of the body, of the one that holds the
# bookmark of the section `name`.
sn_at <- function(doc, name) {
  marks <- vapply(doc$kids, function(k) {
    b <- xml2::xml_find_first(k, ".//w:bookmarkStart", parity_w)
    if (inherits(b, "xml_missing")) NA_character_ else xml2::xml_attr(b, "name")
  }, character(1))
  which(marks %in% lss_section_bookmark(name))[1]
}

# The texts of the `n` elements of the body that follow the heading
# "Questionnaire", "<tbl>" for a table.
sn_after_heading <- function(doc, n = 3L) {
  i <- sn_at(doc, "questionnaire")
  vapply(doc$kids[i + seq_len(n)], function(k) {
    if (identical(xml2::xml_name(k), "tbl")) "<tbl>" else parity_node_text(k)
  }, "")
}

# How many paragraphs of the body read `text`.
sn_count <- function(doc, text) {
  ps <- xml2::xml_find_all(doc$xml, "/w:document/w:body/w:p", parity_w)
  sum(vapply(ps, parity_node_text, "") == text)
}

# The Mandatory cell of the row (cards: the meta band; table: the row of
# the question) whose Variable is `variable`: two cells after it in both
# layouts (No, Variable, Type, Mandatory in the band; Field, No, Variable,
# Type, Mandatory in the table).
sn_mandatory <- function(doc, variable) {
  cells <- unlist(lapply(doc$tables, function(t) {
    lapply(t, function(r) {
      j <- which(r == variable)
      if (length(j) == 1L && length(r) >= j + 2L && length(r) >= 5L) r[j + 2L]
    })
  }))
  stopifnot(length(cells) >= 1L)
  unique(cells)
}

# The run properties of the paragraph `k`: color, italic.
sn_style <- function(k) {
  rpr <- xml2::xml_find_all(k, ".//w:r/w:rPr", parity_w)
  list(
    color = unique(xml2::xml_attr(
      xml2::xml_find_first(rpr, "w:color", parity_w), "val"
    )),
    italic = unique(vapply(rpr, function(x) {
      !inherits(xml2::xml_find_first(x, "w:i", parity_w), "xml_missing")
    }, logical(1)))
  )
}

SN_SOFT <- c(en = "Soft", fr = "Souple", de = "Sanft", es = "Suave",
             it = "Soft")

test_that("the word of a soft mandatory question is mandatory_soft, one per pack", {
  for (lg in names(SN_SOFT)) {
    expect_identical(lss_chrome_strings(lg)$mandatory_soft, SN_SOFT[[lg]],
                     info = lg)
  }
})

test_that("lss_yes_no() gives the soft word only for a Mandatory cell", {
  th <- list(chrome = lss_chrome_strings("de"))
  expect_identical(lss_yes_no("S", th, soft = TRUE), "Sanft")
  expect_identical(lss_yes_no("s", th, soft = TRUE), "Sanft")
  expect_identical(lss_yes_no("S", soft = TRUE), "Soft")
  expect_identical(lss_yes_no("Y", th, soft = TRUE), "Ja")
  expect_identical(lss_yes_no("N", th, soft = TRUE), "Nein")
  # Without `soft`, as the cover calls it for the Y/N fields of the survey:
  # S still reads as No.
  expect_identical(lss_yes_no("S", th), "Nein")
  expect_identical(lss_yes_no("S"), "No")
  expect_identical(lss_yes_no("Y", th), "Ja")
  expect_identical(lss_yes_no("N", th), "Nein")
  # Any other value prints as stored (I, inherited, on the cover).
  expect_identical(lss_yes_no("I", th, soft = TRUE), "I")
  expect_identical(lss_yes_no("I", th), "I")
})

test_that("a soft mandatory question prints the soft word and its note, five chrome languages, both layouts", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  lss <- sn_lss(mandatory = "S")
  for (lg in names(SN_SOFT)) {
    ch <- lss_chrome_strings(lg)
    note <- sprintf(ch$note_mandatory_soft_fmt, ch$meta_mandatory,
                    SN_SOFT[[lg]])
    for (tpl in c("cards", "table")) {
      info <- paste(lg, tpl)
      doc <- sn_render(lss, tpl, lg, key = "soft")
      expect_identical(sn_mandatory(doc, "Q01Single"), SN_SOFT[[lg]],
                       info = info)
      # The other rows keep their word: the "Other" field of the question
      # is never mandatory, Q03Text is not.
      expect_identical(sn_mandatory(doc, "Q01Single[other]"), ch$mandatory_no,
                       info = info)
      expect_identical(sn_mandatory(doc, "Q03Text"), ch$mandatory_no,
                       info = info)
      # The note, once, right under the heading, in the muted italic.
      expect_identical(sn_after_heading(doc, 1L), note, info = info)
      expect_identical(sn_count(doc, note), 1L, info = info)
      i <- sn_at(doc, "questionnaire")
      expect_identical(
        sn_style(doc$kids[[i + 1L]]),
        list(color = sub("^#", "", lss_render_theme()$color_muted),
             italic = TRUE),
        info = info
      )
    }
  }
  # The note names the column with its full label, in the French typography.
  expect_identical(
    sprintf(lss_chrome_strings("fr")$note_mandatory_soft_fmt,
            lss_chrome_strings("fr")$meta_mandatory, "Souple"),
    paste0("Obligatoire \u00AB\u00A0Souple\u00A0\u00BB\u00A0: un rappel ",
           "invite \u00E0 r\u00E9pondre, mais la question peut rester sans ",
           "r\u00E9ponse.")
  )
  expect_identical(
    sprintf(lss_chrome_strings("en")$note_mandatory_soft_fmt, "Mandatory",
            "Soft"),
    paste0("Mandatory \"Soft\": a reminder asks for an answer, but the ",
           "question can stay unanswered.")
  )
})

test_that("without a soft mandatory question, Yes and No and no note", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  lss <- sn_lss(mandatory = "Y")
  ch <- lss_chrome_strings("en")
  for (tpl in c("cards", "table")) {
    doc <- sn_render(lss, tpl, key = "hard")
    expect_identical(sn_mandatory(doc, "Q01Single"), "Yes", info = tpl)
    expect_identical(sn_mandatory(doc, "Q03Text"), "No", info = tpl)
    expect_false(any(grepl("a reminder asks", doc$content, fixed = TRUE)),
                 info = tpl)
    expect_false(any(grepl(ch$note_no_answer, doc$content, fixed = TRUE)),
                 info = tpl)
  }
})

test_that("the cover keeps its Y/N words", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  lss <- sn_lss(mandatory = "S")
  lss$surveys$anonymized <- "S"
  lss$surveys$datestamp <- "Y"
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out), add = TRUE)
  suppressMessages(suppressWarnings(render_documentation(
    lss, out, languages = c("en", "fr"), chrome_lang = "en",
    show_audit = FALSE, show_privacy_settings = TRUE
  )))
  doc <- parity_read_docx(out)
  ch <- lss_chrome_strings("en")
  rows <- unlist(lapply(doc$tables, function(t) {
    lapply(t, function(r) if (length(r) == 2L) paste(r, collapse = " = "))
  }))
  expect_true(paste(ch$cover_anonymized, "No", sep = " = ") %in% rows)
  expect_true(paste(ch$cover_timestamp, "Yes", sep = " = ") %in% rows)
})

test_that("shownoanswer = Y prints the No answer note under the heading, once, both layouts", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  ch <- lss_chrome_strings("en")
  expect_identical(
    ch$note_no_answer,
    "Survey setting: optional single-choice questions show a \"No answer\" option."
  )
  expect_identical(
    lss_chrome_strings("fr")$note_no_answer,
    paste0("R\u00E9glage de l\u2019enqu\u00EAte\u00A0: les questions ",
           "facultatives \u00E0 choix unique proposent l\u2019option ",
           "\u00AB\u00A0Sans r\u00E9ponse\u00A0\u00BB.")
  )
  lss <- sn_lss(mandatory = "Y", noanswer = "Y")
  for (tpl in c("cards", "table")) {
    doc <- sn_render(lss, tpl, key = "noanswer")
    expect_identical(sn_after_heading(doc, 1L), ch$note_no_answer, info = tpl)
    expect_identical(sn_count(doc, ch$note_no_answer), 1L, info = tpl)
    i <- sn_at(doc, "questionnaire")
    expect_identical(
      sn_style(doc$kids[[i + 1L]]),
      list(color = sub("^#", "", lss_render_theme()$color_muted), italic = TRUE),
      info = tpl
    )
    # Nothing else is added: the questionnaire goes on as before.
    expect_false(any(grepl("a reminder asks", doc$content, fixed = TRUE)),
                 info = tpl)
  }
})

test_that("shownoanswer N, I or absent prints no note", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  ch <- lss_chrome_strings("en")
  cases <- list(N = "N", I = "I", absent = NULL)
  for (nm in names(cases)) {
    lss <- sn_lss(mandatory = "Y", noanswer = cases[[nm]])
    if (identical(nm, "absent")) {
      expect_false("shownoanswer" %in% names(lss$surveys))
    }
    expect_identical(lss_survey_notes(lss, lss_model(lss, c("en", "fr")),
                                      list(chrome = lss_chrome_strings("en"))),
                     character(0), info = nm)
  }
  # The render of N: no paragraph between the heading and what follows it.
  for (tpl in c("cards", "table")) {
    doc <- sn_render(sn_lss(mandatory = "Y"), tpl, key = "hard")
    expect_identical(sn_count(doc, ch$note_no_answer), 0L, info = tpl)
  }
})

test_that("both notes: No answer first, then the soft mandatory note, both layouts", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  ch <- lss_chrome_strings("en")
  soft <- sprintf(ch$note_mandatory_soft_fmt, "Mandatory", "Soft")
  lss <- sn_lss(mandatory = "S", noanswer = "Y")
  expect_identical(
    lss_survey_notes(lss, lss_model(lss, c("en", "fr")),
                     list(chrome = lss_chrome_strings("en"))),
    c(ch$note_no_answer, soft)
  )
  for (tpl in c("cards", "table")) {
    doc <- sn_render(lss, tpl, key = "both")
    got <- sn_after_heading(doc, 3L)
    expect_identical(got[1:2], c(ch$note_no_answer, soft), info = tpl)
    expect_false(got[3] %in% c(ch$note_no_answer, soft), info = tpl)
    expect_identical(sn_count(doc, ch$note_no_answer), 1L, info = tpl)
    expect_identical(sn_count(doc, soft), 1L, info = tpl)
  }
})

# The consent block of `doc`: the texts of the elements of the body from its
# heading to the heading "Questionnaire", each table as its rows.
sn_consent <- function(doc) {
  i <- sn_at(doc, "consent")
  j <- sn_at(doc, "questionnaire")
  stopifnot(!is.na(i), j > i)
  lapply(doc$kids[i:(j - 1L)], function(k) {
    if (identical(xml2::xml_name(k), "tbl")) {
      parity_table_rows(k)
    } else {
      parity_node_text(k)
    }
  })
}

test_that("the consent block prints the error message in each language, both layouts", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  ch <- lss_chrome_strings("en")
  expect_identical(ch$consent_error, "Message if the box is not ticked")
  expect_identical(lss_chrome_strings("de")$consent_error,
                   "Meldung, wenn das K\u00E4stchen nicht angekreuzt ist")
  lss <- sn_lss(errors = c("You must <strong>tick</strong> the box", ""))
  for (tpl in c("cards", "table")) {
    doc <- sn_render(lss, tpl, key = "error_en")
    blk <- sn_consent(doc)
    # After the label and the notice: the label of the part, then the
    # message of each language. Where the survey has none, LimeSurvey
    # shows a sentence of its own, which the document names.
    n <- length(blk)
    expect_identical(blk[[n - 1L]], ch$consent_error, info = tpl)
    expect_identical(blk[[n]],
                     list(c("English", "Fran\u00E7ais"),
                          c("You must tick the box",
                            ch$consent_default_label)),
                     info = tpl)
    expect_identical(blk[[n - 2L]],
                     list(c("English", "Fran\u00E7ais"),
                          c("Notice in English", "Notice en fran\u00E7ais")),
                     info = tpl)
    # The label of the part, in the muted italic of a label.
    k <- doc$kids[[sn_at(doc, "questionnaire") - 2L]]
    expect_identical(
      sn_style(k),
      list(color = sub("^#", "", lss_render_theme()$color_muted), italic = TRUE),
      info = tpl
    )
  }
})

test_that("an error message in both languages; none when no language has one", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  ch <- lss_chrome_strings("en")
  lss <- sn_lss(errors = c("Tick the box", "Cochez la case"))
  doc <- sn_render(lss, "cards", key = "error_both")
  blk <- sn_consent(doc)
  expect_identical(blk[[length(blk)]],
                   list(c("English", "Fran\u00E7ais"),
                        c("Tick the box", "Cochez la case")))
  for (tpl in c("cards", "table")) {
    doc <- sn_render(sn_lss(errors = c("", " ")), tpl, key = "error_none")
    blk <- sn_consent(doc)
    expect_false(ch$consent_error %in% unlist(blk), info = tpl)
    # The heading, the checkbox and the notice, as before.
    expect_length(blk, 3L)
    expect_identical(blk[[3]],
                     list(c("English", "Fran\u00E7ais"),
                          c("Notice in English", "Notice en fran\u00E7ais")),
                     info = tpl)
  }
})
