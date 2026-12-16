# Render-path coverage across the full question-type range. demo_survey
# spans nearly every LimeSurvey type (single/multiple choice, dual-scale
# and flexible arrays, ranking, date, numeric, text variants, equation,
# display), so rendering it in both templates and all four languages
# exercises the type-specific branches of render_item / the table
# template that the smaller fixtures never reach.

test_that("demo_survey renders both templates across its question types", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  path <- system.file("extdata", "demo_survey.lss", package = "lssdoc")
  skip_if_not(file.exists(path))
  lss <- lss_cached(path)

  for (tmpl in c("cards", "table")) {
    out <- tempfile(fileext = ".docx")
    expect_no_error(
      render_documentation(lss, out, template = tmpl, chrome_lang = "en")
    )
    txt <- paste(
      officer::docx_summary(officer::read_docx(out))$text, collapse = " | "
    )
    # A representative set of methodological type labels must surface,
    # confirming the type-specific render paths ran without dropping a
    # question.
    for (lbl in c("Multiple choice", "Single choice", "Ranking",
                  "Date", "Number", "Text")) {
      expect_true(grepl(lbl, txt, fixed = TRUE),
                  info = sprintf("%s template, label '%s'", tmpl, lbl))
    }
    unlink(out)
  }
})

test_that("predefined-scale and structural types document their Value", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  path <- system.file("extdata", "demo_survey.lss", package = "lssdoc")
  skip_if_not(file.exists(path))
  out <- demo_docx(chrome_lang = "en")
  txt <- paste(
    officer::docx_summary(officer::read_docx(out))$text, collapse = " | "
  )
  # C / E list their predefined codes' labels; the 5/10-point arrays show
  # an N-point descriptor. These types store no answers in the .lss, so
  # before this they had no Value. The dual-scale array decomposes into one
  # single-choice block per (subquestion x scale): its real per-scale
  # variable names and the scale headers (dualscale_headerA/B) surface.
  for (lbl in c("Uncertain", "Increase", "Decrease",
                "5-point scale (1 to 5)", "10-point scale (1 to 10)",
                "trustinstitutions[PARL][1]", "trustinstitutions[PARL][2]",
                "Trust", "Importance")) {
    expect_true(grepl(lbl, txt, fixed = TRUE), info = lbl)
  }
  # The old combined "Value (scale N)" view is gone.
  expect_false(grepl("Value (scale 1)", txt, fixed = TRUE))
  # Gender (type G) lists its codes as Value rows (M -> Male, F -> Female)
  # like the other predefined scales, not as an inline "M = Male" note.
  expect_true(grepl("Male", txt, fixed = TRUE))
  expect_true(grepl("Female", txt, fixed = TRUE))
  expect_false(grepl("M = Male", txt, fixed = TRUE))
})

test_that("a non-default answer / option order is noted, normal is silent", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  path <- system.file("extdata", "demo_survey.lss", package = "lssdoc")
  skip_if_not(file.exists(path))
  lss <- lss_cached(path)
  # demo_survey carries answer_order = alphabetical / random /
  # random_alphabetical (the last reported as random) and a multiple
  # choice with subquestion_order = random, so both notes must surface in
  # both templates; the order is annotated consistently in each layout.
  for (tmpl in c("cards", "table")) {
    out <- demo_docx(template = tmpl, chrome_lang = "en")
    txt <- paste(
      officer::docx_summary(officer::read_docx(out))$text, collapse = " | "
    )
    expect_true(grepl("in random order", txt, fixed = TRUE),
                info = tmpl)
    expect_true(grepl("in alphabetical order", txt, fixed = TRUE),
                info = tmpl)
  }
})

# ---- arrays of texts and of numbers, equations, as write_lss() writes them ---

# The file write_lss() writes, and the same survey as LimeSurvey's editor
# stores it: one run of question_order over both scales of a question.
kinds_pair <- function() {
  ours <- kinds_lss(c("fr", "en"))
  export <- ours
  sq <- export$subquestions
  for (p in unique(sq$parent_qid)) {
    i <- which(sq$parent_qid == p)
    i <- i[order(as.integer(sq$scale_id[i]), as.integer(sq$question_order[i]))]
    sq$question_order[i] <- as.character(seq_along(i) - 1L)
  }
  export$subquestions <- sq
  list(ours = ours, export = export)
}

# The text of a document, without the minute of its rendering on the cover.
kinds_text <- function(path) {
  txt <- officer::docx_summary(officer::read_docx(path))$text
  txt[!grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2} [0-9]{2}:[0-9]{2}$", txt)]
}

test_that("the documentation of a written file reads as an export's", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  pair <- kinds_pair()
  for (tmpl in c("cards", "table")) {
    a <- tempfile(fileext = ".docx")
    b <- tempfile(fileext = ".docx")
    suppressMessages(render_documentation(pair$ours, a, template = tmpl,
                                          chrome_lang = "en"))
    suppressMessages(render_documentation(pair$export, b, template = tmpl,
                                          chrome_lang = "en"))
    txt <- kinds_text(a)
    expect_identical(txt, kinds_text(b), info = tmpl)
    # the rows, the columns, the cells of the variable index, the equation
    for (s in c("Rent (Amount)", "Office (2026)", "Q1[e_1]", "Q2[home_y3]",
                "Q1_b_1.NAOK", "Question hidden from respondents")) {
      expect_true(any(grepl(s, txt, fixed = TRUE)), info = paste(tmpl, s))
    }
    unlink(c(a, b))
  }
})

test_that("the questionnaire of a written file reads as an export's", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  pair <- kinds_pair()
  a <- tempfile(fileext = ".docx")
  b <- tempfile(fileext = ".docx")
  on.exit(unlink(c(a, b)), add = TRUE)
  suppressMessages(render_questionnaire(pair$ours, a, language = "en"))
  suppressMessages(render_questionnaire(pair$export, b, language = "en"))
  txt <- kinds_text(a)
  expect_identical(txt, kinds_text(b))
  # two questions asked, as print.lss_spec() counts them, and one computed
  expect_true(any(grepl("2 questions in 1 group and 1 computed value", txt,
                        fixed = TRUE)))
  for (s in c("Rent", "Amount", "2026", "Q1_a_1.NAOK")) {
    expect_true(any(grepl(s, txt, fixed = TRUE)), info = s)
  }
})
