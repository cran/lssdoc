# A survey with one array of numbers (type ":") per case of LimeSurvey's
# rule on its cells, and small questions of that type, for
# test-number_cells.R and test-table_formatting.R.

nc_attrs <- function(...) {
  a <- c(...)
  if (!length(a)) return(NULL)
  data.frame(qid = "0", attribute = names(a), value = unname(a),
             language = "", stringsAsFactors = FALSE)
}
nc_q <- function(..., type = ":") {
  list(code = "QX", type = type, attributes = nc_attrs(...))
}
nc_list <- function(min, max, step = 1) {
  list(kind = "list", min = min, max = max, step = step)
}

# Each case: the code of the question, its attributes, what the cards print
# in the Value row (en chrome), the token of the Value cell of the table, the
# Type of the cell (en chrome), the lines of its Validation row (NULL for
# none), and what the readable questionnaire prints after "For each row and
# each column:" in English and in French. The list of a cell offers the
# values of PHP range(): from the lowest to the highest value offered.
nc_cases <- function() {
  sc <- "Single choice"
  list(
    list(code = "none", attrs = character(0),
         cards = "Number from 1 to 10", table = "1-10", type = sc,
         q_en = "number from 1 to 10", q_fr = "nombre de 1 \u00E0 10"),
    list(code = "maxonly", attrs = c(multiflexible_max = "5"),
         cards = "Number from 1 to 5", table = "1-5", type = sc,
         q_en = "number from 1 to 5", q_fr = "nombre de 1 \u00E0 5"),
    list(code = "minonly", attrs = c(multiflexible_min = "3"),
         cards = "Number from 3 to 13", table = "3-13", type = sc,
         q_en = "number from 3 to 13", q_fr = "nombre de 3 \u00E0 13"),
    list(code = "steps",
         attrs = c(multiflexible_min = "0", multiflexible_max = "20",
                   multiflexible_step = "5"),
         cards = "Number from 0 to 20, in steps of 5",
         table = "0, 5, \u2026, 20", type = sc,
         q_en = "number from 0 to 20, in steps of 5",
         q_fr = "nombre de 0 \u00E0 20, par pas de 5"),
    list(code = "swapped",
         attrs = c(multiflexible_min = "10", multiflexible_max = "5",
                   multiflexible_step = "0"),
         cards = "Number from 1 to 10", table = "1-10", type = sc,
         q_en = "number from 1 to 10", q_fr = "nombre de 1 \u00E0 10"),
    list(code = "trimmed",
         attrs = c(multiflexible_min = " 2 ", multiflexible_max = " 8 ",
                   multiflexible_step = " 2 ", reverse = "1"),
         cards = "Number from 2 to 8, in steps of 2", table = "2, 4, 6, 8",
         type = sc,
         q_en = "number from 2 to 8, in steps of 2",
         q_fr = "nombre de 2 \u00E0 8, par pas de 2"),
    list(code = "checkbox",
         attrs = c(multiflexible_checkbox = "1", input_boxes = "1",
                   multiflexible_min = "0", multiflexible_max = "5"),
         cards = "Checkbox: 1 = checked, blank = not checked",
         table = "1/blank", type = "Multiple choice",
         q_en = "checkbox", q_fr = "case \u00E0 cocher"),
    list(code = "inputs", attrs = c(input_boxes = "1", multiflexible_max = "5"),
         cards = "Numeric input", table = "[num]", type = "Number",
         rules = "Maximum value: 5",
         q_en = "number", q_fr = "nombre"),
    list(code = "shuffled",
         attrs = c(multiflexible_min = "0", multiflexible_max = "20",
                   multiflexible_step = "5", random_order = "1"),
         cards = paste0("Number from 0 to 20, in steps of 5. ",
                        "Subquestions shown in random order"),
         table = "0, 5, \u2026, 20", type = sc,
         q_en = "number from 0 to 20, in steps of 5",
         q_fr = "nombre de 0 \u00E0 20, par pas de 5"),
    # A step that does not divide the range: the far end is not offered,
    # and reverse offers the list from the maximum down.
    list(code = "byfour",
         attrs = c(multiflexible_min = "1", multiflexible_max = "10",
                   multiflexible_step = "4"),
         cards = "Number from 1 to 9, in steps of 4", table = "1, 5, 9",
         type = sc,
         q_en = "number from 1 to 9, in steps of 4",
         q_fr = "nombre de 1 \u00E0 9, par pas de 4"),
    list(code = "byfourrev",
         attrs = c(multiflexible_min = "1", multiflexible_max = "10",
                   multiflexible_step = "4", reverse = "1"),
         cards = "Number from 2 to 10, in steps of 4", table = "2, 6, 10",
         type = sc,
         q_en = "number from 2 to 10, in steps of 4",
         q_fr = "nombre de 2 \u00E0 10, par pas de 4"),
    list(code = "tenths",
         attrs = c(multiflexible_min = "0", multiflexible_max = "1",
                   multiflexible_step = "0.1"),
         cards = "Number from 0 to 1, in steps of 0.1",
         table = "0, 0.1, \u2026, 1", type = sc,
         q_en = "number from 0 to 1, in steps of 0.1",
         q_fr = "nombre de 0 \u00E0 1, par pas de 0.1"),
    # A step larger than the range: one value.
    list(code = "onevalue",
         attrs = c(multiflexible_min = "0", multiflexible_max = "5",
                   multiflexible_step = "10"),
         cards = "Number from 0 to 0, in steps of 10", table = "0",
         type = sc,
         q_en = "number from 0 to 0, in steps of 10",
         q_fr = "nombre de 0 \u00E0 0, par pas de 10"),
    list(code = "negative",
         attrs = c(multiflexible_min = "-3", multiflexible_max = "3"),
         cards = "Number from -3 to 3", table = "-3, -2, \u2026, 3", type = sc,
         q_en = "number from -3 to 3", q_fr = "nombre de -3 \u00E0 3"),
    # Text inputs: the bounds are rules of the validation family.
    list(code = "inmin", attrs = c(input_boxes = "1", multiflexible_min = "3"),
         cards = "Numeric input", table = "[num]", type = "Number",
         rules = "Minimum value: 3",
         q_en = "number", q_fr = "nombre"),
    list(code = "inboth",
         attrs = c(input_boxes = "1", multiflexible_min = "0",
                   multiflexible_max = "20"),
         cards = "Numeric input", table = "[num]", type = "Number",
         rules = "Minimum value: 0\nMaximum value: 20",
         q_en = "number", q_fr = "nombre")
  )
}

# The survey of nc_cases(), as a .lss file read back: one group, one array
# of numbers per case, each with the row R and the column C.
nc_lss <- function() {
  key <- "number_cells_lss"
  hit <- lss_fixture_cache[[key]]
  if (!is.null(hit)) return(hit)
  cases <- nc_cases()
  qs <- list()
  sqs <- list()
  l10n <- list()
  qa <- list()
  id <- 0L
  text <- function(qid, en, fr) {
    list(
      list(id = paste0(qid, "1"), qid = qid, question = en, help = "",
           script = "", language = "en"),
      list(id = paste0(qid, "2"), qid = qid, question = fr, help = "",
           script = "", language = "fr")
    )
  }
  for (i in seq_along(cases)) {
    cs <- cases[[i]]
    qid <- as.character(10L * i)
    qs[[length(qs) + 1L]] <- list(
      qid = qid, parent_qid = "0", sid = "123456", gid = "1", type = ":",
      title = cs$code, other = "N", mandatory = "N",
      question_order = as.character(i), scale_id = "0", same_default = "0",
      relevance = "1", question_theme_name = "arrays/multiflexi"
    )
    l10n <- c(l10n, text(qid, paste("How many", cs$code),
                         paste("Combien", cs$code)))
    for (s in 0:1) {
      sid <- as.character(10L * i + 1L + s)
      sqs[[length(sqs) + 1L]] <- list(
        qid = sid, parent_qid = qid, sid = "123456", gid = "1", type = "T",
        title = if (s == 0L) "R" else "C", other = "N", mandatory = "N",
        question_order = "1", scale_id = as.character(s),
        same_default = "0", relevance = "1"
      )
      l10n <- c(l10n, text(sid, if (s == 0L) "Row" else "Column",
                           if (s == 0L) "Ligne" else "Colonne"))
    }
    for (n in names(cs$attrs)) {
      qa[[length(qa) + 1L]] <- list(qid = qid, attribute = n,
                                    value = cs$attrs[[n]], language = "")
    }
  }
  xml <- c(
    '<?xml version="1.0" encoding="UTF-8"?>',
    "<document>",
    " <LimeSurveyDocType>Survey</LimeSurveyDocType>",
    " <DBVersion>700</DBVersion>",
    " <languages>", "  <language>en</language>", "  <language>fr</language>",
    " </languages>",
    rk_section("surveys", list(list(
      sid = "123456", language = "en", additional_languages = "fr"
    ))),
    rk_section("surveys_languagesettings", list(
      list(surveyls_survey_id = "123456", surveyls_language = "en",
           surveyls_title = "Numbers"),
      list(surveyls_survey_id = "123456", surveyls_language = "fr",
           surveyls_title = "Nombres")
    )),
    rk_section("groups", list(list(
      gid = "1", sid = "123456", group_order = "1", randomization_group = "",
      grelevance = "1"
    ))),
    rk_section("group_l10ns", list(
      list(id = "1", gid = "1", group_name = "Numbers", description = "",
           language = "en"),
      list(id = "2", gid = "1", group_name = "Nombres", description = "",
           language = "fr")
    )),
    rk_section("questions", qs),
    rk_section("subquestions", sqs),
    rk_section("question_l10ns", l10n),
    rk_section("question_attributes", qa),
    "</document>"
  )
  f <- tempfile(fileext = ".lss")
  on.exit(unlink(f), add = TRUE)
  writeLines(xml, f, useBytes = TRUE)
  hit <- read_lss(f)
  lss_fixture_cache[[key]] <- hit
  hit
}

nc_question <- function(code) {
  m <- lss_model(nc_lss())
  qs <- unlist(lapply(m$groups, `[[`, "questions"), recursive = FALSE)
  Filter(function(q) identical(q$code, code), qs)[[1]]
}

