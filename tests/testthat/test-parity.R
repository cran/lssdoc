# The two layouts of render_documentation() hold the same content: every
# text of the survey that one layout prints, in every language of the
# document, the other prints too, and the two variable indexes list the same
# variables. The form may differ (a token for a sentence, a row for a card).
#
# This file is a net for whole texts: a short text such as "cm" can be
# found by accident in any document, so the precise checks of each element
# (the row, the cell) live in the tests of the code that prints it. The
# helpers are in helper-parity.R.

test_that("parity_expected() reads the texts of the model", {
  skip_on_cran()
  lss <- parity_lss()
  ex <- parity_expected(lss)
  get <- function(id, lg) ex$text[ex$id == id & ex$lang == lg]
  # The HTML is flattened: one line per paragraph and per list item.
  expect_identical(
    get("healthself stem", "en"),
    paste("How is your health in general,", "today?",
          "Lung volume in dm3", "Blood CO2 level", sep = "\n")
  )
  expect_identical(get("sleephours suffix", "fr"), "heures par nuit")
  expect_identical(get("nationality other prompt", "fr"), "Autre\u00A0:")
  expect_identical(get("imc equation", "en"),
                   "round((weight / ((height/100)*(height/100))), 1)")
  # A text missing in one language is not expected in it.
  expect_length(get("occupation stem", "fr"), 0L)
  expect_length(get("occupation stem", "en"), 1L)
  # parity_found() looks for each line inside one entry, whitespace
  # squished.
  expect_true(parity_found("a b\nc", c("x a\u00A0 b y", "c")))
  expect_false(parity_found("a b\nc", c("x a b y")))
  # The value of an attribute, and a default value, fill their cell: they
  # are marked `whole`, and a whole text is found only as one entry,
  # whitespace squished, never inside another text. A rule is a line of the
  # cell of its family.
  attr_names <- c("equation", names(lss_attr_known()), "default")
  is_attr <- sub("^.* ", "", ex$id) %in% attr_names
  expect_true(any(is_attr))
  expect_identical(ex$whole, is_attr)
  expect_true(any(grepl(" rule$", ex$id)))
  # The texts of the attributes: a validation message in two languages, a
  # time limit message in English only; the rules as lines "label: value".
  expect_identical(get("age em_validation_q_tip", "en"), "Whole years, no months")
  expect_identical(get("age em_validation_q_tip", "fr"),
                   "Ann\u00E9es enti\u00E8res, sans les mois")
  expect_identical(get("respondentrole time_limit_message", "en"), "Time is up")
  expect_length(get("respondentrole time_limit_message", "fr"), 0L)
  expect_identical(get("respondentrole time_limit rule", "fr"), "Seconds: 45")
  # The message shown when the consent box is not ticked, looked for in the
  # consent block.
  expect_identical(get("survey policy_error", "en"), "Tick the box to go on.")
  expect_identical(
    get("survey policy_error", "fr"),
    paste("Vous devez accepter la politique de confidentialit\u00E9 des",
          "donn\u00E9es pour continuer.")
  )
  expect_identical(unique(ex$where[ex$id == "survey policy_error"]), "consent")
  expect_identical(unique(ex$where[ex$id != "survey policy_error"]),
                   "questionnaire")
  expect_identical(
    parity_missing(data.frame(id = c("e", "q"), lang = "en", text = "Tick",
                              whole = FALSE,
                              where = c("consent", "questionnaire")),
                   list(content = "x", consent = "Tick the box")),
    "q en"
  )
  expect_identical(get("age min_num_value_n rule", "en"), "Minimum value: 18")
  expect_identical(get("age em_validation_q rule", "en"),
                   "Condition: age > 17 && age < 120")
  # The default values, as stored, where LimeSurvey applies them.
  expect_identical(get("age default", "fr"), "30")
  expect_identical(get("occupation default", "en"), "Teacher")
  expect_length(get("occupation default", "fr"), 0L)
  expect_identical(get("respondentrole default", "fr"), "3")
  expect_identical(get("respondentrole other default", "fr"),
                   "B\u00E9n\u00E9vole")
  expect_identical(get("nationality default", "en"),
                   "CH, DE: checked by default\nIT: {age}")
  expect_identical(get("nationality default", "fr"),
                   "CH, DE: checked by default")
  expect_identical(get("sleephours/WEEK default", "fr"), "8")
  expect_length(get("sleephours/WEEK default", "en"), 0L)
  expect_identical(get("loneliness/COMP default", "en"), "3")
  expect_false(any(grepl("^devicerank.* default$", ex$id)))
  # A validation message without its condition: not expected.
  lss2 <- lss
  qa2 <- lss2$question_attributes
  lss2$question_attributes <- qa2[qa2$attribute != "em_validation_q", ,
                                  drop = FALSE]
  expect_false(any(grepl("^age em_validation_q_tip$",
                         parity_expected(lss2)$id)))
  # The time limit family of a question without a time limit: none.
  demo_ids <- parity_expected(demo_lss())$id
  expect_false(any(grepl("^workstatus .*time_limit", demo_ids)))
  expect_true(parity_found("h", c("12 h a day", " h\u00A0"), whole = TRUE))
  expect_false(parity_found("h", c("12 h a day", "hours"), whole = TRUE))
  expect_true(parity_found("h", c("12 h a day", "hours")))
  expect_true(parity_found("hours a\nnight", "hours a night", whole = TRUE))
  expect_identical(
    parity_missing(data.frame(id = c("a", "b"), lang = "en", text = "h",
                              whole = c(FALSE, TRUE)),
                   list(content = "12 h a day")),
    "b en"
  )
  # The formula of a computed question is read as written, not as HTML.
  qa <- lss$question_attributes
  qa$value[qa$attribute == "equation" &
             qa$qid %in% lss$questions$qid[lss$questions$title == "imc"]] <-
    "{if(a<b, 1, 2)}"
  lss$question_attributes <- qa
  expect_identical(
    parity_expected(lss)$text[parity_expected(lss)$id == "imc equation"],
    c("if(a<b, 1, 2)", "if(a<b, 1, 2)")
  )
})

test_that("the cards and the table print the same texts and variables", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  surveys <- list(demo = demo_lss(), parity = parity_lss())
  for (s in names(surveys)) {
    ex <- parity_expected(surveys[[s]])
    docs <- lapply(c(cards = "cards", table = "table"), function(tpl) {
      parity_render(surveys[[s]], tpl, key = s)
    })
    for (tpl in names(docs)) {
      missing <- sprintf("%s: %s", s, parity_missing(ex, docs[[tpl]]))
      # A text of the survey the layout does not print.
      expect_identical(missing, character(0),
                       info = paste(s, tpl, "texts not printed"))
    }
    expect_identical(sort(parity_index_variables(docs$cards)),
                     sort(parity_index_variables(docs$table)),
                     info = paste(s, "variable index"))
  }
})

# A small survey for the mentions under a band: a single choice and a
# multiple choice stored encrypted, a short text hidden and stored
# encrypted, a numeric input hidden, and an array whose first subquestion
# alone carries the flag, which LimeSurvey never reads.
parity_marks_lss <- function() {
  hit <- lss_fixture_cache[["parity marks"]]
  if (!is.null(hit)) return(hit)
  spec <- lss_example_spec(
    kinds = c("single", "multiple", "array", "shorttext", "numeric"),
    languages = c("en", "fr"))
  file <- tempfile(fileext = ".lss")
  on.exit(unlink(file), add = TRUE)
  suppressMessages(write_lss(spec, file))
  lss <- read_lss(file)
  qs <- lss$questions
  qid <- function(codes) qs$qid[match(codes, qs$title)]
  qs$encrypted[qs$title %in% c("Q01Single", "Q02Multiple", "Q04Shorttext")] <-
    "Y"
  lss$questions <- qs
  sq <- lss$subquestions
  sq$encrypted[which(sq$parent_qid == qid("Q03Array"))[1]] <- "Y"
  lss$subquestions <- sq
  hid <- data.frame(qid = qid(c("Q04Shorttext", "Q05Numeric")),
                    attribute = "hidden", value = "1", language = "",
                    stringsAsFactors = FALSE)
  qa <- lss$question_attributes
  lss$question_attributes <- rbind(qa, hid[, names(qa)])
  lss_fixture_cache[["parity marks"]] <- lss
  lss
}

test_that("the cards and the table mark the same questions", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  lss <- parity_marks_lss()
  docs <- lapply(c(cards = "cards", table = "table"), function(tpl) {
    parity_render(lss, tpl)
  })
  chrome <- lss_chrome_strings("en")
  expected <- list(
    item_hidden = c("Q04Shorttext", "Q05Numeric"),
    item_encrypted = c("Q01Single", "Q02Multiple", "Q04Shorttext")
  )
  for (key in names(expected)) {
    for (tpl in names(docs)) {
      expect_identical(parity_marked(docs[[tpl]], tpl, chrome[[key]]),
                       expected[[key]], info = paste(key, tpl))
    }
  }
})
