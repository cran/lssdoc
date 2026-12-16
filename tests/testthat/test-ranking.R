# The ranking question (type R) in the form LimeSurvey 7.14.0 gives it: its
# items are subquestions, its data has one column per rank, `Q[1]`, `Q[2]`
# and so on, as many as the items and at most `max_subquestions`. A file that
# holds the items as answer options is brought to that form in the model
# layer by lss_ranking_as_subquestions(). The fixtures are written by
# rk_xml() (helper-ranking.R).

rk_question <- function(m, code = "rk") {
  qs <- unlist(lapply(m$groups, function(g) g$questions), recursive = FALSE)
  qs[[which(vapply(qs, function(q) identical(q$code, code), logical(1)))]]
}

# The model without the ids of the items, which differ from form to form.
rk_model_sans_ids <- function(lss) {
  m <- lss_model(lss)
  m$file <- NULL
  m$groups <- lapply(m$groups, function(g) {
    g$questions <- lapply(g$questions, function(q) {
      q$subquestions <- lapply(q$subquestions, function(s) {
        s$qid <- NULL
        s
      })
      q
    })
    g
  })
  m
}

# The rows of the table layout from the Question row of `no` to the row
# before the next Question row.
rk_table_block <- function(doc, no = "1") {
  grid <- parity_table_grid(doc)
  i <- which(grid[, "Field"] == "Question" & grid[, "No"] == no)
  heads <- which(grid[, "Field"] %in% c("Question", "Group"))
  nxt <- heads[heads > i]
  grid[i:(if (length(nxt)) nxt[1] - 1L else nrow(grid)), , drop = FALSE]
}

# The texts of a readable questionnaire, one entry per paragraph or cell.
rk_questionnaire_text <- function(lss, language = "en") {
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out), add = TRUE)
  suppressMessages(render_questionnaire(lss, out, language = language))
  s <- officer::docx_summary(officer::read_docx(out))
  s$text[!is.na(s$text) & nzchar(s$text)]
}

# ---- lss_ranking_as_subquestions() ----------------------------------------

test_that("the items of a ranking stored as answer options become subquestions", {
  lss <- rk_lss("answers")
  out <- lss_ranking_as_subquestions(lss)
  sq <- out$subquestions
  expect_identical(sq$qid, c("-101", "-102", "-103"))
  expect_identical(sq$parent_qid, rep("10", 3))
  expect_identical(sq$title, c("A", "B", "C"))
  expect_identical(sq$question_order, c("1", "2", "3"))
  expect_identical(sq$scale_id, rep("0", 3))
  expect_identical(sq$type, rep("R", 3))
  expect_identical(sq$relevance, rep("1", 3))
  expect_identical(sq$mandatory, rep("N", 3))
  expect_identical(sq$sid, rep("123456", 3))
  expect_identical(sq$gid, rep("1", 3))
  # One text per answer text, the answer text as the question, empty help
  # and script.
  ql <- out$question_l10ns[out$question_l10ns$qid %in% sq$qid, , drop = FALSE]
  expect_identical(ql$qid, rep(c("-101", "-102", "-103"), each = 2))
  expect_identical(ql$language, rep(c("en", "fr"), 3))
  expect_identical(ql$question[1:4], c("Apples", "Pommes",
                                       "<strong>Bread</strong> rolls",
                                       "Petits <strong>pains</strong>"))
  expect_identical(unique(ql$help), "")
  expect_identical(unique(ql$script), "")
  # The texts of the other questions are kept, in their place.
  expect_identical(out$question_l10ns[seq_len(nrow(lss$question_l10ns)), ],
                   lss$question_l10ns)
  # The answer rows and their texts are gone; the attributes are untouched.
  expect_identical(nrow(out$answers), 0L)
  expect_identical(nrow(out$answer_l10ns), 0L)
  expect_identical(out$question_attributes, lss$question_attributes)
  # No id of a converted row is one a real row can have.
  expect_false(any(sq$qid %in% c(lss$questions$qid, lss$answers$aid)))
})

test_that("an item without a text in one language gets no text in it", {
  out <- lss_ranking_as_subquestions(rk_lss("answers", drop = "B"))
  ql <- out$question_l10ns
  expect_identical(ql$language[ql$qid == "-102"], "en")
  q <- rk_question(lss_model(rk_lss("answers", drop = "B")))
  expect_identical(q$subquestions[[2]]$texts$fr$question, NA_character_)
})

test_that("in a file with both forms, the converted items join the subquestions", {
  lss <- rk_lss("both")
  expect_identical(lss$subquestions$title, "A")
  out <- lss_ranking_as_subquestions(lss)
  expect_identical(out$subquestions$qid, c("21", "-102", "-103"))
  expect_identical(out$subquestions$title, c("A", "B", "C"))
  # The new rows take the columns of the table; a column the converter does
  # not fill stays empty on them, and the row of the file keeps its values.
  expect_true(all(names(lss$subquestions) %in% names(out$subquestions)))
  expect_identical(out$subquestions$encrypted, c("N", NA, NA))
  expect_identical(out$subquestions[1, names(lss$subquestions)],
                   lss$subquestions[1, ])
  q <- rk_question(lss_model(lss))
  expect_identical(vapply(q$subquestions, function(s) s$code, ""),
                   c("A", "B", "C"))
})

test_that("a file without a subquestions section gets one", {
  lss <- rk_lss("answers", subquestions = FALSE)
  expect_null(lss$subquestions)
  out <- lss_ranking_as_subquestions(lss)
  expect_identical(out$subquestions$title, c("A", "B", "C"))
  expect_identical(
    names(out$subquestions),
    c("qid", "parent_qid", "sid", "gid", "type", "title", "mandatory",
      "question_order", "scale_id", "relevance")
  )
  # A table of texts without a script column gets one.
  lss$question_l10ns$script <- NULL
  out <- lss_ranking_as_subquestions(lss)
  expect_identical(out$question_l10ns$script,
                   c(rep(NA, 4), rep("", 6)))
  # A column the converter fills and the table of the questions lacks: the
  # new rows leave it empty.
  lss$questions$sid <- NULL
  out <- lss_ranking_as_subquestions(lss)
  expect_identical(out$subquestions$sid, rep(NA_character_, 3))
  expect_identical(out$subquestions$gid, rep("1", 3))
})

test_that("an object without a ranking in the old form comes back identical", {
  for (lss in list(rk_lss("R"), rk_lss("T"), small_lss())) {
    expect_identical(lss_ranking_as_subquestions(lss), lss)
  }
  lss <- rk_lss("R")
  lss$answers <- NULL
  lss$answer_l10ns <- NULL
  expect_identical(lss_ranking_as_subquestions(lss), lss)
  once <- lss_ranking_as_subquestions(rk_lss("answers"))
  expect_identical(lss_ranking_as_subquestions(once), once)
})

test_that("the demo survey comes back identical from lss_current_form()", {
  lss <- demo_lss()
  # The demo holds its ranking in the form of LimeSurvey 7.14.0, and no
  # short text with the map option: nothing to convert.
  expect_identical(lss_current_form(lss), lss)
  rk <- lss$questions$qid[lss$questions$title == "devicerank"]
  expect_false(any(lss$answers$qid == rk))
  sq <- lss$subquestions[lss$subquestions$parent_qid == rk, , drop = FALSE]
  expect_identical(sq$title, c("SP", "PC", "TB", "TV"))
  expect_identical(unique(sq$type), "R")
})

# ---- The three forms of a file ---------------------------------------------

test_that("the three forms of a ranking give the same model", {
  ref <- rk_model_sans_ids(rk_lss("answers"))
  q <- rk_question(ref)
  expect_length(q$answers, 0L)
  expect_identical(vapply(q$subquestions, function(s) s$code, ""),
                   c("A", "B", "C"))
  expect_identical(q$subquestions[[1]]$texts$fr$question, "Pommes")
  expect_identical(rk_model_sans_ids(rk_lss("R")), ref)
  expect_identical(rk_model_sans_ids(rk_lss("T")), ref)
})

test_that("the three forms of a ranking give the same documents", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  forms <- c("answers", "R", "T")
  for (tpl in c("cards", "table")) {
    docs <- lapply(forms, function(f) parity_render(rk_lss(f), tpl))
    for (k in 2:3) {
      expect_identical(docs[[k]]$content, docs[[1]]$content,
                       info = paste(tpl, forms[k]))
      expect_identical(parity_index_variables(docs[[k]]),
                       parity_index_variables(docs[[1]]),
                       info = paste(tpl, forms[k]))
    }
  }
  q <- lapply(forms, function(f) rk_questionnaire_text(rk_lss(f)))
  expect_identical(q[[2]], q[[1]])
  expect_identical(q[[3]], q[[1]])
  # With an order: answer_order in the old form, subquestion_order in the
  # forms of LimeSurvey 7.
  ordered <- function(f) {
    a <- if (identical(f, "answers")) "answer_order" else "subquestion_order"
    rk_lss(f, attrs = list(c(a, "alphabetical")))
  }
  for (tpl in c("cards", "table")) {
    docs <- lapply(forms, function(f) parity_render(ordered(f), tpl))
    expect_true(any(grepl("alphabetical order", docs[[1]]$content)), info = tpl)
    for (k in 2:3) {
      expect_identical(docs[[k]]$content, docs[[1]]$content,
                       info = paste("ordered", tpl, forms[k]))
    }
  }
})

# ---- What the documents print ----------------------------------------------

test_that("the card of a ranking prints its positions and its items", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  doc <- parity_render(rk_lss("R"), "cards")
  rows <- parity_card_rows(doc, "rk[*]")
  cells <- vapply(rows, function(r) r[1], "")
  p <- which(cells == "Positions (3)")
  expect_length(p, 1L)
  expect_identical(rows[(p + 1L):(p + 3L)],
                   list(c("1", "Rank 1", "Rank 1"), c("2", "Rank 2", "Rank 2"),
                        c("3", "Rank 3", "Rank 3")))
  v <- which(cells == "Value")
  expect_identical(rows[(v + 1L):(v + 3L)],
                   list(c("A", "Apples", "Pommes"),
                        c("B", "Bread rolls", "Petits pains"),
                        c("C", "Cheese", "Fromage")))
  expect_identical(sort(parity_index_variables(doc)),
                   c("nxt", "rk[1]", "rk[2]", "rk[3]"))
})

test_that("the table prints one row per rank, then the items", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  doc <- parity_render(rk_lss("R"), "table")
  b <- rk_table_block(doc)
  expect_identical(unname(b[2:4, "No"]), c("1.1", "1.2", "1.3"))
  expect_identical(unname(b[2:4, "Variable"]), c("rk[1]", "rk[2]", "rk[3]"))
  expect_identical(unname(b[2:4, "en"]), c("Rank 1", "Rank 2", "Rank 3"))
  expect_identical(unname(b[2:4, "fr"]), c("Rank 1", "Rank 2", "Rank 3"))
  expect_identical(unname(b[5:7, "Value"]), c("A", "B", "C"))
  expect_identical(unname(b[5:7, "en"]), c("Apples", "Bread rolls", "Cheese"))
  expect_identical(unname(b[5:7, "fr"]), c("Pommes", "Petits pains", "Fromage"))
  expect_identical(nrow(b), 7L)
  expect_identical(sort(parity_index_variables(doc)),
                   c("nxt", "rk[1]", "rk[2]", "rk[3]"))
})

test_that("the readable questionnaire lists the items of a ranking", {
  skip_on_cran()
  skip_if_not_installed("officer")
  text <- rk_questionnaire_text(rk_lss("R"), "fr")
  i <- grep("Classez ces aliments.", text, fixed = TRUE)
  expect_length(i, 1L)
  expect_identical(text[i + 1:3],
                   c("A\tPommes", "B\tPetits pains", "C\tFromage"))
})

# ---- The condition of an item ----------------------------------------------

# LimeSurvey offers an item of a ranking only when its own condition is true
# (_CreateSubQLevelRelevanceAndValidationEqns(),
# application/helpers/expressions/em_manager_helper.php): the three
# documents print it as they print the condition of an option of a multiple
# choice.

rk_cond_b <- "((nxt.NAOK == \"x\"))"
rk_cond_c <- "((nxt.NAOK == \"y\"))"

# The cells of the row of the card of `rk` whose first cell is `label`.
rk_card_row <- function(doc, label) {
  rows <- parity_card_rows(doc, "rk[*]")
  hit <- Filter(function(r) identical(r[[1]], label), rows)
  if (length(hit) == 0L) return(NULL)
  hit[[1]]
}

# The Filter cell of the meta band of the card of `rk`.
rk_band_filter <- function(doc) {
  t <- Filter(function(t) {
    any(vapply(t, function(r) "rk[*]" %in% r, logical(1)))
  }, doc$tables)[[1]]
  head <- t[[1]]
  row <- Filter(function(r) "rk[*]" %in% r, t)[[1]]
  row[[which(head == "Filter")]]
}

# A render in both languages with the chrome in French.
rk_render_fr <- function(lss, template) {
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out), add = TRUE)
  suppressMessages(suppressWarnings(render_documentation(
    lss, out, languages = c("en", "fr"), template = template,
    chrome_lang = "fr", show_audit = FALSE
  )))
  parity_read_docx(out)
}

test_that("the model keeps the condition of an item", {
  q <- rk_question(lss_model(rk_lss("R", relevance = rk_cond_b)))
  expect_identical(vapply(q$subquestions, function(s) s$relevance, ""),
                   c("1", rk_cond_b, "1"))
})

test_that("cards: the Filter row of a ranking follows its Value rows", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  doc <- parity_render(rk_lss("R", relevance = rk_cond_b), "cards")
  rows <- parity_card_rows(doc, "rk[*]")
  cells <- vapply(rows, function(r) r[1], "")
  v <- which(cells == "Value")
  expect_identical(cells[(v + 1L):length(cells)], c("A", "B", "C", "Filter"))
  expect_identical(rows[[length(rows)]],
                   c("Filter", "B: nxt = x", "B: nxt = x"))
  # Two items with a condition: one line each, in the order of the items.
  two <- parity_render(rk_lss("R", relevance = c(C = rk_cond_c, B = rk_cond_b)),
                       "cards")
  expect_identical(rk_card_row(two, "Filter")[[2]],
                   "B: nxt = x\nC: nxt = y")
  # No item with a condition: no row.
  expect_null(rk_card_row(parity_render(rk_lss("R"), "cards"), "Filter"))
  # The raw form under the line.
  raw <- parity_render(rk_lss("R", relevance = rk_cond_b), "cards",
                       show_raw_filter = TRUE)
  expect_identical(rk_card_row(raw, "Filter")[[2]],
                   "B: nxt = x\nnxt.NAOK == \"x\"")
})

test_that("table: the row of an item prints its condition in its Filter cell", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  doc <- parity_render(rk_lss("R", relevance = rk_cond_b), "table")
  b <- rk_table_block(doc)
  expect_identical(nrow(b), 7L)
  expect_identical(unname(b[5:7, "Value"]), c("A", "B", "C"))
  expect_identical(unname(b[5:7, "Filter"]),
                   c("", "Subquestion: nxt = x", ""))
  # The rank rows keep an empty cell, the parent row its own line.
  expect_identical(unname(b[2:4, "Filter"]), c("", "", ""))
  expect_identical(unname(b[1, "Filter"]), "All")
  raw <- rk_table_block(parity_render(rk_lss("R", relevance = rk_cond_b),
                                      "table", show_raw_filter = TRUE))
  expect_identical(unname(raw[5:7, "Filter"]),
                   c("", "Subquestion: nxt = x\nnxt.NAOK == \"x\"", ""))
  # Two items with a condition.
  two <- rk_table_block(parity_render(
    rk_lss("R", relevance = c(B = rk_cond_b, C = rk_cond_c)), "table"
  ))
  expect_identical(unname(two[5:7, "Filter"]),
                   c("", "Subquestion: nxt = x", "Subquestion: nxt = y"))
})

test_that("lss_table_filter_row_lines() reads the condition of a value row", {
  skip_if_not_installed("flextable")
  th <- lss_render_theme()
  th$chrome <- lss_chrome_strings("en")
  # An answer option: no condition.
  expect_null(lss_table_filter_row_lines(list(kind = "value", code = "1"), th))
  expect_null(lss_table_filter_row_lines(
    list(kind = "value", code = "A", relevance = "1"), th
  ))
  item <- lss_table_filter_row_lines(
    list(kind = "value", code = "B", relevance = rk_cond_b), th
  )
  expect_identical(vapply(item, function(l) l$label, ""), "Subquestion")
  expect_identical(item[[1]]$plain, "nxt = x")
})

test_that("table: the value rows of a list stay empty next to a ranking item", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  lss <- demo_lss()
  qid <- lss$questions$qid[lss$questions$title == "devicerank"]
  hit <- lss$subquestions$parent_qid == qid & lss$subquestions$title == "PC"
  lss$subquestions$relevance[hit] <- "((age.NAOK > 30))"
  lss$questions <- lss$questions[lss$questions$title %in%
                                   c("incomefeel", "devicerank"), , drop = FALSE]
  grid <- parity_table_grid(parity_render(lss, "table"))
  list_rows <- parity_grid_block(grid, "incomefeel")
  expect_gt(nrow(list_rows), 2L)
  expect_true(all(list_rows[-1L, "Filter"] == ""))
  rk <- parity_grid_block(grid, "devicerank[1]")
  rk <- rk[rk[, "Value"] %in% c("SP", "PC", "TB", "TV"), , drop = FALSE]
  expect_identical(nrow(rk), 4L)
  expect_identical(unname(rk[rk[, "Value"] == "PC", "Filter"]),
                   "Subquestion: age > 30")
  expect_true(all(rk[rk[, "Value"] != "PC", "Filter"] == ""))
})

test_that("the readable questionnaire prints the condition after the item", {
  skip_on_cran()
  skip_if_not_installed("officer")
  lss <- rk_lss("R", relevance = rk_cond_b)
  text <- rk_questionnaire_text(lss)
  i <- grep("Rank these foods.", text, fixed = TRUE)
  expect_identical(text[i + 1:3],
                   c("A\tApples", "B\tBread rolls \u00B7 if nxt = x",
                     "C\tCheese"))
  # Without the codes, no condition.
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out), add = TRUE)
  suppressMessages(render_questionnaire(lss, out, language = "en",
                                        show_codes = FALSE))
  s <- officer::docx_summary(officer::read_docx(out))
  s <- s$text[!is.na(s$text) & nzchar(s$text)]
  expect_false(any(grepl("nxt = x", s, fixed = TRUE)))
  expect_true(any(grepl("Bread rolls", s, fixed = TRUE)))
})

test_that("each condition of a ranking prints at its own place", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  lss <- rk_lss("R", relevance = rk_cond_b,
                attrs = list(c("array_filter", "food")),
                grelevance = "((age.NAOK >= 18))",
                qrelevance = "((consent.NAOK == \"Y\"))")
  ge <- "\u2265"
  levels <- paste0("Group: age ", ge, " 18\nQuestion: consent = Y\n",
                   "Array filter: shown if chosen in food")
  cards <- parity_render(lss, "cards")
  expect_identical(rk_band_filter(cards), levels)
  expect_identical(rk_card_row(cards, "Filter")[[2]], "B: nxt = x")
  b <- rk_table_block(parity_render(lss, "table"))
  expect_identical(unname(b[1, "Filter"]), levels)
  expect_identical(unname(b[2:4, "Filter"]), c("", "", ""))
  expect_identical(unname(b[5:7, "Filter"]),
                   c("", "Subquestion: nxt = x", ""))
  text <- rk_questionnaire_text(lss)
  expect_true(paste("Group shown if age", ge, "18") %in% text)
  i <- grep("Rank these foods.", text, fixed = TRUE)
  expect_length(i, 1L)
  expect_match(text[i], "rk \u00B7 if consent = Y$")
  expect_identical(text[i + 1L], "Shown only if chosen in food")
  expect_identical(text[i + 2:4],
                   c("A\tApples", "B\tBread rolls \u00B7 if nxt = x",
                     "C\tCheese"))
})

test_that("items stored as answer options have no condition to print", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  lss <- rk_lss("answers", relevance = rk_cond_b)
  q <- rk_question(lss_model(lss))
  expect_identical(vapply(q$subquestions, function(s) s$relevance, ""),
                   c("1", "1", "1"))
  expect_null(rk_card_row(parity_render(lss, "cards"), "Filter"))
  b <- rk_table_block(parity_render(lss, "table"))
  expect_identical(unname(b[2:7, "Filter"]), rep("", 6L))
  text <- rk_questionnaire_text(lss)
  i <- grep("Rank these foods.", text, fixed = TRUE)
  expect_identical(text[i + 1:3],
                   c("A\tApples", "B\tBread rolls", "C\tCheese"))
})

test_that("the condition of an item in the French chrome", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  lss <- rk_lss("R", relevance = rk_cond_b)
  cards <- rk_render_fr(lss, "cards")
  expect_identical(rk_card_row(cards, "Filtre"),
                   c("Filtre", "B\u00A0: nxt = x", "B\u00A0: nxt = x"))
  b <- rk_table_block(rk_render_fr(lss, "table"))
  expect_identical(unname(b[5:7, "Filter"]),
                   c("", "Sous-question\u00A0: nxt = x", ""))
  text <- rk_questionnaire_text(lss, "fr")
  i <- grep("Classez ces aliments.", text, fixed = TRUE)
  expect_identical(text[i + 2L], "B\tPetits pains \u00B7 si nxt = x")
})

test_that("a condition on a rank reads the same for both forms of the file", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  for (tpl in c("cards", "table")) {
    a <- parity_render(rk_lss("answers"), tpl)$content
    expect_identical(parity_render(rk_lss("R"), tpl)$content, a, info = tpl)
    expect_true("rk_1 = B" %in% a, info = tpl)
  }
  text <- rk_questionnaire_text(rk_lss("answers"))
  expect_true(any(grepl("nxt \u00B7 if rk_1 = B", text, fixed = TRUE)))
  expect_identical(rk_questionnaire_text(rk_lss("R")), text)
})

# ---- The number of positions -----------------------------------------------

test_that("max_subquestions caps the positions when it is a whole number above 0", {
  q <- rk_question(lss_model(rk_lss("R")))
  with_max <- function(v) {
    q$attributes <- data.frame(qid = "10", attribute = "max_subquestions",
                               value = v, language = "",
                               stringsAsFactors = FALSE)
    lss_ranking_positions(q)
  }
  expect_identical(lss_ranking_positions(q), 3L)
  expect_identical(
    vapply(c("2", "3", "5", "0", "", "abc", "2.5", " 2 ", "-1"), with_max, 1L,
           USE.NAMES = FALSE),
    c(2L, 3L, 3L, 3L, 3L, 3L, 3L, 2L, 3L)
  )
  q$subquestions <- list()
  expect_identical(with_max("2"), 0L)
})

test_that("both layouts, the index and the numbers follow max_subquestions", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  cases <- list(c("2", 2L), c("3", 3L), c("5", 3L), c("0", 3L), c("", 3L),
                c("abc", 3L))
  for (cs in cases) {
    n <- as.integer(cs[2])
    lss <- rk_lss("R", attrs = list(c("max_subquestions", cs[1])))
    vars <- paste0("rk[", seq_len(n), "]")
    cards <- parity_render(lss, "cards")
    rows <- parity_card_rows(cards, "rk[*]")
    cells <- vapply(rows, function(r) r[1], "")
    p <- which(cells == sprintf("Positions (%d)", n))
    expect_length(p, 1L)
    expect_identical(cells[p + seq_len(n)], as.character(seq_len(n)),
                     info = cs[1])
    expect_identical(cells[p + n + 1L], "Value", info = cs[1])
    expect_identical(sort(parity_index_variables(cards)), c("nxt", vars),
                     info = cs[1])
    table <- parity_render(lss, "table")
    b <- rk_table_block(table)
    ranks <- b[b[, "Variable"] != "" & b[, "Field"] != "Question", , drop = FALSE]
    expect_identical(unname(ranks[, "Variable"]), vars, info = cs[1])
    expect_identical(unname(ranks[, "No"]), paste0("1.", seq_len(n)),
                     info = cs[1])
    expect_identical(sort(parity_index_variables(table)), c("nxt", vars),
                     info = cs[1])
    # The items stay three, whatever the cap.
    expect_identical(sum(b[, "Value"] %in% c("A", "B", "C")), 3L)
  }
})

test_that("the No column of the table is as wide as the last rank needs", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  items <- lapply(1:12, function(i) c(paste0("I", i), paste("Item", i),
                                      paste("Objet", i)))
  widths <- vapply(c("9", ""), function(v) {
    lss <- rk_lss("R", items = items, attrs = list(c("max_subquestions", v)))
    out <- tempfile(fileext = ".docx")
    dir <- tempfile()
    on.exit(unlink(c(out, dir), recursive = TRUE), add = TRUE)
    suppressMessages(render_documentation(lss, out, template = "table",
                                          show_audit = FALSE))
    utils::unzip(out, files = "word/document.xml", exdir = dir)
    xml <- xml2::read_xml(file.path(dir, "word", "document.xml"))
    g <- xml2::xml_find_all(xml, "//w:tblGrid", parity_w)
    cols <- lapply(g, function(x) {
      as.numeric(xml2::xml_attr(xml2::xml_find_all(x, "w:gridCol", parity_w),
                                "w:w", parity_w))
    })
    big <- Filter(function(x) length(x) == 9L, cols)[[1]]
    big[[2]]
  }, numeric(1))
  expect_equal(unname(widths),
               round(c(max(0.30, lss_no_width("1.9", 8, 6)),
                       lss_no_width("1.12", 8, 6)) * 1440))
})

# ---- Names and order -------------------------------------------------------

test_that("the rank columns are named Q[i] and Q_i", {
  expect_identical(lss_variable_name("rk", 1L), "rk[1]")
  expect_identical(lss_variable_name("rk", 2L, style = "underscore"), "rk_2")
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  lss <- rk_lss("answers")
  for (tpl in c("cards", "table")) {
    doc <- parity_render(lss, tpl, variable_names = "underscore")
    expect_identical(sort(parity_index_variables(doc)),
                     c("nxt", "rk_1", "rk_2", "rk_3"), info = tpl)
  }
  b <- rk_table_block(parity_render(lss, "table", variable_names = "underscore"))
  expect_identical(unname(b[2:4, "Variable"]), c("rk_1", "rk_2", "rk_3"))
})

test_that("the converter renames the answer_order of a converted ranking", {
  attrs_of <- function(x) x$question_attributes[, c("attribute", "value")]
  lss <- rk_lss("answers", attrs = list(c("max_subquestions", "2"),
                                        c("answer_order", "random")))
  out <- lss_ranking_as_subquestions(lss)
  expect_identical(nrow(out$question_attributes), nrow(lss$question_attributes))
  expect_identical(out$question_attributes$attribute,
                   c("max_subquestions", "subquestion_order"))
  expect_identical(out$question_attributes$value, c("2", "random"))
  expect_identical(out$question_attributes[, c("qid", "language")],
                   lss$question_attributes[, c("qid", "language")])
  # A subquestion_order with a value wins: nothing is renamed.
  lss <- rk_lss("answers", attrs = list(c("answer_order", "random"),
                                        c("subquestion_order", "alphabetical")))
  expect_identical(lss_ranking_as_subquestions(lss)$question_attributes,
                   lss$question_attributes)
  # An empty subquestion_order does not.
  lss <- rk_lss("answers", attrs = list(c("subquestion_order", ""),
                                        c("answer_order", "random")))
  expect_identical(attrs_of(lss_ranking_as_subquestions(lss)),
                   data.frame(attribute = c("subquestion_order", "subquestion_order"),
                              value = c("", "random"),
                              stringsAsFactors = FALSE))
  # A ranking stored as subquestions is not touched.
  for (form in c("R", "T")) {
    lss <- rk_lss(form, attrs = list(c("answer_order", "random")))
    expect_identical(lss_ranking_as_subquestions(lss), lss, info = form)
  }
  # Without attributes, the items are converted all the same.
  lss <- rk_lss("answers")
  expect_null(lss$question_attributes)
  out <- lss_ranking_as_subquestions(lss)
  expect_null(out$question_attributes)
  expect_identical(out$subquestions$title, c("A", "B", "C"))
})

test_that("the order note of a ranking reads subquestion_order only", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  ch <- lss_chrome_strings("en")
  rnd <- ch$value_order_random
  alpha <- ch$value_order_alphabetical
  cases <- list(
    list("answers", list(c("answer_order", "random")), rnd),
    list("answers", list(c("answer_order", "alphabetical"),
                         c("subquestion_order", "random")), rnd),
    list("R", list(c("subquestion_order", "alphabetical")), alpha),
    list("R", list(c("answer_order", "random")), NULL),
    list("R", list(c("subquestion_order", "random"),
                   c("answer_order", "alphabetical")), rnd),
    list("R", list(c("subquestion_order", "normal"),
                   c("answer_order", "random")), NULL)
  )
  for (cs in cases) {
    lss <- rk_lss(cs[[1]], attrs = cs[[2]])
    info <- paste(cs[[1]], paste(unlist(cs[[2]]), collapse = " "))
    rows <- parity_card_rows(parity_render(lss, "cards"), "rk[*]")
    value <- Filter(function(r) identical(r[1], "Value"), rows)[[1]]
    b <- rk_table_block(parity_render(lss, "table"))
    order <- b[b[, "Field"] == "Order", , drop = FALSE]
    if (is.null(cs[[3]])) {
      expect_identical(value, c("Value", "", ""), info = info)
      expect_identical(nrow(order), 0L, info = info)
    } else {
      expect_identical(value, c("Value", cs[[3]], cs[[3]]), info = info)
      expect_identical(unname(order[, "en"]), cs[[3]], info = info)
    }
  }
})

test_that("the demo ranking keeps its alphabetical order in both layouts", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  alpha <- lss_chrome_strings("en")$value_order_alphabetical
  lss <- demo_lss()
  rows <- parity_card_rows(parity_render(lss, "cards", key = "demo"),
                           "devicerank[*]")
  value <- Filter(function(r) identical(r[1], "Value"), rows)[[1]]
  expect_identical(value, c("Value", alpha, alpha))
  grid <- parity_table_grid(parity_render(lss, "table", key = "demo"))
  i <- which(grid[, "Variable"] == "devicerank[4]")
  nxt <- which(grid[, "Field"] == "Order")
  nxt <- nxt[nxt > i][1]
  expect_identical(unname(grid[nxt, "en"]), alpha)
  expect_true(all(grid[(i + 1L):(nxt - 1L), "Field"] == ""))
})

# ---- The audit -------------------------------------------------------------

test_that("the audit finds the same in both forms of a ranking", {
  ws <- rk_items()
  ws[[3]][1] <- "C D"
  dup <- rk_items()
  dup[[3]][1] <- "A"
  cases <- list(
    plain = list(),
    missing = list(drop = "B"),
    empty_label = list(items = c(rk_items()[1:2], list(c("C", "", "")))),
    duplicate = list(items = dup),
    space = list(items = ws),
    none = list(items = list())
  )
  for (nm in names(cases)) {
    a <- do.call(rk_lss, c(list("answers"), cases[[nm]]))
    r <- do.call(rk_lss, c(list("R"), cases[[nm]]))
    fa <- audit_lss(a)$findings
    expect_identical(audit_lss(r)$findings, fa, info = nm)
    expect_false("missing_options" %in% fa$check, info = nm)
  }
  find <- function(nm) {
    audit_lss(do.call(rk_lss, c(list("answers"), cases[[nm]])))$findings
  }
  expect_identical(nrow(find("plain")), 0L)
  f <- find("missing")
  expect_identical(f$location, "Subquestion 'rk / B'")
  expect_identical(f$language, "fr")
  f <- find("empty_label")
  expect_identical(f$location, "Subquestion 'rk / C'")
  expect_identical(f$severity, "warning")
  expect_true(any(find("duplicate")$message == "Duplicate subquestion code: 'A'."))
  expect_identical(find("space")$check, "code_whitespace")
  expect_identical(find("space")$location, "Subquestion 'C D'")
  f <- find("none")
  expect_identical(f$check, "missing_subquestions")
  expect_identical(f$message,
                   "Type 'Ranking' expects subquestions, but none are defined.")
})

test_that("an answer of no question is still an orphan", {
  lss <- rk_lss("answers")
  lss$answers$qid[3] <- "99"
  f <- audit_lss(lss)$findings
  expect_identical(f$check[f$check == "orphan_answer"], "orphan_answer")
  expect_identical(f$location[f$check == "orphan_answer"], "Answer 'C'")
})

# ---- The cover -------------------------------------------------------------

test_that("the cover counts the items of a ranking as subquestions", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  counts <- function(lss) {
    out <- tempfile(fileext = ".docx")
    on.exit(unlink(out), add = TRUE)
    suppressMessages(render_documentation(lss, out, show_audit = FALSE))
    rows <- unlist(parity_read_docx(out)$tables, recursive = FALSE)
    vapply(c("Subquestions", "Answer options"), function(lbl) {
      hit <- Filter(function(r) identical(r[1], lbl), rows)
      hit[[1]][2]
    }, "")
  }
  expect_identical(unname(counts(rk_lss("answers"))), c("3", "0"))
  expect_identical(unname(counts(rk_lss("R"))), c("3", "0"))
})
