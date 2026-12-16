# The array filters of a question (`array_filter`, `array_filter_exclude`):
# a labelled line of the Filter cell of render_documentation(), in both
# layouts, and a hint above the rows or the options in render_questionnaire()
# when the codes are shown.
#
# No shipped fixture holds an active array filter: they are set on a copy of
# the parsed demo survey, one row per attribute without a language, as
# LimeSurvey stores them.

af_w <- c(w = "http://schemas.openxmlformats.org/wordprocessingml/2006/main")
af_ge <- "\u2265"

af_set <- function(lss, code, attr, value) {
  qa <- lss$question_attributes
  id <- lss$questions$qid[lss$questions$title == code]
  hit <- qa$qid == id & qa$attribute == attr
  if (any(hit)) {
    qa$value[hit] <- value
  } else {
    qa <- rbind(qa, data.frame(qid = id, attribute = attr, value = value,
                               language = "", stringsAsFactors = FALSE))
  }
  lss$question_attributes <- qa
  lss
}

# The demo with array filters on an array (F, one source), a multiple
# choice (two sources, exclude), a list (both attributes), a ranking (spaces,
# an empty entry, a code of no question), a multiple choice with comments
# and "Other", an array (A) with its own condition and a dropdown list (a
# type LimeSurvey does not filter). With `group_cond`, the group of
# dailyresources gets a condition and its row TIME one of its own. Only the
# questions the tests read are kept.
af_lss <- function(group_cond = TRUE, keep = NULL) {
  lss <- demo_lss()
  lss <- af_set(lss, "dailyresources", "array_filter", "supportsources")
  lss <- af_set(lss, "socialmedia", "array_filter_exclude",
                "nationality;supportsources")
  lss <- af_set(lss, "workstatus", "array_filter", "socialmedia")
  lss <- af_set(lss, "workstatus", "array_filter_exclude", "nationality")
  lss <- af_set(lss, "devicerank", "array_filter", "socialmedia; ;nosuch;")
  lss <- af_set(lss, "eservices", "array_filter", "nationality")
  lss <- af_set(lss, "loneliness", "array_filter", "supportsources")
  lss$questions$relevance[lss$questions$title == "loneliness"] <-
    "((age.NAOK > 30))"
  lss <- af_set(lss, "incomedecile", "array_filter", "supportsources")
  if (group_cond) {
    dr <- lss$questions$title == "dailyresources"
    lss$groups$grelevance[lss$groups$gid == lss$questions$gid[dr]] <-
      "((age.NAOK >= 18))"
    hit <- lss$subquestions$parent_qid == lss$questions$qid[dr] &
      lss$subquestions$title == "TIME"
    lss$subquestions$relevance[hit] <- "((age.NAOK > 25))"
  }
  if (is.null(keep)) {
    keep <- c("nationality", "loneliness", "incomedecile", "dailyresources",
              "supportsources", "workstatus", "socialmedia", "devicerank",
              "eservices")
  }
  lss$questions <- lss$questions[lss$questions$title %in% keep, , drop = FALSE]
  lss
}

af_text <- function(node) {
  paras <- xml2::xml_find_all(node, "descendant-or-self::w:p", af_w)
  paste(vapply(paras, function(p) {
    bits <- xml2::xml_find_all(p, ".//w:r/w:t | .//w:r/w:br", af_w)
    paste(ifelse(xml2::xml_name(bits) == "br", "\n", xml2::xml_text(bits)),
          collapse = "")
  }, ""), collapse = "\n")
}

af_read <- function(out) {
  dir <- tempfile()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  utils::unzip(out, exdir = dir)
  xml2::read_xml(file.path(dir, "word", "document.xml"))
}

af_render <- function(lss, ..., chrome_lang = "en") {
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out), add = TRUE)
  suppressMessages(suppressWarnings(
    render_documentation(lss, out, languages = "en", chrome_lang = chrome_lang,
                         show_audit = FALSE, ...)
  ))
  af_read(out)
}

af_rows <- function(doc) {
  lapply(xml2::xml_find_all(doc, "//w:tbl/w:tr", af_w), function(tr) {
    vapply(xml2::xml_find_all(tr, "w:tc", af_w), af_text, "")
  })
}

# The cell `k` of the first row whose cell `j` is `value`.
af_cell <- function(rows, j, value, k) {
  hit <- Filter(function(r) length(r) >= max(j, k) && identical(r[[j]], value),
                rows)
  if (length(hit) == 0L) return(NA_character_)
  hit[[1]][[k]]
}

# The cell `k` of the row right above the first row whose cell `j` is
# `value` (the parent row of a multiple choice or a ranking).
af_cell_above <- function(rows, j, value, k) {
  i <- which(vapply(rows, function(r) {
    length(r) >= j && identical(r[[j]], value)
  }, logical(1)))[1]
  rows[[i - 1L]][[k]]
}

af_q <- function(type, attrs) {
  list(type = type, attributes = data.frame(
    qid = "1", attribute = names(attrs), value = unname(attrs),
    language = "", stringsAsFactors = FALSE
  ))
}

af_none <- list(shown = character(0), hidden = character(0))

# ---- The sources ------------------------------------------------------------

test_that("lss_array_filter_sources() reads the codes as the file holds them", {
  expect_identical(
    lss_array_filter_sources(af_q("F", c(array_filter = "Q1"))),
    list(shown = "Q1", hidden = character(0))
  )
  expect_identical(
    lss_array_filter_sources(af_q("M", c(array_filter = "Q1;Q2;Q3"))),
    list(shown = c("Q1", "Q2", "Q3"), hidden = character(0))
  )
  expect_identical(
    lss_array_filter_sources(af_q("M", c(array_filter_exclude = "Q4"))),
    list(shown = character(0), hidden = "Q4")
  )
  expect_identical(
    lss_array_filter_sources(af_q("L", c(array_filter = "Q1",
                                         array_filter_exclude = "Q2;Q3"))),
    list(shown = "Q1", hidden = c("Q2", "Q3"))
  )
  # Spaces around an entry, an empty entry, a trailing separator.
  expect_identical(
    lss_array_filter_sources(af_q("A", c(array_filter = "Q1; ;Q2;"))),
    list(shown = c("Q1", "Q2"), hidden = character(0))
  )
  expect_identical(
    lss_array_filter_sources(af_q("A", c(array_filter = " Q1 ;  Q2 "))),
    list(shown = c("Q1", "Q2"), hidden = character(0))
  )
  # A code that names no question is printed as written.
  expect_identical(
    lss_array_filter_sources(af_q("A", c(array_filter = "nosuch")))$shown,
    "nosuch"
  )
  # An empty, a blank value, a value of separators only, NA: nothing.
  for (v in c("", "   ", " ; ;", NA_character_)) {
    expect_identical(
      lss_array_filter_sources(af_q("A", c(array_filter = v,
                                           array_filter_exclude = v))),
      af_none, info = v
    )
  }
  expect_identical(lss_array_filter_sources(af_q("A", c(other = "x"))), af_none)
  expect_identical(lss_array_filter_sources(list(type = "A")), af_none)
  expect_identical(
    lss_array_filter_sources(list(type = "A", attributes = data.frame())),
    af_none
  )
  # array_filter_style is not a source.
  expect_identical(
    lss_array_filter_sources(af_q("A", c(array_filter_style = "1"))), af_none
  )
})

test_that("lss_array_filter_sources() reads the fourteen types LimeSurvey filters", {
  attrs <- c(array_filter = "Q1", array_filter_exclude = "Q2")
  for (tp in c("1", ":", ";", "A", "B", "C", "E", "F", "L", "M", "P", "K",
               "Q", "R")) {
    expect_identical(lss_array_filter_sources(af_q(tp, attrs)),
                     list(shown = "Q1", hidden = "Q2"), info = tp)
  }
  for (tp in c("H", "!", "O", "5", "D", "G", "N", "S", "T", "U", "X", "Y",
               "*", "|", "I", "J", NA_character_)) {
    expect_identical(lss_array_filter_sources(af_q(tp, attrs)), af_none,
                     info = tp)
  }
  expect_identical(lss_array_filter_sources(af_q(NULL, attrs)), af_none)
})

# ---- lss_filter_lines() -----------------------------------------------------

test_that("lss_filter_lines() adds one labelled line per array filter", {
  labels <- function(lines) vapply(lines, function(l) l$label, "")
  plains <- function(lines) vapply(lines, function(l) l$plain, "")
  one <- list(shown = "Q1", hidden = character(0))

  # Alone: the labelled form, no "All" line; the raw form is the line.
  expect_identical(
    lss_filter_lines("1", array_filter = one),
    list(list(label = "Array filter", plain = "shown if chosen in Q1",
              raw = "shown if chosen in Q1"))
  )
  expect_identical(
    plains(lss_filter_lines(NA, array_filter = list(
      shown = c("Q1", "Q2", "Q3"), hidden = character(0)
    ))),
    "shown if chosen in Q1 AND Q2 AND Q3"
  )
  expect_identical(
    plains(lss_filter_lines("", array_filter = list(
      shown = character(0), hidden = c("Q1", "Q2")
    ))),
    "hidden if chosen in Q1 OR Q2"
  )
  both <- lss_filter_lines(NULL, array_filter = list(shown = "Q1",
                                                     hidden = "Q2"))
  expect_identical(labels(both), c("Array filter", "Array filter"))
  expect_identical(plains(both),
                   c("shown if chosen in Q1", "hidden if chosen in Q2"))

  # With the other levels: group, question, array filter, subquestion.
  g <- "((age.NAOK >= 18))"
  q <- "((x.NAOK == 1))"
  s <- "((y.NAOK == 2))"
  expect_identical(labels(lss_filter_lines(q, array_filter = one)),
                   c("Question", "Array filter"))
  expect_identical(labels(lss_filter_lines("1", g, array_filter = one)),
                   c("Group", "Array filter"))
  expect_identical(labels(lss_filter_lines("1", NULL, s, array_filter = one)),
                   c("Array filter", "Subquestion"))
  expect_identical(
    labels(lss_filter_lines(q, g, s, array_filter = list(shown = "Q1",
                                                         hidden = "Q2"))),
    c("Group", "Question", "Array filter", "Array filter", "Subquestion")
  )

  # No source: the lines are those of before.
  for (af in list(NULL, af_none)) {
    expect_identical(lss_filter_lines(q, array_filter = af),
                     lss_filter_lines(q))
    expect_identical(lss_filter_lines(q, g, s, array_filter = af),
                     lss_filter_lines(q, g, s))
  }

  # In the chrome of the theme.
  fr <- list(chrome = lss_chrome_strings("fr"))
  expect_identical(
    lss_filter_lines("1", theme = fr, array_filter = list(
      shown = c("Q1", "Q2"), hidden = c("Q3", "Q4")
    )),
    list(
      list(label = "Filtre de tableau",
           plain = "affich\u00E9 si choisi dans Q1 ET Q2",
           raw = "affich\u00E9 si choisi dans Q1 ET Q2"),
      list(label = "Filtre de tableau",
           plain = "masqu\u00E9 si choisi dans Q3 OU Q4",
           raw = "masqu\u00E9 si choisi dans Q3 OU Q4")
    )
  )
})

test_that("the chrome strings of the array filters, in five languages", {
  want <- list(
    en = c("Array filter", "shown if chosen in %s", "hidden if chosen in %s",
           "Shown only if chosen in %s", "Hidden if chosen in %s"),
    fr = c("Filtre de tableau", "affich\u00E9 si choisi dans %s",
           "masqu\u00E9 si choisi dans %s",
           "Affich\u00E9 seulement si choisi dans %s",
           "Masqu\u00E9 si choisi dans %s"),
    de = c("Matrix-Filter", "angezeigt, wenn in %s gew\u00E4hlt",
           "ausgeblendet, wenn in %s gew\u00E4hlt",
           "Nur angezeigt, wenn in %s gew\u00E4hlt",
           "Ausgeblendet, wenn in %s gew\u00E4hlt"),
    es = c("Filtro de matriz", "se muestra si se eligi\u00F3 en %s",
           "se oculta si se eligi\u00F3 en %s",
           "Solo se muestra si se eligi\u00F3 en %s",
           "Se oculta si se eligi\u00F3 en %s"),
    it = c("Filtro array", "mostrato se scelto in %s",
           "nascosto se scelto in %s", "Mostrato solo se scelto in %s",
           "Nascosto se scelto in %s")
  )
  keys <- c("filter_level_array", "filter_array_shown_fmt",
            "filter_array_hidden_fmt", "q_array_filter_fmt",
            "q_array_filter_exclude_fmt")
  for (lg in names(want)) {
    pack <- lss_chrome_strings(lg)
    expect_identical(unname(unlist(pack[keys])), want[[lg]], info = lg)
  }
})

test_that("lss_table_filter_row_lines() reads the array filter of a row", {
  skip_if_not_installed("flextable")
  th <- lss_render_theme()
  th$chrome <- lss_chrome_strings("en")
  af <- list(shown = "Q1", hidden = character(0))
  for (kind in c("leaf", "subq", "other")) {
    row <- list(kind = kind, relevance = "1", group_relevance = NULL,
                subq_relevance = NULL, array_filter = af)
    expect_identical(lss_table_filter_row_lines(row, th),
                     lss_filter_lines("1", theme = th, array_filter = af),
                     info = kind)
  }
  # An option of a multiple choice prints only its own condition.
  expect_null(lss_table_filter_row_lines(
    list(kind = "mc_option", relevance = "1", array_filter = af), th
  ))
})

# ---- render_documentation(), cards ------------------------------------------

test_that("cards: the Filter cell of each kind of item prints the array filter", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  rows <- af_rows(af_render(af_lss()))
  filter_of <- function(var) af_cell(rows, 2L, var, 5L)
  g_line <- paste("Group: age", af_ge, "18")
  a_supp <- "Array filter: shown if chosen in supportsources"

  # The rows of an array, in a group with a condition, one with its own.
  expect_identical(filter_of("dailyresources[TIME]"),
                   paste0(g_line, "\n", a_supp, "\nSubquestion: age > 25"))
  expect_identical(filter_of("dailyresources[MONEY]"),
                   paste0(g_line, "\n", a_supp))
  # An array whose question has a condition of its own.
  expect_identical(filter_of("loneliness[COMP]"),
                   paste0("Question: age > 30\n", a_supp))
  # A multiple choice with no other condition: no "All" line.
  expect_identical(filter_of("socialmedia[*]"),
                   "Array filter: hidden if chosen in nationality OR supportsources")
  # A list with both attributes.
  expect_identical(filter_of("workstatus"), paste0(
    "Array filter: shown if chosen in socialmedia\n",
    "Array filter: hidden if chosen in nationality"
  ))
  # A ranking: the entries trimmed, the empty ones dropped, the code of no
  # question kept.
  expect_identical(filter_of("devicerank[*]"),
                   "Array filter: shown if chosen in socialmedia AND nosuch")
  # A multiple choice with comments and its "Other".
  a_nat <- "Array filter: shown if chosen in nationality"
  expect_identical(filter_of("eservices[*]"), a_nat)
  expect_identical(filter_of("eservices[other]"), a_nat)
  # A dropdown list: LimeSurvey does not filter it.
  expect_identical(filter_of("incomedecile"), g_line)
  # A question without the attributes.
  expect_identical(filter_of("nationality[*]"), "All")
  expect_identical(filter_of("supportsources[*]"), g_line)
})

# ---- render_documentation(), table ------------------------------------------

test_that("table: the Filter cell of each kind of row prints the array filter", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  rows <- af_rows(af_render(af_lss(), template = "table"))
  filter_of <- function(var) af_cell(rows, 3L, var, 6L)
  g_line <- paste("Group: age", af_ge, "18")
  a_supp <- "Array filter: shown if chosen in supportsources"
  a_nat <- "Array filter: shown if chosen in nationality"

  expect_identical(filter_of("dailyresources[TIME]"),
                   paste0(g_line, "\n", a_supp, "\nSubquestion: age > 25"))
  expect_identical(filter_of("dailyresources[MONEY]"),
                   paste0(g_line, "\n", a_supp))
  expect_identical(filter_of("loneliness[COMP]"),
                   paste0("Question: age > 30\n", a_supp))
  expect_identical(filter_of("workstatus"), paste0(
    "Array filter: shown if chosen in socialmedia\n",
    "Array filter: hidden if chosen in nationality"
  ))
  # The parent row of a multiple choice and of a ranking; the option rows
  # and the rank rows keep an empty cell.
  expect_identical(af_cell_above(rows, 3L, "socialmedia[FB]", 6L),
                   "Array filter: hidden if chosen in nationality OR supportsources")
  expect_identical(filter_of("socialmedia[FB]"), "")
  expect_identical(af_cell_above(rows, 3L, "devicerank[1]", 6L),
                   "Array filter: shown if chosen in socialmedia AND nosuch")
  expect_identical(filter_of("devicerank[1]"), "")
  # A multiple choice with comments: the parent, the comments, "Other".
  expect_identical(af_cell_above(rows, 3L, "eservices[BANK]", 6L), a_nat)
  expect_identical(filter_of("eservices[BANK]"), "")
  expect_identical(filter_of("eservices[BANKcomment]"), a_nat)
  expect_identical(filter_of("eservices[other]"), a_nat)
  expect_identical(filter_of("eservices[othercomment]"), a_nat)
  expect_identical(filter_of("incomedecile"), g_line)
  nat <- lss_model(af_lss())$groups[[1]]$questions
  nat <- Filter(function(x) identical(x$code, "nationality"), nat)[[1]]
  expect_identical(af_cell_above(
    rows, 3L, paste0("nationality[", nat$subquestions[[1]]$code, "]"), 6L
  ), "All")
})

# ---- Both layouts: show_raw_filter, the five chrome languages ---------------

test_that("show_raw_filter = TRUE prints an array filter line once", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  lss <- af_lss(group_cond = FALSE,
                keep = c("workstatus", "loneliness", "socialmedia"))
  both <- paste0("Array filter: shown if chosen in socialmedia\n",
                 "Array filter: hidden if chosen in nationality")
  own <- paste0("Question: age > 30\nage.NAOK > 30\n",
                "Array filter: shown if chosen in supportsources")
  cards <- af_rows(af_render(lss, show_raw_filter = TRUE))
  expect_identical(af_cell(cards, 2L, "workstatus", 5L), both)
  expect_identical(af_cell(cards, 2L, "loneliness[COMP]", 5L), own)
  table <- af_rows(af_render(lss, template = "table", show_raw_filter = TRUE))
  expect_identical(af_cell(table, 3L, "workstatus", 6L), both)
  expect_identical(af_cell(table, 3L, "loneliness[COMP]", 6L), own)
})

test_that("both layouts print the label and the two sentences in five languages", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  lss <- af_lss(group_cond = FALSE,
                keep = c("workstatus", "socialmedia"))
  want <- list(
    en = c("Array filter: shown if chosen in socialmedia",
           "Array filter: hidden if chosen in nationality",
           "Array filter: hidden if chosen in nationality OR supportsources"),
    fr = c("Filtre de tableau\u00A0: affich\u00E9 si choisi dans socialmedia",
           "Filtre de tableau\u00A0: masqu\u00E9 si choisi dans nationality",
           "Filtre de tableau\u00A0: masqu\u00E9 si choisi dans nationality OU supportsources"),
    de = c("Matrix-Filter: angezeigt, wenn in socialmedia gew\u00E4hlt",
           "Matrix-Filter: ausgeblendet, wenn in nationality gew\u00E4hlt",
           "Matrix-Filter: ausgeblendet, wenn in nationality ODER supportsources gew\u00E4hlt"),
    es = c("Filtro de matriz: se muestra si se eligi\u00F3 en socialmedia",
           "Filtro de matriz: se oculta si se eligi\u00F3 en nationality",
           "Filtro de matriz: se oculta si se eligi\u00F3 en nationality O supportsources"),
    it = c("Filtro array: mostrato se scelto in socialmedia",
           "Filtro array: nascosto se scelto in nationality",
           "Filtro array: nascosto se scelto in nationality O supportsources")
  )
  for (lg in names(want)) {
    w <- want[[lg]]
    cards <- af_rows(af_render(lss, chrome_lang = lg))
    expect_identical(af_cell(cards, 2L, "workstatus", 5L),
                     paste0(w[1], "\n", w[2]), info = lg)
    expect_identical(af_cell(cards, 2L, "socialmedia[*]", 5L), w[3], info = lg)
    table <- af_rows(af_render(lss, template = "table", chrome_lang = lg))
    expect_identical(af_cell(table, 3L, "workstatus", 6L),
                     paste0(w[1], "\n", w[2]), info = lg)
    expect_identical(af_cell_above(table, 3L, "socialmedia[FB]", 6L), w[3],
                     info = lg)
  }
})

# ---- render_questionnaire() -------------------------------------------------

af_q_paras <- function(lss, ...) {
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out), add = TRUE)
  suppressMessages(suppressWarnings(render_questionnaire(lss, out, ...)))
  doc <- af_read(out)
  ps <- xml2::xml_find_all(doc, "//w:body/w:p", af_w)
  list(ps = ps, text = vapply(ps, af_text, ""))
}

test_that("questionnaire: the hint above the rows or the options, with the codes", {
  skip_on_cran()
  skip_if_not_installed("officer")
  lss <- af_lss()
  q <- af_q_paras(lss, language = "en")
  p <- q$text
  at <- function(x) {
    k <- which(p == x)
    expect_length(k, 1L)
    k
  }
  # A list with both attributes: two hints between the question and its
  # first option.
  k <- at("Shown only if chosen in socialmedia")
  expect_match(p[k - 1L], "workstatus$")
  expect_identical(p[k + 1L], "Hidden if chosen in nationality")
  expect_identical(p[k + 2L], "1In paid work")
  # A multiple choice, two sources: after its help, before its options.
  k <- at("Hidden if chosen in nationality OR supportsources")
  expect_identical(p[k - 1L], "Several answers possible.")
  expect_identical(p[k + 1L], "FBFacebook")
  # The rows of an array; the other array (loneliness) has the same
  # source.
  k <- which(p == "Shown only if chosen in supportsources")
  expect_length(k, 2L)
  k <- k[grepl("dailyresources$", p[k - 1L])]
  expect_length(k, 1L)
  expect_match(p[k + 1L], "^TIME")
  # A ranking.
  k <- at("Shown only if chosen in socialmedia AND nosuch")
  expect_match(p[k + 1L], "^SPSmartphone")
  # Each question prints its own hints, and no other.
  expect_identical(sum(grepl("chosen in", p, fixed = TRUE)), 7L)
  expect_identical(sum(p == "Shown only if chosen in nationality"), 1L)

  # In the style of the conditions: the run of the group condition.
  rpr <- function(i) {
    as.character(xml2::xml_find_first(q$ps[[i]], ".//w:r/w:rPr", af_w))
  }
  g <- at(paste("Group shown if age", af_ge, "18"))
  expect_identical(rpr(at("Shown only if chosen in socialmedia")), rpr(g))

  # In French.
  p_fr <- af_q_paras(lss, language = "fr")$text
  expect_true("Affich\u00E9 seulement si choisi dans socialmedia" %in% p_fr)
  expect_true("Masqu\u00E9 si choisi dans nationality OU supportsources" %in% p_fr)

  # Without the codes, nothing.
  p0 <- af_q_paras(lss, language = "en", show_codes = FALSE)$text
  expect_false(any(grepl("chosen in", p0, fixed = TRUE)))
  expect_true("In paid work" %in% p0)
})
