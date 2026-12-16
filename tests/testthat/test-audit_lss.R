test_that("audit_lss rejects objects that are not lss", {
  expect_error(audit_lss(list()), class = "lssdoc_bad_input")
})

test_that("the demo survey has no error- or warning-level findings", {
  path <- system.file("extdata", "demo_survey.lss", package = "lssdoc")
  skip_if_not(file.exists(path))
  a <- audit_lss(lss_cached(path))
  expect_s3_class(a, "lss_audit")
  # The demo survey is editorially clean: its only finding is an
  # informational note (an equation question carries no display text).
  expect_false(any(a$findings$severity %in% c("error", "warning")))
  expect_s3_class(as.data.frame(a), "data.frame")
})

test_that("an empty (non-equation) question text is flagged as an error", {
  path <- system.file("extdata", "demo_survey.lss", package = "lssdoc")
  skip_if_not(file.exists(path))
  lss <- lss_cached(path)

  # Blank the first non-equation question's text in every language; a
  # real question (unlike an equation) must carry text, so this is an
  # error-severity finding.
  i <- which(lss$questions$type != "*")[1]
  qid <- lss$questions$qid[i]
  lss$question_l10ns$question[lss$question_l10ns$qid == qid] <- ""

  a <- audit_lss(lss)
  empties <- a$findings[
    a$findings$check == "empty_in_all_languages" &
      grepl(lss$questions$title[i], a$findings$location, fixed = TRUE),
  ]
  expect_true(nrow(empties) >= 1)
  expect_true(all(empties$severity == "error"))
})

test_that("a missing translation in one language is detected", {
  path <- system.file("extdata", "demo_survey.lss", package = "lssdoc")
  skip_if_not(file.exists(path))
  lss <- lss_cached(path)

  # Blank out the fr text of the first question that has one.
  l10n <- lss$question_l10ns
  fr <- which(l10n$language == "fr" & nzchar(l10n$question))[1]
  l10n$question[fr] <- ""
  lss$question_l10ns <- l10n

  a <- audit_lss(lss)
  miss <- a$findings[a$findings$check == "missing_translation", ]
  expect_true(any(miss$language == "fr"))
})

test_that("duplicate question codes are flagged as errors", {
  path <- system.file("extdata", "demo_survey.lss", package = "lssdoc")
  skip_if_not(file.exists(path))
  lss <- lss_cached(path)

  # Force a duplicate variable code.
  lss$questions$title[2] <- lss$questions$title[1]

  a <- audit_lss(lss)
  dups <- a$findings[a$findings$check == "duplicate_code", ]
  expect_true(nrow(dups) >= 1)
  expect_true(all(dups$severity == "error"))
})

test_that("orphan subquestions are detected", {
  path <- system.file("extdata", "demo_survey.lss", package = "lssdoc")
  skip_if_not(file.exists(path))
  lss <- lss_cached(path)
  lss$subquestions$parent_qid[1] <- "999999999"

  a <- audit_lss(lss)
  expect_true(any(a$findings$check == "orphan_subquestion"))
})

test_that("an empty equation text is a note, not an error", {
  path <- system.file("extdata", "demo_survey.lss", package = "lssdoc")
  skip_if_not(file.exists(path))
  lss <- lss_cached(path)

  # Turn the first question into an empty equation in every language.
  lss$questions$type[1] <- "*"
  qid <- lss$questions$qid[1]
  is_q <- lss$question_l10ns$qid == qid
  lss$question_l10ns$question[is_q] <- ""

  a <- audit_lss(lss)
  this <- a$findings[
    a$findings$check == "empty_in_all_languages" &
      grepl(lss$questions$title[1], a$findings$location, fixed = TRUE),
  ]
  expect_true(nrow(this) >= 1)
  expect_true(all(this$severity == "note"))
})

test_that("a filter referencing a later variable is flagged as an error", {
  path <- system.file("extdata", "demo_survey.lss", package = "lssdoc")
  skip_if_not(file.exists(path))
  lss <- lss_cached(path)

  # Sort questions by display order so we can pick the first and a
  # later one deterministically.
  q_ord <- order(suppressWarnings(as.integer(lss$questions$question_order)))
  earlier_code <- lss$questions$title[q_ord[1]]
  later_code   <- lss$questions$title[q_ord[2]]

  # Inject a filter on the EARLIER question that references the LATER
  # question's code -- a forward reference.
  lss$questions$relevance[q_ord[1]] <- paste0(later_code, ".NAOK == 1")

  a <- audit_lss(lss)
  fwd <- a$findings[a$findings$check == "forward_filter_reference", ]
  expect_true(nrow(fwd) >= 1)
  expect_true(all(fwd$severity == "error"))
  expect_true(any(grepl(earlier_code, fwd$location, fixed = TRUE)))
  expect_true(any(grepl(later_code, fwd$message, fixed = TRUE)))
})

test_that("a backward filter reference does not trigger forward_filter_reference", {
  path <- system.file("extdata", "demo_survey.lss", package = "lssdoc")
  skip_if_not(file.exists(path))
  lss <- lss_cached(path)

  q_ord <- order(suppressWarnings(as.integer(lss$questions$question_order)))
  earlier_code <- lss$questions$title[q_ord[1]]

  # Inject a filter on a LATER question that references an EARLIER
  # code -- a legitimate backward reference.
  lss$questions$relevance[q_ord[3]] <- paste0(earlier_code, ".NAOK == 1")

  a <- audit_lss(lss)
  fwd <- a$findings[a$findings$check == "forward_filter_reference", ]
  # No forward refs introduced -- the only one would have been ours,
  # which is now backward.
  expect_equal(nrow(fwd), 0L)
})

test_that("an array whose subquestion scales do not match the answer scales is flagged", {
  path <- system.file("extdata", "demo_survey.lss", package = "lssdoc")
  skip_if_not(file.exists(path))
  lss <- lss_cached(path)

  # Find any question that has BOTH answers and subquestions.
  qid <- NA
  for (id in unique(lss$questions$qid)) {
    has_a <- !is.null(lss$answers)      && any(lss$answers$qid == id)
    has_s <- !is.null(lss$subquestions) && any(lss$subquestions$parent_qid == id)
    if (has_a && has_s) { qid <- id; break }
  }
  skip_if(is.na(qid), "No array-style question in the fixture")

  # Force one subquestion to claim a `scale_id` no answer option uses.
  sq_rows <- which(lss$subquestions$parent_qid == qid)
  lss$subquestions$scale_id[sq_rows[1]] <- "99"

  a <- audit_lss(lss)
  scale_findings <- a$findings[
    a$findings$check == "array_scale_missing_answers",
  ]
  expect_true(nrow(scale_findings) >= 1)
  expect_true(all(scale_findings$severity == "warning"))
})

test_that("whitespace in a question code is flagged as a warning", {
  path <- system.file("extdata", "demo_survey.lss", package = "lssdoc")
  skip_if_not(file.exists(path))
  lss <- lss_cached(path)

  lss$questions$title[1] <- paste0(lss$questions$title[1], " ")

  a <- audit_lss(lss)
  ws <- a$findings[a$findings$check == "code_whitespace", ]
  expect_true(nrow(ws) >= 1)
  expect_true(all(ws$severity == "warning"))
})

test_that("whitespace inside a code is also caught", {
  path <- system.file("extdata", "demo_survey.lss", package = "lssdoc")
  skip_if_not(file.exists(path))
  lss <- lss_cached(path)

  # Interior space, not just leading/trailing.
  lss$questions$title[1] <- "q 1"

  a <- audit_lss(lss)
  ws <- a$findings[a$findings$check == "code_whitespace", ]
  expect_true(nrow(ws) >= 1)
})

test_that("print.lss_audit paginates and respects n = Inf", {
  path <- system.file("extdata", "demo_survey.lss",
                      package = "lssdoc")
  skip_if_not(file.exists(path))
  a <- audit_lss(lss_cached(path))
  skip_if(a$n_findings < 2L, "Need >=2 findings to test pagination")

  # Default cap (20) -- output must mention the remaining count when
  # there are more than 20 findings.
  out <- utils::capture.output(print(a))
  out <- paste(out, collapse = "\n")
  if (a$n_findings > 20L) {
    expect_match(out, "more finding")
  } else {
    expect_no_match(out, "more finding")
  }

  # n = Inf -- never truncate.
  out_full <- utils::capture.output(print(a, n = Inf))
  out_full <- paste(out_full, collapse = "\n")
  expect_no_match(out_full, "more finding")
})

test_that("as.data.frame keeps a stable column set regardless of findings", {
  path <- system.file("extdata", "demo_survey.lss", package = "lssdoc")
  skip_if_not(file.exists(path))
  a <- audit_lss(lss_cached(path))
  expect_s3_class(as.data.frame(a), "data.frame")
  # Identity in structure: same columns whether empty or populated.
  expect_setequal(
    names(as.data.frame(a)),
    c("severity", "check", "location", "language", "message")
  )
})

# ---- the names a condition can use ---------------------------------------
# A one-language survey, written as a `.lss` file and read back.
# `questions` holds one c(code, type, relevance, other) per question, in the
# order of the survey; `subquestions` one c(parent code, code, scale_id,
# relevance) per subquestion, the relevance "1" when left out; `attrs` one
# c(question code, attribute, value) per attribute row. `groups` holds the
# condition of each group, named by the group, in the order of the survey;
# `in_group` the group of each question, the first group by default.
fr_lss <- function(questions, subquestions = list(), attrs = list(),
                   groups = c(G = "1"), in_group = NULL) {
  codes <- vapply(questions, `[`, "", 1L)
  if (is.null(in_group)) in_group <- rep(names(groups)[1], length(codes))
  qid_of <- function(code) {
    as.character(10L + match(code, codes))
  }
  gid_of <- function(code) {
    as.character(match(in_group[match(code, codes)], names(groups)))
  }
  qs <- lapply(seq_along(questions), function(i) {
    x <- questions[[i]]
    list(qid = qid_of(x[1]), parent_qid = "0", sid = "123456",
         gid = gid_of(x[1]), type = x[2], title = x[1],
         other = if (length(x) >= 4L) x[4] else "N", mandatory = "N",
         question_order = as.character(i), scale_id = "0",
         same_default = "0", relevance = x[3])
  })
  l10n <- lapply(seq_along(questions), function(i) {
    list(id = as.character(i), qid = qid_of(questions[[i]][1]),
         question = paste("Question", i), help = "", language = "en")
  })
  sq <- lapply(seq_along(subquestions), function(i) {
    x <- subquestions[[i]]
    list(qid = as.character(100L + i), parent_qid = qid_of(x[1]),
         sid = "123456", gid = gid_of(x[1]), type = "T", title = x[2],
         other = "N", mandatory = "N", question_order = as.character(i),
         scale_id = x[3], same_default = "0",
         relevance = if (length(x) >= 4L) x[4] else "1")
  })
  for (i in seq_along(subquestions)) {
    l10n[[length(l10n) + 1L]] <- list(
      id = as.character(100L + i), qid = as.character(100L + i),
      question = paste("Item", i), help = "", language = "en")
  }
  qa <- lapply(attrs, function(a) {
    list(qid = qid_of(a[1]), attribute = a[2], value = a[3], language = "")
  })
  xml <- c(
    '<?xml version="1.0" encoding="UTF-8"?>',
    "<document>",
    " <LimeSurveyDocType>Survey</LimeSurveyDocType>",
    " <DBVersion>722</DBVersion>",
    " <languages>", "  <language>en</language>", " </languages>",
    rk_section("surveys", list(list(sid = "123456", language = "en",
                                    additional_languages = ""))),
    rk_section("surveys_languagesettings", list(list(
      surveyls_survey_id = "123456", surveyls_language = "en",
      surveyls_title = "Index"))),
    rk_section("groups", lapply(seq_along(groups), function(k) {
      list(gid = as.character(k), sid = "123456",
           group_order = as.character(k), grelevance = groups[[k]])
    })),
    rk_section("group_l10ns", lapply(seq_along(groups), function(k) {
      list(id = as.character(k), gid = as.character(k),
           group_name = names(groups)[k], description = "", language = "en")
    })),
    rk_section("questions", qs),
    rk_section("question_l10ns", l10n),
    if (length(sq)) rk_section("subquestions", sq),
    if (length(qa)) rk_section("question_attributes", qa),
    "</document>"
  )
  f <- tempfile(fileext = ".lss")
  on.exit(unlink(f), add = TRUE)
  writeLines(xml, f)
  read_lss(f)
}

# The messages of the forward references the audit reports.
fr_messages <- function(lss) {
  f <- audit_lss(lss)$findings
  f$message[f$check == "forward_filter_reference"]
}

# The forward references the audit reports, as "<location>: <variable>", the
# location of a question shortened to its code.
fr_found <- function(lss) {
  f <- audit_lss(lss)$findings
  f <- f[f$check == "forward_filter_reference", , drop = FALSE]
  if (!nrow(f)) return(character(0))
  paste0(sub("^Question '(.*)'$", "\\1", f$location), ": ",
         sub("^[^']*'([^']*)'.*$", "\\1", f$message))
}

test_that("a subquestion with the code of an earlier question does not hide it", {
  lss <- fr_lss(
    list(c("age", "N", "1"),
         c("why", "S", "age.NAOK > 18"),
         c("arr", "F", "1")),
    list(c("arr", "age", "0"))
  )
  expect_identical(fr_found(lss), character(0))
  # A condition on a later question is still reported.
  lss <- fr_lss(
    list(c("why", "S", "age.NAOK > 18"),
         c("age", "N", "1"),
         c("arr", "F", "1")),
    list(c("arr", "age", "0"))
  )
  expect_identical(fr_found(lss), "why: age")
})

test_that("a bare subquestion code is not a name a condition can use", {
  lss <- fr_lss(
    list(c("first", "S", "SQ1.NAOK == 'Y'"),
         c("arr", "M", "1")),
    list(c("arr", "SQ1", "0"))
  )
  expect_identical(fr_found(lss), character(0))
  lss <- fr_lss(
    list(c("first", "S", "arr_SQ1.NAOK == 'Y'"),
         c("arr", "M", "1")),
    list(c("arr", "SQ1", "0"))
  )
  expect_identical(fr_found(lss), "first: arr_SQ1")
})

test_that("the ranks of a ranking are its names, not the codes of its items", {
  items <- list(c("rk", "A", "0"), c("rk", "B", "0"), c("rk", "C", "0"))
  lss <- fr_lss(
    list(c("before", "S", "rk_1.NAOK == 'A'"),
         c("rk", "R", "1"),
         c("after", "S", "rk_1.NAOK == 'A' and rk_3.NAOK == 'C'")),
    items
  )
  expect_identical(fr_found(lss), "before: rk_1")
  # The code of an item is a value, never a variable.
  lss <- fr_lss(
    list(c("before", "S", "rk_A.NAOK == 'A'"),
         c("rk", "R", "1")),
    items
  )
  expect_identical(fr_found(lss), character(0))
  # The whole answer is the code of the question.
  lss <- fr_lss(
    list(c("before", "S", "!is_empty(rk.NAOK)"),
         c("rk", "R", "1")),
    items
  )
  expect_identical(fr_found(lss), "before: rk")
  # max_subquestions caps the ranks: rk_3 does not exist.
  lss <- fr_lss(
    list(c("before", "S", "rk_2.NAOK == 'A' or rk_3.NAOK == 'A'"),
         c("rk", "R", "1")),
    items,
    list(c("rk", "max_subquestions", "2"))
  )
  expect_identical(fr_found(lss), "before: rk_2")
})

test_that("a dual scale has one name per scale, counted from 0", {
  lss <- fr_lss(
    list(c("first", "S",
           "ds_S1_0.NAOK == 'A' or ds_S1_1.NAOK == 'A' or ds_S1.NAOK == 'A' or ds_S1_2.NAOK == 'A'"),
         c("ds", "1", "1")),
    list(c("ds", "S1", "0"))
  )
  expect_setequal(fr_found(lss), c("first: ds_S1_0", "first: ds_S1_1"))
})

test_that("an array of numbers or of texts has one name per row and column", {
  for (type in c(":", ";")) {
    lss <- fr_lss(
      list(c("first", "S",
             "nm_R1_C1.NAOK == 1 or nm_R1.NAOK == 1 or nm_C1.NAOK == 1"),
           c("nm", type, "1")),
      list(c("nm", "R1", "0"), c("nm", "C1", "1"))
    )
    expect_identical(fr_found(lss), "first: nm_R1_C1", info = type)
  }
})

test_that("the names of Other, of the comments and of the file count are known", {
  later <- list(
    c("lst", "L", "1", "Y"),
    c("lwc", "O", "1"),
    c("mc", "M", "1", "Y"),
    c("mcc", "P", "1", "Y"),
    c("up", "|", "1")
  )
  subq <- list(c("mc", "SQ1", "0"), c("mcc", "SQ1", "0"))
  names_used <- c("lst_other", "lwc_comment", "mc_other", "mcc_other",
                  "mcc_SQ1comment", "mcc_othercomment", "up_filecount",
                  "up", "lst", "lwc")
  lss <- fr_lss(
    c(list(c("first", "S",
             paste0(names_used, ".NAOK == 'x'", collapse = " or "))), later),
    subq
  )
  expect_setequal(fr_found(lss), paste0("first: ", names_used))
  # Q_otherchecked is a column of the SPSS export, not a variable of the
  # Expression Manager, and a list without "Other" has no Q_other.
  lss <- fr_lss(
    c(list(c("first", "S",
             "mc_otherchecked.NAOK == 'Y' or lst2_other.NAOK == 'x'")),
      list(c("mc", "M", "1", "Y"), c("lst2", "L", "1"))),
    list(c("mc", "SQ1", "0"))
  )
  expect_identical(fr_found(lss), character(0))
})

test_that("the code of a question with subquestions names it as a whole", {
  # `that.arr.NAOK` stands for each subquestion of `arr`
  # (GetAllVarNamesForQ(), em_manager_helper.php), so the code alone has
  # the place of its question, whatever the type.
  subq <- list(c("arr", "SQ1", "0"))
  for (type in c("M", "P", "F", "K", "1", ":")) {
    lss <- fr_lss(
      list(c("first", "S", "count(that.arr.NAOK) > 0"),
           c("arr", type, "1")),
      subq
    )
    expect_identical(fr_found(lss), "first: arr", info = type)
    lss <- fr_lss(
      list(c("arr", type, "1"),
           c("last", "S", "count(that.arr.NAOK) > 0")),
      subq
    )
    expect_identical(fr_found(lss), character(0), info = type)
  }
  # A multiple choice with comments that has no subquestion has no
  # comment name.
  lss <- fr_lss(list(c("first", "S", "mcc_comment.NAOK == 'x'"),
                     c("mcc", "P", "1")))
  expect_identical(fr_found(lss), character(0))
})

test_that("a name the index does not hold is still skipped", {
  lss <- fr_lss(
    list(c("first", "S", "nowhere.NAOK == 1 and later.NAOK == 1"),
         c("later", "S", "1"))
  )
  expect_identical(fr_found(lss), "first: later")
})

# ---- the forms of a condition, and the places one is read ----------------

test_that("the names of a condition are read whatever its form", {
  expect_identical(lss_condition_refs('workstatus == "1"'), "workstatus")
  expect_identical(lss_condition_refs("is_empty(Q5) or count(Q5, Q6) > 1"),
                   c("Q5", "Q6"))
  expect_identical(
    lss_condition_refs("Q1.NAOK == 1 and Q2.valueNAOK > 3 or Q3.shown"),
    c("Q1", "Q2", "Q3")
  )
  # The end of a number, an attribute after a dot and a field of the
  # participant table after TOKEN: are not names.
  expect_identical(lss_condition_refs("Q1 * 2 > 1e5 and Q2 >= .5e3"),
                   c("Q1", "Q2"))
  expect_identical(lss_condition_refs("TOKEN:EMAIL == '' and Q1 == 1"),
                   c("TOKEN", "Q1"))
  # that.Q names Q; self and this stand for the question itself.
  expect_identical(lss_condition_refs("count(that.arr.sq_A.NAOK) > 0"),
                   "arr")
  expect_identical(lss_condition_refs("sum(self.NAOK) > this.NAOK"),
                   character(0))
  # The word operators and constants, in any case; a function, spaces
  # before its parenthesis included.
  expect_identical(
    lss_condition_refs("a eq 1 AND b GE 2 or c == TRUE or d != null"),
    c("a", "b", "c", "d")
  )
  expect_identical(lss_condition_refs("sum (a, b) > if(c, 1, 2)"),
                   c("a", "b", "c"))
  # Nothing inside a string is read, between either quotes, an escaped
  # quote included.
  expect_identical(
    lss_condition_refs("x == \"later\" or y == 'later' or z == \"a \\\" b\""),
    c("x", "y", "z")
  )
  # A single quote between two letters is an apostrophe, unless a word
  # operator follows it.
  expect_identical(lss_condition_refs("x == 'l'later'"), "x")
  expect_identical(lss_condition_refs("x == 'a'and later == 'b'"),
                   c("x", "later"))
  for (none in list(NULL, NA_character_, "", "1", "((1))")) {
    expect_identical(lss_condition_refs(none), character(0))
  }
})

test_that("a condition typed by hand is checked", {
  # A bare name: an earlier question gives no finding, a later one does.
  lss <- fr_lss(list(c("age", "N", "1"), c("why", "S", "age > 18")))
  expect_identical(fr_found(lss), character(0))
  lss <- fr_lss(list(c("why", "S", "age > 18"), c("age", "N", "1")))
  expect_identical(fr_found(lss), "why: age")
  expect_identical(
    fr_messages(lss),
    "Filter references variable 'age', which is not asked before this question."
  )
  # Names inside a function call and in arithmetic.
  lss <- fr_lss(list(
    c("first", "S", "is_empty(a) or count(b, c) > 1 or d * 2 + e > 10"),
    c("a", "S", "1"), c("b", "S", "1"), c("c", "S", "1"),
    c("d", "N", "1"), c("e", "N", "1")
  ))
  expect_setequal(fr_found(lss), paste0("first: ", c("a", "b", "c", "d", "e")))
})

test_that("an attribute known before the question is asked is no reference", {
  # LimeSurvey knows the id, the text or the relevance of a later question
  # before it is asked: no finding.
  lss <- fr_lss(list(
    c("first", "S",
      "later.qid > 0 and later.question != '' and later.relevanceStatus"),
    c("later", "S", "1")
  ))
  expect_identical(fr_found(lss), character(0))
  # Its answer is not known yet, whatever the attribute that reads it.
  for (a in c("NAOK", "value", "valueNAOK", "shown", "code")) {
    lss <- fr_lss(list(c("first", "S", sprintf("later.%s == 1", a)),
                       c("later", "S", "1")))
    expect_identical(fr_found(lss), "first: later", info = a)
  }
  expect_identical(lss_condition_refs("that.later.sq_X.NAOK > 0"), "later")
})

test_that("a string or a function name is not a name of the survey", {
  # The code of a later question inside a string, between either quotes.
  lss <- fr_lss(list(
    c("a", "S", "1"),
    c("first", "S", "a == \"later\" or a == 'later'"),
    c("later", "S", "1")
  ))
  expect_identical(fr_found(lss), character(0))
  # A function whose name is the code of a later question.
  lss <- fr_lss(list(
    c("a", "N", "1"),
    c("first", "S", "sum(a, 1) > 2"),
    c("sum", "N", "1")
  ))
  expect_identical(fr_found(lss), character(0))
})

test_that("the condition of a group is checked", {
  qs <- list(c("a", "S", "1"), c("b", "S", "1"), c("c", "S", "1"))
  in3 <- c("G1", "G2", "G3")
  # A question of the group itself, then of a later group.
  lss <- fr_lss(qs, groups = c(G1 = "1", G2 = "b == 1", G3 = "1"),
                in_group = in3)
  expect_identical(fr_found(lss), "Group 'G2': b")
  expect_identical(
    fr_messages(lss),
    paste0("Group filter references variable 'b', ",
           "which is asked in this group or after it.")
  )
  lss <- fr_lss(qs, groups = c(G1 = "1", G2 = "c.NAOK == 1", G3 = "1"),
                in_group = in3)
  expect_identical(fr_found(lss), "Group 'G2': c")
  # A question of an earlier group.
  lss <- fr_lss(qs, groups = c(G1 = "1", G2 = "a == 1", G3 = "1"),
                in_group = in3)
  expect_identical(fr_found(lss), character(0))
  # A group without a question: from the next question on.
  lss <- fr_lss(qs, groups = c(G1 = "1", G0 = "a == 1 or b == 1", G2 = "1",
                               G3 = "1"),
                in_group = in3)
  expect_identical(fr_found(lss), "Group 'G0': b")
})

test_that("the condition of a subquestion is checked", {
  qs <- list(c("a", "S", "1"), c("arr", "F", "1"), c("later", "S", "1"))
  # A later question.
  lss <- fr_lss(qs, list(c("arr", "SQ1", "0", "later == 1"),
                         c("arr", "SQ2", "0")))
  expect_identical(fr_found(lss), "Subquestion 'arr / SQ1': later")
  expect_identical(
    fr_messages(lss),
    paste0("Subquestion filter references variable 'later', ",
           "which is asked after its question.")
  )
  # A sibling row and an earlier question.
  lss <- fr_lss(qs, list(c("arr", "SQ1", "0"),
                         c("arr", "SQ2", "0", "arr_SQ1 == 'A' or a > 1")))
  expect_identical(fr_found(lss), character(0))
})

test_that("the sources of an array filter are checked", {
  qs <- list(c("src1", "M", "1"), c("arr", "F", "1"), c("src2", "M", "1"))
  subq <- list(c("src1", "A", "0"), c("arr", "A", "0"), c("src2", "A", "0"))
  # A later source; an earlier source and a code that names no question
  # give no finding.
  lss <- fr_lss(qs, subq,
                list(c("arr", "array_filter", "src1;src2;nowhere")))
  expect_identical(fr_found(lss), "arr: src2")
  expect_identical(
    fr_messages(lss),
    paste0("Array filter names question 'src2', ",
           "which is not asked before this question.")
  )
  # Its own code; array_filter_exclude. A source named by both filters is
  # reported once.
  lss <- fr_lss(qs, subq,
                list(c("arr", "array_filter", "arr; src2"),
                     c("arr", "array_filter_exclude", "src1;src2")))
  expect_identical(sort(fr_found(lss)), c("arr: arr", "arr: src2"))
  lss <- fr_lss(qs, subq,
                list(c("arr", "array_filter_exclude", "src1;src2")))
  expect_identical(fr_found(lss), "arr: src2")
})
