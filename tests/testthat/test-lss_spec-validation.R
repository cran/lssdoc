# `lss_spec()` is the authoring contract, and every rule it enforces is a
# sentence an author has to be able to act on. They are therefore checked one
# by one, on the smallest specification that can carry the rule -- no file is
# written and nothing is rendered, so the whole file costs milliseconds.
#
# The round trips that prove the contract holds live in `test-write_lss.R` and
# `test-as_lss_spec.R`; what is here is the refusal side.

one_group <- function(questions) list(list(title = "G", questions = questions))

a_text <- function(code = "Q1", ...) {
  utils::modifyList(
    list(code = code, kind = "text", text = "Une question ?"),
    list(...)
  )
}

a_single <- function(code = "Q1", options = NULL, ...) {
  # `options` is a parameter of its own: `modifyList()` merges two lists by
  # name and would leave the default list below untouched.
  q <- list(code = code, kind = "single", text = "Une question ?")
  q$options <- options %||% list(list(code = "1", text = "Oui"),
                                 list(code = "2", text = "Non"))
  utils::modifyList(q, list(...))
}

# The smallest valid specification, with one question replaced.
spec_with <- function(q, ...) {
  lss_spec(title = "T", groups = one_group(list(q)), ...)
}

# ---- the arguments themselves ------------------------------------------------

test_that("lss_spec refuses a title it cannot use", {
  expect_error(lss_spec(title = NULL, groups = one_group(list(a_text()))),
               class = "lssdoc_bad_spec")
  expect_error(lss_spec(title = 42, groups = one_group(list(a_text()))),
               class = "lssdoc_bad_spec")
  # a blank string is no title at all, and is caught after normalization
  expect_error(lss_spec(title = "   ", groups = one_group(list(a_text()))),
               class = "lssdoc_bad_spec")
})

test_that("lss_spec needs a non-empty list of groups", {
  expect_error(lss_spec(title = "T", groups = list()), class = "lssdoc_bad_spec")
  expect_error(lss_spec(title = "T", groups = "G"), class = "lssdoc_bad_spec")
})

test_that("the declared languages are validated", {
  g <- one_group(list(a_text()))
  expect_error(lss_spec(title = "T", groups = g, language = ""),
               class = "lssdoc_bad_spec")
  expect_error(lss_spec(title = "T", groups = g, language = c("fr", "en")),
               class = "lssdoc_bad_spec")
  expect_error(lss_spec(title = "T", groups = g, language = NA_character_),
               class = "lssdoc_bad_spec")
  expect_error(lss_spec(title = "T", groups = g, languages = character()),
               class = "lssdoc_bad_spec")
  expect_error(lss_spec(title = "T", groups = g, languages = NA_character_),
               class = "lssdoc_bad_spec")
  expect_error(lss_spec(title = "T", groups = g, languages = c("fr", "")),
               class = "lssdoc_bad_spec")
})

# ---- localizable texts --------------------------------------------------------

test_that("a localizable text is a string, or a value keyed by language", {
  g <- one_group(list(a_text()))
  expect_error(lss_spec(title = "T", groups = g, welcome = 42),
               class = "lssdoc_bad_spec")
  expect_error(lss_spec(title = "T", groups = g, welcome = list()),
               class = "lssdoc_bad_spec")
  expect_error(lss_spec(title = "T", groups = g, welcome = list(fr = 1)),
               class = "lssdoc_bad_spec")
  expect_error(lss_spec(title = "T", groups = g, welcome = NA_character_),
               class = "lssdoc_bad_spec")
  expect_error(lss_spec(title = "T", groups = g, welcome = c(fr = "a", "b")),
               class = "lssdoc_bad_spec")
  expect_error(lss_spec(title = "T", groups = g, welcome = list(fr = "a", fr = "b")),
               class = "lssdoc_bad_spec")

  # an empty string carries no language of its own and no text either: it is
  # dropped, not refused
  expect_null(lss_spec(title = "T", groups = g, welcome = "")$welcome)
})

test_that("a localized text must give the primary language", {
  # everything else is bilingual, so the welcome text is the only field that
  # can raise: the primary language is the one write_lss() emits as the base
  expect_error(
    lss_spec(
      title = list(fr = "T", en = "T"),
      languages = c("fr", "en"),
      groups = list(list(title = list(fr = "G", en = "G"),
                         questions = list(a_text(text = list(fr = "Q", en = "Q"))))),
      welcome = list(en = "Hello")
    ),
    class = "lssdoc_bad_spec"
  )
})

test_that("loc_text reads a value that is not localized yet", {
  expect_identical(loc_text("abc"), "abc")
  expect_identical(loc_text(list()), "")
  expect_identical(loc_text(list(), default = "-"), "-")
  expect_identical(loc_text(NULL, default = "-"), "-")
})

# ---- groups, questions and their item lists ----------------------------------

test_that("a group needs at least one question", {
  expect_error(
    lss_spec(title = "T", groups = list(list(title = "G", questions = list()))),
    class = "lssdoc_bad_spec"
  )
})

test_that("an item of an option list is a string or a list", {
  expect_error(spec_with(a_single(options = list(1, 2))),
               class = "lssdoc_bad_spec")
})

test_that("an array says what its rows and its columns are", {
  # rows and columns both required
  expect_error(
    spec_with(list(code = "Q1", kind = "array", text = "Q ?",
                   columns = list(list(code = "1", text = "A")))),
    class = "lssdoc_bad_spec"
  )
  # a fixed-scale array carries rows only, and still needs them
  expect_error(
    spec_with(list(code = "Q1", kind = "array5", text = "Q ?")),
    class = "lssdoc_bad_spec"
  )
})

# ---- a field the kind does not use ---------------------------------------------

two_items <- list(list(code = "1", text = "A"), list(code = "2", text = "B"))
two_rows <- list(list(code = "R1", text = "Ligne 1"),
                 list(code = "R2", text = "Ligne 2"))

# The refusal of one field: the class, the field named on the condition and
# the sentence that says which.
expect_unused_field <- function(q, field) {
  err <- expect_error(spec_with(q), class = "lssdoc_bad_spec")
  expect_identical(err$spec_field, field)
  expect_match(conditionMessage(err),
               paste0("questions carry no ", field, "."), fixed = TRUE)
}

test_that("a choice question refuses rows and columns", {
  expect_unused_field(a_single(rows = two_rows), "rows")
  expect_unused_field(a_single(columns = two_items), "columns")
})

test_that("a battery refuses rows and columns", {
  battery <- list(code = "Q1", kind = "multitext", text = "Q ?",
                  options = two_items)
  expect_unused_field(c(battery, list(rows = two_rows)), "rows")
  expect_unused_field(c(battery, list(columns = two_items)), "columns")
})

test_that("an array refuses options", {
  array <- list(code = "Q1", kind = "array", text = "Q ?", rows = two_rows,
                columns = two_items)
  expect_unused_field(c(array, list(options = two_items)), "options")
  # a fixed scale too, which also refuses columns (its scale is implicit)
  array5 <- list(code = "Q1", kind = "array5", text = "Q ?", rows = two_rows)
  expect_unused_field(c(array5, list(options = two_items)), "options")
  expect_error(spec_with(c(array5, list(columns = two_items))),
               class = "lssdoc_bad_spec")
})

test_that("a scalar question refuses options, rows and columns", {
  expect_unused_field(a_text(options = two_items), "options")
  expect_unused_field(a_text(rows = two_rows), "rows")
  expect_unused_field(a_text(columns = two_items), "columns")
  # a fixed scale declares no option of its own either
  yesno <- list(code = "Q1", kind = "yesno", text = "Q ?")
  expect_unused_field(c(yesno, list(options = two_items)), "options")
})

test_that("a text display refuses options, rows and columns", {
  display <- list(code = "Q1", kind = "display", text = "Info")
  expect_unused_field(c(display, list(options = two_items)), "options")
  expect_unused_field(c(display, list(rows = two_rows)), "rows")
  expect_unused_field(c(display, list(columns = two_items)), "columns")
})

test_that("an empty list in a field the kind does not use is no field", {
  expect_s3_class(spec_with(a_single(rows = list(), columns = list())),
                  "lss_spec")
  expect_s3_class(spec_with(a_text(options = list(), rows = list(),
                                   columns = list())),
                  "lss_spec")
})

test_that("option codes are unique and every item carries a label", {
  expect_error(
    spec_with(a_single(options = list(list(code = "1", text = "Oui"),
                                      list(code = "1", text = "Non")))),
    class = "lssdoc_bad_spec"
  )
  expect_error(
    spec_with(a_single(options = list(list(code = "1", text = "Oui"),
                                      list(code = "2", text = "   ")))),
    class = "lssdoc_bad_spec"
  )
})

test_that("an array row or column cannot be the native other option", {
  expect_error(
    spec_with(list(code = "Q1", kind = "array", text = "Q ?",
                   rows = list(list(code = "R1", text = "Ligne"),
                               list(other = TRUE, text = "Autre")),
                   columns = list(list(code = "1", text = "A"),
                                  list(code = "2", text = "B")))),
    class = "lssdoc_bad_spec"
  )
})

test_that("an exclusive option only exists on a multiple choice", {
  expect_error(
    spec_with(a_single(options = list(list(code = "1", text = "Oui"),
                                      list(code = "2", text = "Non",
                                           exclusive = TRUE)))),
    class = "lssdoc_bad_spec"
  )
})

# ---- the native other option --------------------------------------------------

test_that("at most one option is the other option", {
  expect_error(
    spec_with(a_single(options = list(list(code = "1", text = "Oui"),
                                      list(other = TRUE, text = "Autre"),
                                      list(other = TRUE, text = "Encore")))),
    class = "lssdoc_bad_spec"
  )
})

test_that("the kinds that allow the other option are named from the table", {
  ranking <- list(code = "Q1", kind = "ranking", text = "Classez",
                  options = list(list(code = "1", text = "A"),
                                 list(code = "2", text = "B"),
                                 list(other = TRUE, text = "Autre")))
  err <- expect_error(spec_with(ranking), class = "lssdoc_bad_spec")
  expect_match(conditionMessage(err), "single", fixed = TRUE)

  # the sentence stays grammatical if the table ever holds a single such kind
  testthat::local_mocked_bindings(kinds_where = function(...) "single")
  err1 <- expect_error(spec_with(ranking), class = "lssdoc_bad_spec")
  expect_match(conditionMessage(err1), "single", fixed = TRUE)
})

test_that("other_position needs an other option, and a position it knows", {
  expect_error(spec_with(a_single(other_position = "end")),
               class = "lssdoc_bad_spec")
  expect_error(
    spec_with(a_single(options = list(list(code = "1", text = "Oui"),
                                      list(other = TRUE, text = "Autre")),
                       other_position = "au milieu")),
    class = "lssdoc_bad_spec"
  )
})

# ---- caps ---------------------------------------------------------------------

test_that("max_answers applies to the kinds that have a cap, and is a count", {
  expect_error(spec_with(a_single(max_answers = 1L)), class = "lssdoc_bad_spec")

  multiple <- function(...) {
    utils::modifyList(
      list(code = "Q1", kind = "multiple", text = "Q ?",
           options = list(list(code = "1", text = "A"),
                          list(code = "2", text = "B"),
                          list(code = "3", text = "C"))),
      list(...))
  }
  expect_error(spec_with(multiple(max_answers = 0L)), class = "lssdoc_bad_spec")
  expect_error(spec_with(multiple(max_answers = "deux")),
               class = "lssdoc_bad_spec")

  # a ranking may rank them all, and no more than all
  ranking <- list(code = "Q1", kind = "ranking", text = "Classez",
                  options = list(list(code = "1", text = "A"),
                                 list(code = "2", text = "B")),
                  max_answers = 3L)
  expect_error(spec_with(ranking), class = "lssdoc_bad_spec")
})

# ---- the flags ---------------------------------------------------------------

# The smallest specification carrying one flag at `value` (`NULL`: the flag
# left out), and the flag as the normalized specification holds it. A flag
# of an option sits on the last item of the list: item 2 of a single choice
# for `other`, item 3 of a multiple choice for `exclusive`.
flag_spec <- function(flag, value) {
  set <- function(x) {
    x[[flag]] <- value
    x
  }
  q <- switch(
    flag,
    mandatory = ,
    encrypted = set(a_text()),
    other = a_single(options = list(list(code = "1", text = "Oui"),
                                    set(list(text = "Autre")))),
    exclusive = list(code = "Q1", kind = "multiple", text = "Lesquels ?",
                     options = list(list(code = "A", text = "Alpha"),
                                    list(code = "B", text = "Beta"),
                                    set(list(code = "C", text = "Aucun")))))
  q <- spec_with(q)$groups[[1L]]$questions[[1L]]
  if (flag %in% c("other", "exclusive")) {
    q$options[[length(q$options)]][[flag]]
  } else {
    q[[flag]]
  }
}

test_that("the four flags take TRUE or FALSE, and their default when missing", {
  for (flag in c("mandatory", "encrypted", "other", "exclusive")) {
    expect_identical(flag_spec(flag, TRUE), TRUE, info = flag)
    expect_identical(flag_spec(flag, FALSE), FALSE, info = flag)
    expect_identical(flag_spec(flag, NULL), lss_spec_defaults[[flag]],
                     info = flag)
  }
})

test_that("a flag that is not TRUE or FALSE is refused, naming the field", {
  # never read as FALSE: a mandatory question would turn optional, and an
  # "other" option into a plain one, without a word
  where <- c(mandatory = "", encrypted = "",
             other = " of item 2 in options",
             exclusive = " of item 3 in options")
  for (flag in names(where)) {
    for (value in list("yes", 1, NA, c(TRUE, TRUE))) {
      info <- paste(flag, deparse(value))
      err <- expect_error(flag_spec(flag, value), class = "lssdoc_bad_spec")
      expect_match(conditionMessage(err),
                   paste0(flag, where[[flag]], " must be TRUE or FALSE."),
                   fixed = TRUE, info = info)
      expect_identical(err$spec_field, flag, info = info)
      expect_identical(err$spec_code, "Q1", info = info)
    }
  }
})

# ---- the storage flag --------------------------------------------------------

test_that("encrypted takes TRUE or FALSE, and is FALSE by default", {
  first <- function(spec) spec$groups[[1L]]$questions[[1L]]
  expect_identical(lss_spec_defaults$encrypted, FALSE)
  expect_identical(first(spec_with(a_text()))$encrypted, FALSE)
  expect_identical(first(spec_with(a_single(encrypted = TRUE)))$encrypted, TRUE)
  expect_identical(first(spec_with(a_single(encrypted = FALSE)))$encrypted,
                   FALSE)
  # a text display may say FALSE, which is what it holds anyway
  display <- list(code = "Q1", kind = "display", text = "Merci.")
  expect_identical(first(spec_with(display))$encrypted, FALSE)
  expect_identical(first(spec_with(c(display, encrypted = FALSE)))$encrypted,
                   FALSE)
})

test_that("any other value of encrypted is refused, naming the field", {
  bad <- list(NA, "yes", "Y", 1, 0L, c(TRUE, FALSE), logical(0), list(TRUE))
  for (value in bad) {
    err <- expect_error(spec_with(a_text(encrypted = value)),
                        class = "lssdoc_bad_spec")
    msg <- conditionMessage(err)
    expect_match(msg, "encrypted must be TRUE or FALSE", fixed = TRUE,
                 info = deparse(value))
    expect_match(msg, "Q1", fixed = TRUE, info = deparse(value))
    expect_identical(err$spec_field, "encrypted")
    expect_identical(err$spec_code, "Q1")
  }
})

test_that("encrypted cannot be TRUE on a kind that stores no answer", {
  display <- list(code = "Q1", kind = "display", text = "Merci.",
                  encrypted = TRUE)
  err <- expect_error(spec_with(display), class = "lssdoc_bad_spec")
  expect_match(conditionMessage(err), "\"display\" questions store no answer",
               fixed = TRUE)
  expect_match(conditionMessage(err), "encrypted must be FALSE", fixed = TRUE)
  expect_identical(err$spec_field, "encrypted")
  # every kind that collects a response takes TRUE
  for (kind in kinds_where("collects_response")) {
    q <- lss_example_spec(kinds = kind)$groups[[1L]]$questions[[1L]]
    q$encrypted <- TRUE
    expect_true(spec_with(q)$groups[[1L]]$questions[[1L]]$encrypted,
                info = kind)
  }
})

# ---- relevance ----------------------------------------------------------------

test_that("count() needs a multiple choice and = needs a single answer", {
  expect_error(
    lss_spec(title = "T", groups = one_group(list(
      a_single("Q1"),
      a_text("Q2", relevance = "count(Q1) >= 2")))),
    class = "lssdoc_bad_spec"
  )
})

test_that("a filter on the other option needs the target to have one", {
  expect_error(
    lss_spec(title = "T", groups = one_group(list(
      a_single("Q1"),
      a_text("Q2", relevance = "Q1 = autre")))),
    class = "lssdoc_bad_spec"
  )
})

# Another answer than one code (`!=`), and the box of one option of a
# multiple choice, ticked or not (`Q[o] = Y`, `Q[o] != Y`). Q4 carries the
# filter; Q1 is a single choice, Q2 a multiple choice, both with an other
# option unless `other = FALSE`, and Q3 a text.
filter_spec <- function(relevance, other = TRUE) {
  autre <- if (other) list(list(text = "Autre", other = TRUE))
  lss_spec(title = "T", groups = one_group(list(
    a_single("Q1", options = c(list(list(code = "1", text = "Oui"),
                                    list(code = "2", text = "Non")), autre)),
    list(code = "Q2", kind = "multiple", text = "Lesquels ?",
         options = c(list(list(code = "A", text = "Alpha"),
                          list(code = "B", text = "Beta")), autre)),
    a_text("Q3"),
    a_text("Q4", relevance = relevance))))
}

test_that("!= and the box of a multiple choice are accepted", {
  for (rel in c("Q1 != 1", "Q1 != autre", "Q1!=2", "Q2[A] = Y",
                "Q2[B] != Y", "Q2[A]=Y")) {
    spec <- filter_spec(rel)
    expect_s3_class(spec, "lss_spec")
    expect_identical(spec$groups[[1L]]$questions[[4L]]$relevance, rel,
                     info = rel)
  }
})

test_that("!= and a box are checked like = and count()", {
  # the message, its line breaks undone: a refusal is a spec error
  why <- function(rel, ...) {
    tryCatch({
      filter_spec(rel, ...)
      NA_character_
    }, lssdoc_bad_spec = function(e) conv_flat(conditionMessage(e)))
  }
  refused <- c(
    # a question that is not defined earlier
    "Q9 != 1" = "not defined earlier",
    "Q9[A] = Y" = "not defined earlier",
    "Q4[A] = Y" = "not defined earlier",
    # a question of the wrong kind: != on a multiple choice, which has no
    # brackets, or on a text; a box of a single choice or of a text
    "Q2 != A" = "For a multiple-choice target, use count() or a box",
    "Q3 != 1" = "requires a single-valued question",
    "Q1[1] = Y" = "requires a",
    "Q3[1] != Y" = "requires a",
    # an option the question does not have, the other option, which is
    # not a box, and a value that is not one of the question's codes
    "Q2[C] = Y" = "that option code does not exist",
    "Q2[autre] = Y" = "not a box",
    "Q1 != 9" = "Q1 != 9",
    # a box takes the value Y, ticked or not, and nothing else
    "Q2[A] = N" = "takes the value",
    "Q2[A] != 1" = "takes the value",
    "Q2[A] = y" = "takes the value"
  )
  for (rel in names(refused)) {
    expect_match(why(rel), refused[[rel]], fixed = TRUE, info = rel)
  }
  # the other option of != as of =, only on a question that has one
  expect_match(why("Q1 != autre", other = FALSE), "has no other option",
               fixed = TRUE)

  # anything else is no filter at all, and the message lists the forms
  for (rel in c("Q2[A] == Y", "Q2 [A] = Y", "Q2[] = Y", "Q1 <> 1",
                "Q1 =! 1", "Q2[A]")) {
    expect_match(why(rel), "Unrecognized", fixed = TRUE, info = rel)
  }
  expect_match(why("Q1 <> 1"),
               "code != 1, code in [1, 2, autre], count(code) >= 2",
               fixed = TRUE)
  expect_match(why("Q1 <> 1"), "code[1] = Y or code[1] != Y", fixed = TRUE)
})

# ---- the kinds table's own constructor ----------------------------------------

test_that("kind_def refuses a row the kinds table could not carry", {
  # `lss_kinds` is built by this constructor at package build time, so its
  # guard never runs at use time: it is the rule an added kind is held to,
  # and it is tested here rather than left to the next person to add one.
  row <- kind_def("demo", "L", "listradio", "Demo", "choice",
                  options = "required", rows = "forbidden", min_options = 2L,
                  answers_from = "options", relevance_role = "scalar")
  expect_identical(row$kind, "demo")
  expect_identical(row$min_options, 2L)
  expect_identical(row$other_allowed, FALSE)

  # a type letter is one character
  expect_error(kind_def("demo", "LL", "listradio", "Demo"))
  # the two-valued fields take their two values
  expect_error(kind_def("demo", "L", "listradio", "Demo", options = "maybe"))
  # a field the kind does not use is forbidden, never "ignored"
  expect_error(kind_def("demo", "L", "listradio", "Demo", columns = "ignored"))
  # `options = "required"` and `min_options` are one rule, not two
  expect_error(kind_def("demo", "L", "listradio", "Demo", options = "required"))
  expect_error(kind_def("demo", "L", "listradio", "Demo", min_options = 2L))
  expect_error(kind_def("demo", "L", "listradio", "Demo",
                        relevance_role = "vector"))
  expect_error(kind_def("demo", "L", "listradio", "Demo",
                        max_answers_rule = "above_n"))
})

# ---- arrays of texts and of numbers, equations --------------------------------

a_grid <- function(kind = "arraytext", ...) {
  q <- list(code = "Q1", kind = kind, text = "Montants ?",
            rows = list(list(code = "a", text = "Loyer"),
                        list(code = "b", text = "Repas")),
            columns = list(list(code = "1", text = "Montant")))
  # field by field: `modifyList()` would merge two item lists
  extra <- list(...)
  for (nm in names(extra)) q[[nm]] <- extra[[nm]]
  q
}

test_that("an array of texts or of numbers needs rows and columns", {
  for (kind in c("arraytext", "arraynumeric")) {
    expect_s3_class(spec_with(a_grid(kind)), "lss_spec")
    q <- a_grid(kind)
    q$columns <- NULL
    err <- expect_error(spec_with(q), class = "lssdoc_bad_spec")
    expect_identical(err$spec_field, "rows", info = kind)
    q <- a_grid(kind)
    q$rows <- NULL
    expect_error(spec_with(q), class = "lssdoc_bad_spec")
    q <- a_grid(kind, options = list(list(code = "1", text = "Oui")))
    err <- expect_error(spec_with(q), class = "lssdoc_bad_spec")
    expect_identical(err$spec_field, "options", info = kind)
  }
})

test_that("rows and columns of an array of texts take subquestion codes", {
  long <- strrep("x", 20L)
  # both lists are subquestions: 20 characters, where array columns take 5
  ok <- a_grid(columns = list(list(code = long, text = "Montant")),
               rows = list(list(code = long, text = "Loyer")))
  expect_s3_class(spec_with(ok), "lss_spec")
  err <- expect_error(
    spec_with(a_grid(columns = list(list(code = paste0(long, "y"),
                                         text = "Montant")))),
    class = "lssdoc_bad_spec")
  expect_identical(err$spec_field, "columns")
  expect_match(conditionMessage(err), "subquestions, in 20", fixed = TRUE)
  expect_error(
    spec_with(a_grid(kind = "arraynumeric",
                     columns = list(list(code = "a-b", text = "x")))),
    class = "lssdoc_bad_spec")
  # unique within the rows, and within the columns
  twice <- list(list(code = "a", text = "A"), list(code = "a", text = "B"))
  err <- expect_error(spec_with(a_grid(rows = twice)), class = "lssdoc_bad_spec")
  expect_identical(err$spec_field, "rows")
  err <- expect_error(spec_with(a_grid(columns = twice)),
                      class = "lssdoc_bad_spec")
  expect_identical(err$spec_field, "columns")
  # a row and a column may share a code: LimeSurvey keeps the codes of a
  # question unique per scale
  shared <- a_grid(columns = list(list(code = "a", text = "A")))
  expect_s3_class(spec_with(shared), "lss_spec")
})

test_that("an array of texts or of numbers is no filter target", {
  for (kind in c("arraytext", "arraynumeric")) {
    later <- a_text("Q2", relevance = "Q1 = 1")
    expect_error(
      lss_spec(title = "T", groups = one_group(list(a_grid(kind), later))),
      class = "lssdoc_bad_spec")
  }
})

test_that("an equation carries a text only, and is never mandatory", {
  eq <- list(code = "Q1", kind = "equation", text = "{1 + 1}")
  expect_s3_class(spec_with(eq), "lss_spec")
  for (field in c("options", "rows", "columns")) {
    q <- eq
    q[[field]] <- list(list(code = "1", text = "Oui"))
    err <- expect_error(spec_with(q), class = "lssdoc_bad_spec")
    expect_identical(err$spec_field, field)
  }
  err <- expect_error(spec_with(c(eq, mandatory = TRUE)),
                      class = "lssdoc_bad_spec")
  expect_identical(err$spec_field, "mandatory")
  expect_match(conditionMessage(err), "never enforces mandatory",
               fixed = TRUE)
  # encrypted is offered: the computed value is stored like any answer
  spec <- spec_with(c(eq, encrypted = TRUE))
  expect_true(spec$groups[[1L]]$questions[[1L]]$encrypted)
  # and it is no filter target
  later <- a_text("Q2", relevance = "Q1 = 1")
  expect_error(lss_spec(title = "T", groups = one_group(list(eq, later))),
               class = "lssdoc_bad_spec")
})

test_that("print() counts the questions asked, as the documents number them", {
  spec <- lss_spec(title = "T", groups = one_group(list(
    a_grid(), a_text("Q2"),
    list(code = "Q3", kind = "equation", text = "{1}"),
    list(code = "Q4", kind = "display", text = "Merci."))))
  out <- paste(cli::cli_fmt(print(spec)), collapse = " ")
  expect_match(out, "2 questions", fixed = TRUE)
})

test_that("an equation takes its expression from the text or the attribute", {
  by_attr <- list(code = "Q1", kind = "equation", text = "",
                  attributes = list(equation = "{1 + 1}"))
  expect_s3_class(spec_with(by_attr), "lss_spec")
  for (eq in list("", "  ")) {
    q <- by_attr
    q$attributes$equation <- eq
    err <- expect_error(spec_with(q), class = "lssdoc_bad_spec")
    expect_identical(err$spec_field, "text")
    expect_match(conditionMessage(err), "equation attribute", fixed = TRUE)
  }
  # any other kind still needs its text
  expect_error(spec_with(a_text(text = "", attributes = list(equation = "x"))),
               class = "lssdoc_bad_spec")
})
