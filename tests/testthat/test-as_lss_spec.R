# as_lss_spec(): read a real LimeSurvey export back into an authoring spec.
#
# The contract has two halves and both are tested here:
#
# * the ROUND TRIP -- `write_lss()` then `read_lss()` then `as_lss_spec()`
#   describes the same survey as the specification it started from. The
#   comparison runs on `canonical_spec()`, never on the raw objects: the
#   contract carries a survey, not an R field order.
# * the REFUSAL -- everything a `.lss` can hold and an `lss_spec` cannot is
#   listed, once, with the question it belongs to. Strict mode aborts with the
#   whole list; permissive mode drops the same list and warns.

conv_spec <- function(spec, languages = NULL) {
  file <- tempfile(fileext = ".lss")
  suppressMessages(write_lss(spec, file))
  read_lss(file)
}

# The LimeSurvey 7 re-export adds attributes of its own (`max_subquestions` on
# a ranking). They are not a conversion defect: they are what LimeSurvey wrote
# into the file, and the converter passes them through as it must. Comparing a
# re-export with our own emission therefore compares the surveys, not the
# additions.
drop_attrs <- function(canon, drop) {
  canon$groups <- lapply(canon$groups, function(g) {
    g$questions <- lapply(g$questions, function(q) {
      if (!is.null(q$attributes)) {
        q$attributes <- q$attributes[setdiff(names(q$attributes), drop)]
        if (!length(q$attributes)) q$attributes <- NULL
      }
      q
    })
    g
  })
  canon
}

dev_file <- function(name) {
  testthat::test_path("..", "..", "dev", "validation", name)
}

# ---- (a) round trips ---------------------------------------------------------

test_that("a monolingual specification survives write -> read -> convert", {
  spec <- lss_example_spec(lang = "fr")
  lss <- conv_spec(spec)
  expect_warning(back <- as_lss_spec(lss), class = "lssdoc_lossy_conversion")
  expect_s3_class(back, "lss_spec")
  expect_identical(canonical_spec(back), canonical_spec(spec))
})

test_that("a bilingual specification survives write -> read -> convert", {
  spec <- lss_example_spec(languages = c("fr", "en"))
  lss <- conv_spec(spec)
  expect_warning(back <- as_lss_spec(lss), class = "lssdoc_lossy_conversion")
  expect_identical(back$languages, c("fr", "en"))
  expect_identical(canonical_spec(back), canonical_spec(spec))
})

test_that("the round trip is a fixed point: converting twice changes nothing", {
  spec <- lss_example_spec(languages = c("fr", "en"))
  once <- suppressWarnings(as_lss_spec(conv_spec(spec)))
  twice <- suppressWarnings(as_lss_spec(conv_spec(once)))
  expect_identical(canonical_spec(twice), canonical_spec(once))
})

test_that("the only warning of a clean round trip is the HTML flattening", {
  # `write_lss()` wraps the welcome and end texts in <p> blocks, so reading
  # them back is a real (and reported) loss of structure; nothing else is.
  spec <- lss_example_spec(lang = "fr")
  res <- lss_convert_spec(conv_spec(spec))
  expect_identical(nrow(res$unconvertible), 0L)
  expect_setequal(res$html, c("survey welcome text", "survey end text"))
  expect_identical(res$filled, character(0))
  expect_identical(res$notes, character(0))
})

# ---- (b) the LimeSurvey 7 re-export -----------------------------------------

test_that("the LimeSurvey 7 re-export converts strictly and matches our own file", {
  # Reads a file from dev/, which no source tarball carries: on CRAN this
  # block can only skip anyway. Saying so up front keeps the local and
  # CRAN timings comparable.
  skip_on_cran()
  ls7 <- dev_file("limesurvey_survey_100001.lss")
  ours <- dev_file("lssdoc_0.2.0_validation.lss")
  skip_if_not(file.exists(ls7), "LimeSurvey 7 re-export not available")
  skip_if_not(file.exists(ours), "0.2.0 validation file not generated")

  expect_warning(spec7 <- as_lss_spec(read_lss(ls7)),
                 class = "lssdoc_lossy_conversion")
  expect_s3_class(spec7, "lss_spec")

  codes <- unlist(lapply(spec7$groups, function(g) {
    vapply(g$questions, `[[`, character(1), "code")
  }))
  kinds <- unlist(lapply(spec7$groups, function(g) {
    vapply(g$questions, `[[`, character(1), "kind")
  }))
  expect_length(codes, 21L)
  # the file predates the arrays of texts and numbers and the equation
  expect_setequal(kinds, setdiff(lss_kinds$kind,
                                 c("arraytext", "arraynumeric", "equation")))

  # every relevance form write_lss() emits comes back in the spec syntax
  relevance <- unlist(lapply(spec7$groups, function(g) {
    stats::setNames(lapply(g$questions, function(q) q$relevance),
                    vapply(g$questions, `[[`, character(1), "code"))
  }))
  expect_identical(relevance[["Q04MultiOtherExcl"]], "Q01SingleOther = 1")
  expect_identical(relevance[["Q07Array"]], "Q02DropdownOther in [1, autre]")
  expect_identical(relevance[["Q14Text"]], "count(Q04MultiOtherExcl) >= 2")
  expect_identical(relevance[["Q20FivePoint"]], "Q06YesNo = Y")

  expect_length(spec7$quotas, 1L)
  expect_identical(spec7$quotas[[1L]]$question, "Q01SingleOther")
  expect_identical(spec7$quotas[[1L]]$code, "2")

  # up to the ids, and up to the attribute LimeSurvey 7 added on re-export,
  # the two files describe the same survey
  spec_ours <- suppressWarnings(as_lss_spec(read_lss(ours)))
  expect_identical(drop_attrs(canonical_spec(spec7), "max_subquestions"),
                   canonical_spec(spec_ours))
})

# ---- (c) the corpus bench ----------------------------------------------------

bench_one <- function(path) {
  lss <- suppressWarnings(lss_cached(path))
  items <- lss_unconvertible(lss)
  strict <- tryCatch({
    suppressWarnings(as_lss_spec(lss, strict = TRUE))
    "converted"
  }, lssdoc_unconvertible = function(e) "refused")
  spec <- suppressWarnings(as_lss_spec(lss, strict = FALSE))
  file <- tempfile(fileext = ".lss")
  suppressMessages(write_lss(spec, file))
  list(items = items, strict = strict, spec = spec,
       reread = suppressWarnings(read_lss(file)))
}

test_that("bench: demo_survey.lss refuses its deferred types and its quotas", {
  # A corpus bench on the 367 KB demo: convert it twice, write the
  # result out and read it back. It belongs to the local and CI runs;
  # the audit_demo bench below covers the same contract on a small file.
  skip_on_cran()
  b <- bench_one(system.file("extdata", "demo_survey.lss", package = "lssdoc"))
  expect_identical(b$strict, "refused")
  expect_gt(nrow(b$items), 0L)
  expect_named(b$items, c("code", "item", "reason"))
  # the two LimeSurvey types lssdoc does not author yet
  expect_setequal(b$items$code[b$items$item == "type"],
                  c("trustinstitutions", "eservices"))
  # the arrays of numbers and of texts convert, and so does the equation,
  # which keeps its expression in the `equation` attribute and has no text
  codes <- unlist(lapply(b$spec$groups, function(g) {
    vapply(g$questions, `[[`, character(1), "code")
  }))
  expect_true(all(c("adaptability", "mediaquality", "imc") %in% codes))
  expect_false("imc" %in% b$items$code)
  # the gender quota now converts (a fixed scale has codes like any other);
  # only the quota built on two questions is left
  expect_identical(sum(b$items$item == "quota"), 1L)
  expect_match(b$items$reason[b$items$item == "quota"], "combines 2 question")
  expect_length(b$spec$quotas, 1L)
  expect_identical(b$spec$quotas[[1L]]$code, "M")
  expect_s3_class(b$spec, "lss_spec")
  expect_identical(b$spec$languages[[1L]], "fr")
  expect_true(nrow(b$reread$questions) > 0L)
})

test_that("bench: demo_survey.lss is refused with one error listing every item", {
  lss <- suppressWarnings(
    demo_lss())
  items <- lss_unconvertible(lss)
  err <- expect_error(as_lss_spec(lss), class = "lssdoc_unconvertible")
  expect_identical(err$items, items)
  msg <- conditionMessage(err)
  for (code in unique(items$code)) expect_match(msg, code, fixed = TRUE)
})

test_that("what a survey carries outside the spec model is reported once", {
  lss <- suppressWarnings(
    demo_lss())
  res <- lss_convert_spec(lss)
  # one note, not one per field: the point is that the author knows
  expect_length(grep("^survey setting", res$notes), 1L)
  expect_match(paste(res$notes, collapse = " "), "write_lss", fixed = TRUE)
  # a file lssdoc emitted itself carries nothing outside the model
  own <- lss_convert_spec(conv_spec(lss_example_spec(lang = "fr")))
  expect_identical(own$notes, character(0))
})

test_that("the internal title of a survey (code) is a setting outside the spec", {
  spec <- lss_example_spec(lang = "fr")
  file <- tempfile(fileext = ".lss")
  on.exit(unlink(file), add = TRUE)
  suppressMessages(write_lss(spec, file, settings = list(code = "INT-01")))
  lss <- read_lss(file)
  res <- lss_convert_spec(lss)
  note <- grep("^survey setting", res$notes, value = TRUE)
  expect_length(note, 1L)
  expect_match(note, "code", fixed = TRUE)
  # Empty, or absent from the row as LimeSurvey 7.14.0 exports a NULL code:
  # nothing to report.
  for (v in c("", NA_character_)) {
    lss$surveys$code <- v
    expect_identical(lss_convert_spec(lss)$notes, character(0), info = v)
  }
})

test_that("bench: audit_demo.lss keeps only what the spec can express", {
  b <- bench_one(system.file("extdata", "audit_demo.lss", package = "lssdoc"))
  expect_identical(b$strict, "refused")
  refusals <- paste(trimws(b$items$code), b$items$item)
  expect_true("age relevance" %in% refusals)   # a filter on a later question
  expect_true("age code" %in% refusals)        # a duplicate variable name
  expect_true("comment code" %in% refusals)    # a code with a trailing space
  expect_true("satisf shape" %in% refusals)    # a single choice with no option
  expect_true("group 2 title" %in% refusals)   # a group with no title
  # what survives is a valid, writable, re-readable specification
  expect_s3_class(b$spec, "lss_spec")
  expect_length(b$spec$groups, 1L)
  expect_identical(b$spec$languages, c("en", "fr"))
  expect_true(nrow(b$reread$questions) >= 1L)
})

test_that("bench: the bilingual validation file converts whole", {
  # Reads a file from dev/, which no source tarball carries: on CRAN this
  # block can only skip anyway. Saying so up front keeps the local and
  # CRAN timings comparable.
  skip_on_cran()
  path <- dev_file("lssdoc_0.3.0_bilingual.lss")
  skip_if_not(file.exists(path), "bilingual validation file not generated")
  b <- bench_one(path)
  expect_identical(b$strict, "converted")
  expect_identical(nrow(b$items), 0L)
  expect_identical(b$spec$languages, c("fr", "en"))
  # The file holds the French of the example as 0.3.0 wrote it: without
  # accents, with straight apostrophes and plain spaces.
  as_030 <- function(s) {
    s <- gsub("\u00A0", " ", s, fixed = TRUE)
    s <- gsub("\u2019", "'", s, fixed = TRUE)
    chartr("\u00E0\u00E7\u00E8\u00E9\u00EA\u00F4", "aceeeo", s)
  }
  # It holds the kinds 0.3.0 had: the example leaves out the three added
  # since.
  kinds_030 <- setdiff(lss_kinds$kind,
                       c("arraytext", "arraynumeric", "equation"))
  example <- rapply(lss_example_spec(kinds = kinds_030,
                                     languages = c("fr", "en")),
                    as_030, classes = "character", how = "replace")
  expect_identical(canonical_spec(b$spec), canonical_spec(example))
})

# ---- (d) strict mode lists every item at once --------------------------------

fake_lss <- function(questions, question_l10ns, ...,
                     languages = "fr", answers = NULL, answer_l10ns = NULL) {
  out <- list(
    file = "<synthetic>", db_version = LSS_DBVERSION, doc_type = "Survey",
    languages = languages, base_language = languages[[1L]],
    surveys = data.frame(sid = "1", language = languages[[1L]],
                         stringsAsFactors = FALSE),
    survey_language_settings = data.frame(
      surveyls_language = languages, surveyls_title = "Synthetic survey",
      surveyls_welcometext = "", surveyls_endtext = "",
      stringsAsFactors = FALSE),
    groups = data.frame(gid = "1", sid = "1", group_order = "1",
                        stringsAsFactors = FALSE),
    group_l10ns = data.frame(gid = "1", group_name = "G", description = "",
                             language = languages, stringsAsFactors = FALSE),
    questions = questions, question_l10ns = question_l10ns,
    subquestions = NULL, answers = answers, answer_l10ns = answer_l10ns,
    question_attributes = NULL, conditions = NULL, quotas = NULL,
    quota_members = NULL, quota_languagesettings = NULL)
  # `...` REPLACES a section rather than shadowing it, so a test can hand in
  # its own `groups` or `subquestions` and still get a well-formed object
  extra <- list(...)
  for (nm in names(extra)) out[[nm]] <- extra[[nm]]
  structure(out, class = "lss")
}

# One single-choice question with two coded answers: the smallest survey that
# has a row in every structural section the sweep below reads.
one_choice <- function(..., grelevance = "1", assessment_value = c("0", "0")) {
  questions <- data.frame(
    qid = "1", parent_qid = "0", sid = "1", gid = "1", type = "L",
    title = "q1", preg = "", other = "N", mandatory = "N", encrypted = "N",
    question_order = "1", scale_id = "0", relevance = "1", modulename = "",
    same_default = "0", same_script = "0",
    question_theme_name = "listradio", stringsAsFactors = FALSE)
  l10ns <- data.frame(id = "1", qid = "1", question = "Oui ou non ?",
                      help = "", language = "fr", script = "",
                      stringsAsFactors = FALSE)
  answers <- data.frame(
    aid = c("1", "2"), qid = "1", code = c("1", "2"),
    sortorder = c("0", "1"), assessment_value = assessment_value,
    scale_id = "0", stringsAsFactors = FALSE)
  answer_l10ns <- data.frame(
    id = c("1", "2"), aid = c("1", "2"), answer = c("Oui", "Non"),
    language = "fr", stringsAsFactors = FALSE)
  groups <- data.frame(gid = "1", sid = "1", group_order = "1",
                       grelevance = grelevance, randomization_group = "",
                       stringsAsFactors = FALSE)
  fake_lss(questions, l10ns, answers = answers, answer_l10ns = answer_l10ns,
           groups = groups, ...)
}

two_bad_questions <- function() {
  questions <- data.frame(
    qid = c("1", "2", "3"), parent_qid = "0", sid = "1", gid = "1",
    type = c("N", "1", "S"), title = c("ok", "dual", "hand"),
    other = "N", mandatory = "N", question_order = c("1", "2", "3"),
    scale_id = "0", relevance = c("1", "1", "ok.NAOK >= 18"),
    question_theme_name = c("numerical", "arrays/dualscale", "shortfreetext"),
    stringsAsFactors = FALSE)
  l10ns <- data.frame(
    id = as.character(1:3), qid = c("1", "2", "3"),
    question = c("Age?", "Dual scale", "Comment"), help = "",
    language = "fr", script = "", stringsAsFactors = FALSE)
  fake_lss(questions, l10ns)
}

test_that("strict refuses once and names every unconvertible item", {
  lss <- two_bad_questions()
  items <- lss_unconvertible(lss)
  expect_identical(nrow(items), 2L)
  expect_identical(items$code, c("dual", "hand"))
  expect_identical(items$item, c("type", "relevance"))

  err <- expect_error(as_lss_spec(lss), class = "lssdoc_unconvertible")
  msg <- conditionMessage(err)
  expect_match(msg, "dual", fixed = TRUE)
  expect_match(msg, "hand", fixed = TRUE)
  expect_identical(err$items, items)
})

test_that("permissive mode drops the same items with one warning", {
  lss <- two_bad_questions()
  expect_warning(spec <- as_lss_spec(lss, strict = FALSE),
                 class = "lssdoc_lossy_conversion")
  expect_s3_class(spec, "lss_spec")
  expect_length(spec$groups[[1L]]$questions, 1L)
  expect_identical(spec$groups[[1L]]$questions[[1L]]$code, "ok")
  w <- tryCatch(as_lss_spec(lss, strict = FALSE),
                lssdoc_lossy_conversion = function(w) w)
  expect_identical(w$items, lss_unconvertible(lss))
  expect_match(conditionMessage(w), "dual", fixed = TRUE)
  expect_match(conditionMessage(w), "hand", fixed = TRUE)
})

test_that("a survey with nothing convertible left is refused in both modes", {
  questions <- data.frame(
    qid = "1", parent_qid = "0", sid = "1", gid = "1", type = "|",
    title = "eq", other = "N", mandatory = "N", question_order = "1",
    scale_id = "0", relevance = "1", question_theme_name = "file_upload",
    stringsAsFactors = FALSE)
  l10ns <- data.frame(id = "1", qid = "1", question = "E", help = "",
                      language = "fr", script = "", stringsAsFactors = FALSE)
  lss <- fake_lss(questions, l10ns)
  expect_error(as_lss_spec(lss, strict = FALSE), class = "lssdoc_unconvertible")
  expect_error(as_lss_spec(lss, strict = TRUE), class = "lssdoc_unconvertible")
})

test_that("the input and the flag are validated", {
  expect_error(as_lss_spec(list()), class = "lssdoc_bad_lss")
  expect_error(as_lss_spec(two_bad_questions(), strict = NA),
               class = "lssdoc_bad_input")
  empty <- structure(list(groups = NULL, questions = NULL), class = "lss")
  expect_error(as_lss_spec(empty), class = "lssdoc_bad_lss")
})

# ---- (e) missing translations and HTML --------------------------------------

test_that("a missing translation is filled from the base language and reported", {
  questions <- data.frame(
    qid = "1", parent_qid = "0", sid = "1", gid = "1", type = "S",
    title = "q1", other = "N", mandatory = "N", question_order = "1",
    scale_id = "0", relevance = "1", question_theme_name = "shortfreetext",
    stringsAsFactors = FALSE)
  l10ns <- data.frame(
    id = c("1", "2"), qid = "1", question = c("Comment?", ""), help = "",
    language = c("fr", "en"), script = "", stringsAsFactors = FALSE)
  lss <- fake_lss(questions, l10ns, languages = c("fr", "en"))
  res <- lss_convert_spec(lss)
  expect_identical(res$filled, "text of question q1 [en]")
  q <- res$spec$groups[[1L]]$questions[[1L]]
  expect_identical(q$text, list(fr = "Comment?", en = "Comment?"))
  expect_warning(as_lss_spec(lss), class = "lssdoc_lossy_conversion")
})

test_that("a base language missing where a translation exists is filled from it", {
  # a survey drafted in English and translated into its own base language
  # afterwards: the English help texts must not vanish because the French
  # ones are still empty
  questions <- data.frame(
    qid = "1", parent_qid = "0", sid = "1", gid = "1", type = "S",
    title = "q1", other = "N", mandatory = "N", question_order = "1",
    scale_id = "0", relevance = "1", question_theme_name = "shortfreetext",
    stringsAsFactors = FALSE)
  l10ns <- data.frame(
    id = c("1", "2"), qid = "1", question = c("Comment?", "How?"),
    help = c("", "Write freely"), language = c("fr", "en"), script = "",
    stringsAsFactors = FALSE)
  res <- lss_convert_spec(fake_lss(questions, l10ns, languages = c("fr", "en")))
  expect_identical(nrow(res$unconvertible), 0L)
  # the direction is part of the report: filled INTO fr, FROM en
  expect_identical(res$filled, "help of question q1 [fr, from en]")
  q <- res$spec$groups[[1L]]$questions[[1L]]
  expect_identical(q$help, list(fr = "Write freely", en = "Write freely"))

  # a field blank in every language really is absent, and says nothing
  l10ns$help <- c("", "")
  res <- lss_convert_spec(fake_lss(questions, l10ns, languages = c("fr", "en")))
  expect_identical(res$filled, character(0))
  expect_null(res$spec$groups[[1L]]$questions[[1L]]$help)
})

test_that("HTML is flattened to plain text and the field is named", {
  questions <- data.frame(
    qid = "1", parent_qid = "0", sid = "1", gid = "1", type = "S",
    title = "q1", other = "N", mandatory = "N", question_order = "1",
    scale_id = "0", relevance = "1", question_theme_name = "shortfreetext",
    stringsAsFactors = FALSE)
  l10ns <- data.frame(
    id = "1", qid = "1",
    question = "<p>First <b>line</b></p><p>Second line</p>", help = "",
    language = "fr", script = "", stringsAsFactors = FALSE)
  res <- lss_convert_spec(fake_lss(questions, l10ns))
  expect_identical(res$html, "text of question q1")
  expect_identical(res$spec$groups[[1L]]$questions[[1L]]$text,
                   list(fr = "First line\nSecond line"))
  w <- tryCatch(as_lss_spec(fake_lss(questions, l10ns)),
                lssdoc_lossy_conversion = function(w) w)
  expect_match(conditionMessage(w), "text of question q1", fixed = TRUE)
})

test_that("a text with no markup is kept character for character", {
  expect_false(conv_has_markup("Salaire net (en CHF) ?"))
  expect_true(conv_has_markup("<p>x</p>"))
  expect_true(conv_has_markup("R&amp;D"))
  st <- conv_state()
  expect_identical(conv_plain(st, "a  double  space", "f"), "a  double  space")
  expect_identical(st$html, character(0))
})

# ---- (e2) the structural columns the spec model does not carry ---------------

test_that("a structural column the spec cannot carry is never lost in silence", {
  lss <- one_choice(grelevance = "age.NAOK > 18",
                    assessment_value = c("5", "0"))
  res <- lss_convert_spec(lss)
  # a group display equation decides what the respondent meets: a refusal,
  # exactly like a foreign question-level equation
  expect_true("groups.grelevance" %in% res$unconvertible$item)
  expect_match(
    res$unconvertible$reason[res$unconvertible$item == "groups.grelevance"],
    "age.NAOK > 18", fixed = TRUE)
  expect_identical(res$unconvertible$code[res$unconvertible$item == "groups.grelevance"],
                   "group 1")
  # an assessment value changes nothing a respondent sees: a note
  expect_false("answers.assessment_value" %in% res$unconvertible$item)
  expect_match(paste(res$notes, collapse = " | "),
               "answers.assessment_value", fixed = TRUE)
  expect_error(as_lss_spec(lss), class = "lssdoc_unconvertible")
  # permissive mode says both halves out loud: the refusal and the note
  said <- character(0)
  withCallingHandlers(
    as_lss_spec(lss, strict = FALSE),
    lssdoc_lossy_conversion = function(cnd) {
      said <<- c(said, conditionMessage(cnd))
      invokeRestart("muffleWarning")
    })
  expect_match(paste(said, collapse = " "), "grelevance", fixed = TRUE)
  expect_match(paste(said, collapse = " "), "assessment_value", fixed = TRUE)
})

test_that("a blank structural cell is not stated, and not a deviation", {
  # real exports write `grelevance` as the empty string as often as "1", and
  # both mean "always shown": refusing it would refuse audit_demo.lss
  res <- lss_convert_spec(one_choice(grelevance = ""))
  expect_identical(nrow(res$unconvertible), 0L)
  expect_identical(res$notes, character(0))
  expect_identical(nrow(lss_convert_spec(one_choice())$unconvertible), 0L)
})

test_that("every refused structural column is a respondent-visible one", {
  refuse <- function(...) {
    res <- lss_convert_spec(one_choice(...))
    res$unconvertible$item
  }
  # per-question JavaScript and a validation regex
  l10ns <- data.frame(id = "1", qid = "1", question = "Oui ou non ?",
                      help = "", language = "fr",
                      script = "alert('hello')", stringsAsFactors = FALSE)
  expect_true("question_l10ns.script" %in% refuse(question_l10ns = l10ns))

  questions <- data.frame(
    qid = "1", parent_qid = "0", sid = "1", gid = "1", type = "L",
    title = "q1", preg = "/[0-9]+/", other = "N", mandatory = "N",
    encrypted = "Y", question_order = "1", scale_id = "0", relevance = "1",
    modulename = "", same_default = "0", same_script = "0",
    question_theme_name = "listradio", stringsAsFactors = FALSE)
  items <- refuse(questions = questions)
  expect_true("questions.preg" %in% items)
  # encrypted storage is a field of the specification, never a refusal
  expect_false("questions.encrypted" %in% items)

  # the sweep is declared once and read once: the emitter's constants and the
  # refusals are a subset of the columns it names
  expect_true(all(lss_structural_refusals %in%
                    unlist(lapply(lss_structural_constants, names))))
})

# ---- (e2b) the storage flag --------------------------------------------------

# A multiple choice whose answers are stored encrypted, as a real export holds
# one: "Y" on the question row, "N" on its subquestions, which is how
# LimeSurvey writes them.
encrypted_choice <- function(question = "Y", subquestions = c("N", "N")) {
  lss <- one_choice()
  lss$questions$type <- "M"
  lss$questions$question_theme_name <- "multiplechoice"
  lss$questions$encrypted <- question
  lss$answers <- NULL
  lss$answer_l10ns <- NULL
  lss$subquestions <- data.frame(
    qid = c("2", "3"), parent_qid = "1", sid = "1", gid = "1", type = "M",
    title = c("SQ1", "SQ2"), preg = "", other = "N", mandatory = "N",
    encrypted = subquestions, question_order = c("1", "2"), scale_id = "0",
    relevance = "1", modulename = "", same_default = "0", same_script = "0",
    question_theme_name = "", stringsAsFactors = FALSE)
  lss$question_l10ns <- rbind(lss$question_l10ns, data.frame(
    id = c("2", "3"), qid = c("2", "3"), question = c("Un", "Deux"),
    help = "", language = "fr", script = "", stringsAsFactors = FALSE))
  lss
}

flag_of <- function(spec) spec$groups[[1L]]$questions[[1L]]$encrypted

test_that("a question stored encrypted converts strictly, with its flag", {
  lss <- encrypted_choice()
  expect_identical(nrow(lss_unconvertible(lss)), 0L)
  res <- lss_convert_spec(lss)
  expect_identical(res$notes, character(0))
  expect_no_warning(spec <- as_lss_spec(lss, strict = TRUE))
  expect_identical(flag_of(spec), TRUE)
  expect_identical(spec$groups[[1L]]$questions[[1L]]$kind, "multiple")

  # "N", a blank cell and a file without the column all read FALSE
  expect_identical(flag_of(as_lss_spec(encrypted_choice("N"))), FALSE)
  expect_identical(flag_of(as_lss_spec(encrypted_choice(""))), FALSE)
  none <- encrypted_choice()
  none$questions$encrypted <- NULL
  expect_identical(flag_of(as_lss_spec(none)), FALSE)
})

test_that("the storage flag survives spec -> write -> read -> convert", {
  spec <- lss_spec(title = "T", languages = "fr", groups = list(list(
    title = "G", questions = list(
      list(code = "q1", kind = "multiple", text = "Lesquels ?",
           encrypted = TRUE, options = list("Un", "Deux")),
      list(code = "q2", kind = "yesno", text = "Oui ?", encrypted = TRUE),
      list(code = "q3", kind = "text", text = "Pourquoi ?"),
      list(code = "q4", kind = "display", text = "Merci.")))))
  lss <- conv_spec(spec)
  expect_identical(lss$questions$encrypted, c("Y", "Y", "N", "N"))
  expect_identical(unique(lss$subquestions$encrypted), "N")
  expect_no_warning(back <- as_lss_spec(lss))
  flags <- vapply(back$groups[[1L]]$questions, `[[`, logical(1), "encrypted")
  expect_identical(flags, c(TRUE, TRUE, FALSE, FALSE))
  expect_identical(canonical_spec(back), canonical_spec(spec))
})

test_that("a subquestion stored encrypted is a note, never a refusal", {
  # LimeSurvey reads the flag of the question, never the one of a
  # subquestion: a "Y" there changes nothing, and is said
  lss <- encrypted_choice(question = "N", subquestions = c("Y", "N"))
  res <- lss_convert_spec(lss)
  expect_identical(nrow(res$unconvertible), 0L)
  note <- grep("subquestions.encrypted", res$notes, fixed = TRUE, value = TRUE)
  expect_length(note, 1L)
  expect_match(note, "on SQ1;", fixed = TRUE)
  expect_warning(spec <- as_lss_spec(lss, strict = TRUE),
                 class = "lssdoc_lossy_conversion")
  expect_identical(flag_of(spec), FALSE)
  # the question keeps its own flag whatever its subquestions say
  both <- encrypted_choice(question = "Y", subquestions = c("Y", "Y"))
  expect_identical(flag_of(suppressWarnings(as_lss_spec(both))), TRUE)
})

test_that("a text display stored encrypted is a note, and the spec validates", {
  lss <- one_choice()
  lss$questions$type <- "X"
  lss$questions$question_theme_name <- "boilerplate"
  lss$questions$encrypted <- "Y"
  lss$answers <- NULL
  lss$answer_l10ns <- NULL
  res <- lss_convert_spec(lss)
  expect_identical(nrow(res$unconvertible), 0L)
  expect_identical(res$notes, paste0(
    "question q1: encrypted storage is dropped; ",
    "a text display stores no answer"))
  expect_warning(spec <- as_lss_spec(lss, strict = TRUE),
                 class = "lssdoc_lossy_conversion")
  expect_identical(spec$groups[[1L]]$questions[[1L]]$kind, "display")
  expect_identical(flag_of(spec), FALSE)
  expect_silent(spec_validate(spec))
})

# ---- (e3) questions and languages that belong nowhere -------------------------

test_that("a question in no group of the survey is refused by name", {
  questions <- data.frame(
    qid = c("1", "2"), parent_qid = "0", sid = "1",
    gid = c("1", "99"), type = "S", title = c("kept", "lost"),
    other = "N", mandatory = "N", question_order = c("1", "1"),
    scale_id = "0", relevance = "1",
    question_theme_name = "shortfreetext", stringsAsFactors = FALSE)
  l10ns <- data.frame(id = c("1", "2"), qid = c("1", "2"),
                      question = c("Un", "Deux"), help = "", language = "fr",
                      script = "", stringsAsFactors = FALSE)
  items <- lss_unconvertible(fake_lss(questions, l10ns))
  expect_identical(items$code, "lost")
  expect_identical(items$item, "group")
  expect_match(items$reason, "belongs to no group", fixed = TRUE)

  # and its code takes part in the duplicate scan like any other
  questions$title <- c("kept", "kept")
  items <- lss_unconvertible(fake_lss(questions, l10ns))
  expect_match(items$reason, "duplicates another question", fixed = TRUE)
})

test_that("a multilingual survey with no declared base language is refused", {
  questions <- data.frame(
    qid = "1", parent_qid = "0", sid = "1", gid = "1", type = "S",
    title = "q1", other = "N", mandatory = "N", question_order = "1",
    scale_id = "0", relevance = "1",
    question_theme_name = "shortfreetext", stringsAsFactors = FALSE)
  l10ns <- data.frame(id = c("1", "2"), qid = "1", question = "Comment?",
                      help = "", language = c("fr", "en"), script = "",
                      stringsAsFactors = FALSE)
  lss <- fake_lss(questions, l10ns, languages = c("en", "fr"),
                  base_language = NA_character_)
  items <- lss_unconvertible(lss)
  expect_true("languages" %in% items$item)
  expect_match(items$reason[items$item == "languages"],
               "does not declare its base language", fixed = TRUE)

  # a single declared language is unambiguous: no base language, no refusal
  mono <- fake_lss(questions, l10ns[1L, , drop = FALSE], languages = "fr",
                   base_language = NA_character_)
  expect_identical(nrow(lss_unconvertible(mono)), 0L)
})

# ---- (e4) rows the kind's own filters would discard ---------------------------

test_that("a row on a second answer scale refuses the question, with the count", {
  lss <- one_choice()
  lss$answers <- rbind(lss$answers, data.frame(
    aid = "3", qid = "1", code = "3", sortorder = "2",
    assessment_value = "0", scale_id = "1", stringsAsFactors = FALSE))
  lss$answer_l10ns <- rbind(lss$answer_l10ns, data.frame(
    id = "3", aid = "3", answer = "Peut-etre", language = "fr",
    stringsAsFactors = FALSE))
  items <- lss_unconvertible(lss)
  expect_identical(items$item, "answers")
  expect_match(items$reason, "1 of its 3 <answers> row(s)", fixed = TRUE)
  expect_match(items$reason, "scale_id other than 0", fixed = TRUE)
})

test_that("a row in a section the kind does not carry refuses the question", {
  # a single choice keeps its options in <answers>; subquestion rows on it
  # are a shape lssdoc does not emit, not rows to trim away
  lss <- one_choice(subquestions = data.frame(
    qid = c("10", "11"), parent_qid = "1", sid = "1", gid = "1", type = "L",
    title = c("a", "b"), question_order = c("1", "2"), scale_id = "0",
    relevance = "1", stringsAsFactors = FALSE))
  items <- lss_unconvertible(lss)
  expect_identical(items$item, "subquestions")
  expect_match(items$reason, "2 row(s) in the <subquestions> section",
               fixed = TRUE)
  expect_match(items$reason, "\"single\"", fixed = TRUE)
})

# ---- (f) relevance -----------------------------------------------------------

test_that("every equation write_lss() emits translates back", {
  expect_null(conv_relevance("1"))
  expect_null(conv_relevance(""))
  expect_identical(conv_relevance('Q1.NAOK == "1"'), "Q1 = 1")
  expect_identical(conv_relevance('Q1 == "1"'), "Q1 = 1")
  expect_identical(conv_relevance('Q1.NAOK=="Y"'), "Q1 = Y")
  expect_identical(conv_relevance('Q1.NAOK == "-oth-"'), "Q1 = autre")
  expect_identical(conv_relevance('(Q1.NAOK == "1" or Q1.NAOK == "-oth-")'),
                   "Q1 in [1, autre]")
  expect_identical(conv_relevance('(Q1 == "1"  or  Q1 == "2")'), "Q1 in [1, 2]")
  expect_identical(conv_relevance("count(Q1_1.NAOK, Q1_2.NAOK) >= 2"),
                   "count(Q1) >= 2")
  expect_identical(conv_relevance("count(Q1_1, Q1_2, Q1_3) < 3"),
                   "count(Q1) < 3")
})

test_that("a foreign equation is never guessed at", {
  expect_true(is.na(conv_relevance("Q1.NAOK == 0")))          # bare 0, no guard
  expect_true(is.na(conv_relevance('Q1.NAOK == "1" and Q2.NAOK == "2"')))
  expect_true(is.na(conv_relevance('(Q1.NAOK == "1" or Q2.NAOK == "2")')))
  expect_true(is.na(conv_relevance("count(Q1_1.NAOK, Q2_1.NAOK) >= 2")))
  expect_true(is.na(conv_relevance("intval(Q1.NAOK) > 18")))
})

test_that("a filter on a question that was dropped is dropped too", {
  questions <- data.frame(
    qid = c("1", "2"), parent_qid = "0", sid = "1", gid = "1",
    type = c("|", "S"), title = c("eq", "q2"), other = "N", mandatory = "N",
    question_order = c("1", "2"), scale_id = "0",
    relevance = c("1", 'eq.NAOK == "1"'),
    question_theme_name = c("file_upload", "shortfreetext"),
    stringsAsFactors = FALSE)
  l10ns <- data.frame(
    id = c("1", "2"), qid = c("1", "2"), question = c("E", "Q2"), help = "",
    language = "fr", script = "", stringsAsFactors = FALSE)
  items <- lss_unconvertible(fake_lss(questions, l10ns))
  expect_identical(items$code, c("eq", "q2"))
  expect_identical(items$item, c("type", "relevance"))
})

# ---- the spellings of the condition designer ---------------------------------
#
# LimeSurvey's condition designer compiles its rows into the relevance
# equation in a spelling of its own: nested parentheses, a bare number behind
# an `!is_empty()` guard, a quoted code without one. Those that select the
# same respondents as a spec condition translate into it; the rest is
# refused.

test_that("the designer's spellings of a spec condition translate", {
  # one condition, then two on the same question, as the designer writes them
  expect_identical(
    conv_relevance("(((!is_empty(Q1.NAOK) && (Q1.NAOK == 1))))"), "Q1 = 1")
  expect_identical(
    conv_relevance(paste("(((!is_empty(Q1.NAOK) && (Q1.NAOK == 1)) or",
                         "(!is_empty(Q1.NAOK) && (Q1.NAOK == 2))))")),
    "Q1 in [1, 2]")
  # a code that is not a number is quoted, without a guard
  expect_identical(conv_relevance('((Q1.NAOK == "A1"))'), "Q1 = A1")
  expect_identical(conv_relevance('((Q1.NAOK == "-oth-" or Q1.NAOK == "A1"))'),
                   "Q1 in [autre, A1]")
  expect_identical(
    conv_relevance(paste('((Q1.NAOK == "-oth-" or',
                         "(!is_empty(Q1.NAOK) && (Q1.NAOK == 2))))")),
    "Q1 in [autre, 2]")
  # two scenarios on the same question, in the order of the file
  expect_identical(
    conv_relevance(paste("(((!is_empty(Q1.NAOK) && (Q1.NAOK == 2)))) or",
                         "(((!is_empty(Q1.NAOK) && (Q1.NAOK == 1))))")),
    "Q1 in [2, 1]")
  # the value quoted or not, the guard anywhere in the conjunction
  expect_identical(conv_relevance("Q1.NAOK == 1"), "Q1 = 1")
  expect_identical(conv_relevance("Q1.NAOK == '1'"), "Q1 = 1")
  expect_identical(conv_relevance("Q1 == 1"), "Q1 = 1")
  expect_identical(conv_relevance("!is_empty(Q1.NAOK) and Q1.NAOK == 1"),
                   "Q1 = 1")
  expect_identical(conv_relevance("(Q1.NAOK == 1) AND !is_empty(Q1.NAOK)"),
                   "Q1 = 1")
  # the operators in any case
  expect_identical(conv_relevance("Q1.NAOK == 3 || Q1.NAOK == 1"),
                   "Q1 in [3, 1]")
  expect_identical(conv_relevance('Q1.NAOK == "1" OR Q1.NAOK == "2"'),
                   "Q1 in [1, 2]")
  # a bare 0 behind its guard, a value repeated, a count() in parentheses
  expect_identical(
    conv_relevance("(!is_empty(Q1.NAOK) && (Q1.NAOK == 0))"), "Q1 = 0")
  expect_identical(conv_relevance('Q1.NAOK == 1 or Q1.NAOK == "1"'), "Q1 = 1")
  expect_identical(conv_relevance("((count(Q1_1.NAOK, Q1_2.NAOK) >= 2))"),
                   "count(Q1) >= 2")
})

test_that("a designer condition the spec cannot say is still refused", {
  foreign <- c(
    # two questions, in one scenario or in two
    paste("(((!is_empty(Q1.NAOK) && (Q1.NAOK == 1))) and",
          "((!is_empty(Q2.NAOK) && (Q2.NAOK == 1))))"),
    '((Q1.NAOK == "1")) or ((Q2.NAOK == "2"))',
    # a comparison by order
    "(((!is_empty(Q1.NAOK) && (Q1.NAOK >= 2))))",
    # a guard on another question, or a guard alone
    "(!is_empty(Q2.NAOK) && (Q1.NAOK == 1))",
    "!is_empty(Q1.NAOK)",
    # an empty value: the question was not answered
    "((is_empty(Q1.NAOK)))",
    'Q1.NAOK == ""',
    '((Q1.NAOK == ""))',
    # a bare 0 without its guard, which an empty answer equals in the page
    "(Q1.NAOK == 0)",
    # a value that is not a code
    "Q1.NAOK == 01",
    "Q1.NAOK == 1.5",
    '(Q1.NAOK == "1,2" or Q1.NAOK == "3")',
    "(!is_empty(Q1.NAOK) && (Q1.NAOK == Q2.NAOK))",
    # a participant field, another function
    '((TOKEN:ATTRIBUTE_1 == "x"))',
    '((regexMatch("/^a/", Q1.NAOK)))',
    "!(Q1.NAOK == 1)",
    # two values at once, a count() among other terms, a parenthesis open
    "Q1.NAOK == 1 and Q1.NAOK == 2",
    "(count(Q1_1.NAOK) >= 1) or Q1.NAOK == 1",
    "((Q1.NAOK == 1)"
  )
  for (eq in foreign) {
    expect_identical(conv_relevance(eq), NA_character_, info = eq)
  }
})

test_that("a survey filtered in the designer converts to the spec it was", {
  choice <- function(code, kind, other = FALSE) {
    opts <- list(list(code = "1", text = "Un"), list(code = "2", text = "Deux"),
                 list(code = "3", text = "Trois"))
    if (other) opts <- c(opts, list(list(text = "Autre", other = TRUE)))
    list(code = code, kind = kind, text = "Choix ?", options = opts)
  }
  open <- function(code, relevance) {
    list(code = code, kind = "shorttext", text = "Pourquoi ?",
         relevance = relevance)
  }
  spec <- lss_spec(
    title = "Filtres", languages = "fr",
    groups = list(list(title = "G", questions = list(
      choice("Q1", "single", other = TRUE), choice("Q2", "multiple"),
      open("Q3", "Q1 = 1"), open("Q4", "Q1 in [1, 2]"),
      open("Q5", "Q1 in [autre, 2]"), open("Q6", "count(Q2) >= 2")))))

  # the round trip through the file leaves the specification as it was
  lss <- conv_spec(spec)
  back <- as_lss_spec(lss)
  expect_identical(canonical_spec(back), canonical_spec(spec))

  # the same filters, as the condition designer stores them
  at <- match(c("Q3", "Q4", "Q5"), lss$questions$title)
  lss$questions$relevance[at] <- c(
    "(((!is_empty(Q1.NAOK) && (Q1.NAOK == 1))))",
    paste("(((!is_empty(Q1.NAOK) && (Q1.NAOK == 1)) or",
          "(!is_empty(Q1.NAOK) && (Q1.NAOK == 2))))"),
    paste('((Q1.NAOK == "-oth-" or',
          "(!is_empty(Q1.NAOK) && (Q1.NAOK == 2))))"))
  designed <- as_lss_spec(lss)
  expect_identical(canonical_spec(designed), canonical_spec(spec))

  # written again, they take the form write_lss() emits, and stay
  again <- conv_spec(designed)
  expect_identical(
    again$questions$relevance[match(c("Q3", "Q4", "Q5"),
                                    again$questions$title)],
    c('Q1.NAOK == "1"', '(Q1.NAOK == "1" or Q1.NAOK == "2")',
      '(Q1.NAOK == "-oth-" or Q1.NAOK == "2")'))
  expect_identical(canonical_spec(as_lss_spec(again)), canonical_spec(spec))
})

# ---- != and the box of a multiple choice -------------------------------------
#
# Two filters the designer writes: another answer than one code, no answer
# included (`Q != v`), and the box of one option of a multiple choice,
# ticked or not (`Q[o] = Y`, `Q[o] != Y`).

test_that("the != and box equations write_lss() emits translate back", {
  expect_identical(conv_relevance('(is_empty(Q1.NAOK) || Q1.NAOK != "2")'),
                   "Q1 != 2")
  expect_identical(
    conv_relevance('(is_empty(Q1.NAOK) || Q1.NAOK != "-oth-")'), "Q1 != autre")
  expect_identical(conv_relevance('( is_empty( Q1.NAOK ) ||Q1.NAOK!="A1" )'),
                   "Q1 != A1")
  expect_identical(conv_relevance('Q2_A.NAOK == "Y"'), "Q2[A] = Y")
  expect_identical(conv_relevance('Q2_A == "Y"'), "Q2[A] = Y")
  expect_identical(
    conv_relevance('(is_empty(Q2_B.NAOK) || Q2_B.NAOK != "Y")'), "Q2[B] != Y")
})

test_that("the designer's spellings of != and of a box translate", {
  # a bare value behind its is_empty() guard, a quoted one without it
  expect_identical(
    conv_relevance("(((is_empty(Q1.NAOK) || (Q1.NAOK != 1))))"), "Q1 != 1")
  expect_identical(conv_relevance('((Q1.NAOK != "A1"))'), "Q1 != A1")
  expect_identical(conv_relevance('((Q1.NAOK != "-oth-"))'), "Q1 != autre")
  expect_identical(conv_relevance("Q1.NAOK != 'A1'"), "Q1 != A1")
  expect_identical(conv_relevance("Q1.NAOK != 3"), "Q1 != 3")
  # the guard on either side, the operators in any case, one condition
  # repeated in two scenarios
  expect_identical(conv_relevance("(Q1.NAOK != 1) OR is_empty(Q1.NAOK)"),
                   "Q1 != 1")
  expect_identical(conv_relevance("is_empty(Q1.NAOK) or Q1.NAOK != 1"),
                   "Q1 != 1")
  expect_identical(
    conv_relevance(paste("(((is_empty(Q1.NAOK) || (Q1.NAOK != 1)))) or",
                         "(((is_empty(Q1.NAOK) || (Q1.NAOK != 1))))")),
    "Q1 != 1")
  # a bare 0 behind its guard
  expect_identical(
    conv_relevance("(is_empty(Q1.NAOK) || (Q1.NAOK != 0))"), "Q1 != 0")
  # the box of a "Single checkbox", ticked and not ticked
  expect_identical(conv_relevance('((Q2_1.NAOK == "Y"))'), "Q2[1] = Y")
  expect_identical(conv_relevance('((Q2_1.NAOK != "Y"))'), "Q2[1] != Y")
  expect_identical(conv_relevance("((Q2_SQ001.NAOK == 'Y'))"),
                   "Q2[SQ001] = Y")
  expect_identical(
    conv_relevance('(!is_empty(Q2_1.NAOK) && (Q2_1.NAOK == "Y"))'),
    "Q2[1] = Y")
  # its "Not checked", with == and with !=: a box holds Y or nothing
  expect_identical(conv_relevance("((is_empty(Q2_1.NAOK)))"), "Q2[1] != Y")
  expect_identical(conv_relevance("((!is_empty(Q2_1.NAOK)))"), "Q2[1] = Y")
  expect_identical(conv_relevance("is_empty( Q2_SQ001.NAOK )"),
                   "Q2[SQ001] != Y")
  expect_identical(conv_relevance("(((! is_empty(Q2_SQ001.NAOK))))"),
                   "Q2[SQ001] = Y")
})

test_that("a != or a box the spec cannot say is refused", {
  foreign <- c(
    # a bare 0 without its guard: an unanswered question equals 0 in the page
    "Q1.NAOK != 0",
    "((Q1.NAOK != 0))",
    # a name without .NAOK, false when its question is hidden
    'Q1 != "A1"',
    "(is_empty(Q1) || (Q1.NAOK != 1))",
    "(is_empty(Q1.NAOK) || (Q1 != 1))",
    # two values, a guard on another question, an answer required
    paste("((is_empty(Q1.NAOK) || (Q1.NAOK != 1)) or",
          "(is_empty(Q1.NAOK) || (Q1.NAOK != 2)))"),
    'Q1.NAOK != "1" and Q1.NAOK != "2"',
    "(is_empty(Q2.NAOK) || (Q1.NAOK != 1))",
    "(!is_empty(Q1.NAOK) && (Q1.NAOK != 1))",
    '(is_empty(Q1.NAOK) || Q2.NAOK != "1")',
    # an equality and an inequality at once
    '(Q1.NAOK == "1" or Q1.NAOK != "2")',
    # a box with a value other than Y, two boxes, a field with two
    # underscores, a box named by its SGQA code
    '((Q2_1.NAOK == "N"))',
    '((Q2_1.NAOK != "1"))',
    '(Q2_1.NAOK == "Y" or Q2_1.NAOK == "N")',
    '((Q2_1.NAOK == "Y") and (Q2_2.NAOK == "Y"))',
    '((Q2_1.NAOK == "Y")) or ((Q2_2.NAOK == "Y"))',
    '((Q2_1_0.NAOK == "Y"))',
    '((123456X1X11.NAOK == "Y"))',
    # the guard of a box alone without .NAOK, on two boxes, on a field
    # with two underscores, or with "ticked" (always true); on a question
    # code, a guard alone only asks whether the question was answered
    "((is_empty(Q2_1)))",
    "((!is_empty(Q2_1)))",
    "is_empty(Q2_1.NAOK) or is_empty(Q2_2.NAOK)",
    "!is_empty(Q2_1.NAOK) and !is_empty(Q2_2.NAOK)",
    "((is_empty(Q2_1_0.NAOK)))",
    'is_empty(Q2_1.NAOK) or Q2_1.NAOK == "Y"',
    "((is_empty(Q1.NAOK)))",
    "((!is_empty(Q1.NAOK)))"
  )
  for (eq in foreign) {
    expect_identical(conv_relevance(eq), NA_character_, info = eq)
  }
})

# The single choice Q1 (codes 1 and A1, an other option), the multiple
# choice Q2 (options 1 and 2, an other option), and open questions filtered
# by `relevance`, named Q3, Q4, ... in order.
box_spec <- function(relevance) {
  open <- function(i) {
    list(code = paste0("Q", i + 2L), kind = "shorttext", text = "Pourquoi ?",
         relevance = relevance[[i]])
  }
  lss_spec(
    title = "Filtres", languages = "fr",
    groups = list(list(title = "G", questions = c(list(
      list(code = "Q1", kind = "single", text = "Choix ?",
           options = list(list(code = "1", text = "Un"),
                          list(code = "A1", text = "Deux"),
                          list(text = "Autre", other = TRUE))),
      list(code = "Q2", kind = "multiple", text = "Lesquels ?",
           options = list(list(code = "1", text = "Un"),
                          list(code = "2", text = "Deux"),
                          list(text = "Autre", other = TRUE)))),
      lapply(seq_along(relevance), open)))))
}

test_that("!= and a box survive write -> read -> convert, and the designer", {
  spec <- box_spec(c("Q1 != 1", "Q1 != A1", "Q1 != autre", "Q2[1] = Y",
                     "Q2[2] != Y", "Q2[1] != Y", "Q2[2] = Y"))
  codes <- paste0("Q", 3:9)

  # the round trip through the file leaves the specification as it was
  lss <- conv_spec(spec)
  expect_identical(canonical_spec(as_lss_spec(lss)), canonical_spec(spec))

  # the same filters, as the condition designer stores them: the boxes
  # "Checked" with == and with !=, then "Not checked" with == and with !=
  at <- match(codes, lss$questions$title)
  lss$questions$relevance[at] <- c(
    "(((is_empty(Q1.NAOK) || (Q1.NAOK != 1))))",
    '((Q1.NAOK != "A1"))',
    '((Q1.NAOK != "-oth-"))',
    '((Q2_1.NAOK == "Y"))',
    '((Q2_2.NAOK != "Y"))',
    "((is_empty(Q2_1.NAOK)))",
    "((!is_empty(Q2_2.NAOK)))")
  designed <- as_lss_spec(lss)
  expect_identical(canonical_spec(designed), canonical_spec(spec))

  # written again, they take the form write_lss() emits, and stay
  again <- conv_spec(designed)
  expect_identical(
    again$questions$relevance[match(codes, again$questions$title)],
    c('(is_empty(Q1.NAOK) || Q1.NAOK != "1")',
      '(is_empty(Q1.NAOK) || Q1.NAOK != "A1")',
      '(is_empty(Q1.NAOK) || Q1.NAOK != "-oth-")',
      'Q2_1.NAOK == "Y"',
      '(is_empty(Q2_2.NAOK) || Q2_2.NAOK != "Y")',
      '(is_empty(Q2_1.NAOK) || Q2_1.NAOK != "Y")',
      'Q2_2.NAOK == "Y"'))
  expect_identical(canonical_spec(as_lss_spec(again)), canonical_spec(spec))
})

test_that("a box or a code the question does not have is refused by name", {
  lss <- conv_spec(box_spec(rep("Q1 = 1", 6L)))
  at <- match(paste0("Q", 3:8), lss$questions$title)
  lss$questions$relevance[at] <- c(
    '((Q2_9.NAOK == "Y"))',     # an option Q2 does not have
    '((Q1_1.NAOK == "Y"))',     # a box of a single choice
    '((Q1.NAOK != "Z"))',       # a code Q1 does not have
    '((Q2_1.NAOK == "N"))',     # a box with another value: no spec form
    "((!is_empty(Q1_other.NAOK)))",  # the other text of a single choice
    "((is_empty(Q2_other.NAOK)))")   # and of a multiple choice: no box
  items <- lss_unconvertible(lss)
  expect_identical(items$code, paste0("Q", 3:8))
  expect_identical(items$item, rep("relevance", 6L))
  expect_match(items$reason[[1L]], "that option code does not exist",
               fixed = TRUE)
  expect_match(items$reason[[2L]], "requires a", fixed = TRUE)
  expect_match(items$reason[[3L]], "that option code does not exist",
               fixed = TRUE)
  expect_match(items$reason[[4L]],
               "is not one of the five conditions the spec can express",
               fixed = TRUE)
  expect_match(items$reason[[5L]], "requires a", fixed = TRUE)
  expect_match(items$reason[[6L]], "that option code does not exist",
               fixed = TRUE)
})

# ---- (g) the form renderer ---------------------------------------------------

test_that("write_form_docx() renders a parsed survey non-strictly", {
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  # Any parsed survey exercises the non-strict path; the eight-question
  # audit fixture is one, and carries unconvertible items of its own, so
  # the drop-and-render branch is the one taken. Rendering the
  # 47-question demo as a Word form instead costs forty seconds.
  lss <- suppressWarnings(
    flawed_lss())
  out <- tempfile(fileext = ".docx")
  suppressWarnings(suppressMessages(
    write_form_docx(lss, out, lang = "fr", strict = FALSE)))
  expect_true(file.exists(out))
  expect_gt(file.size(out), 0)
})

test_that("write_form_docx() on a parsed survey is strict by default", {
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  lss <- suppressWarnings(
    flawed_lss())
  expect_error(write_form_docx(lss, tempfile(fileext = ".docx")),
               class = "lssdoc_unconvertible")
})

test_that("a clean survey renders as a form without any refusal", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  spec <- lss_example_spec(kinds = c("single", "multiple", "text"), lang = "fr")
  lss <- conv_spec(spec)
  out <- tempfile(fileext = ".docx")
  suppressWarnings(suppressMessages(write_form_docx(lss, out, lang = "fr")))
  expect_true(file.exists(out))
})

# ---- (h) the readers the conversion is built on ------------------------------
#
# Every one of these answers "the file does not have that" with a default
# instead of an error: a section a survey does not carry, a column a version
# does not write, a language a row does not cover. They are unit-tested
# because a refusal that fires on a missing column is a bug no fixture would
# show.

test_that("the cell readers give a default rather than an error", {
  st <- conv_state()
  expect_false(conv_has_markup(NULL))
  expect_false(conv_has_markup(NA_character_))
  expect_false(conv_has_markup(character(0)))
  expect_identical(conv_plain(st, NULL, "x"), "")
  expect_identical(conv_plain(st, NA_character_, "x"), "")

  expect_identical(conv_cell(NULL, "a"), NA_character_)
  df <- data.frame(a = c("1", NA), stringsAsFactors = FALSE)
  expect_identical(conv_cell(df, "b"), NA_character_)      # column absent
  expect_identical(conv_cell(df, "a", 3L), NA_character_)  # row absent
  expect_identical(conv_cell(df, "a", 2L, default = "-"), "-")  # cell NA
})

test_that("the per-language readers answer NA for what a table does not hold", {
  langs <- c("fr", "en")
  empty <- conv_lang_index(NULL, "language")
  expect_identical(ls(empty), character(0))
  expect_identical(ls(conv_lang_index(data.frame(), "language")), character(0))
  expect_identical(ls(conv_lang_index(data.frame(a = "1"), "language")),
                   character(0))

  expect_identical(conv_raw_lang(NULL, empty, "value", langs),
                   c(NA_character_, NA_character_))
  tbl <- data.frame(language = "fr", value = "a", stringsAsFactors = FALSE)
  idx <- conv_lang_index(tbl, "language")
  expect_identical(conv_raw_lang(tbl, idx, "absent", langs),
                   c(NA_character_, NA_character_))   # column absent
  expect_identical(conv_raw_lang(tbl, idx, "value", langs), c("a", NA))

  l10n <- data.frame(qid = "1", language = "fr", question = "Q ?",
                     stringsAsFactors = FALSE)
  l_idx <- lss_build_l10n_index(l10n, "qid")
  expect_identical(conv_raw_l10n(l10n, l_idx, "1", "question", "fr"), "Q ?")
  expect_identical(conv_raw_l10n(l10n, l_idx, "9", "question", "fr"),
                   NA_character_)   # this entity has no row
  expect_identical(conv_raw_l10n(l10n, l_idx, "1", "question", "de"),
                   NA_character_)   # this language has no row
})

test_that("a quota limit that is not a count reads as no limit", {
  expect_identical(conv_limit("7"), 7L)
  expect_identical(conv_limit("beaucoup"), 0L)
  expect_identical(conv_limit(-2L), 0L)
  expect_identical(conv_limit(c(1L, 2L)), 0L)
  expect_identical(conv_limit(NULL), 0L)
})

test_that("a disjunction with a term that is not a comparison is foreign", {
  expect_identical(conv_relevance('(Q1.NAOK == "1" or Q1 est vide)'),
                   NA_character_)
})

# ---- (h2) the sweeps, on the tables they read --------------------------------

test_that("the structural sweep names an owner it cannot read, and counts", {
  # a quotas table with no `name` column: the row number is all there is
  st <- conv_state()
  conv_structural(st, list(quotas = data.frame(autoload_url = "1",
                                               stringsAsFactors = FALSE)))
  expect_length(st$notes, 1L)
  expect_match(st$notes[[1L]], "row 1", fixed = TRUE)

  # seven owners: six are shown and the rest are counted
  st2 <- conv_state()
  conv_structural(st2, list(questions = data.frame(
    title = paste0("q", 1:7), preg = "[0-9]+", stringsAsFactors = FALSE)))
  items <- conv_table(st2)
  expect_identical(nrow(items), 1L)
  expect_match(items$code[[1L]], "and 1 more", fixed = TRUE)
})

test_that("what a survey carries outside the model is noted, once each", {
  st <- conv_state()
  conv_outside_model(
    st,
    list(surveys = NULL, survey_language_settings = NULL,
         conditions = data.frame(cid = c("1", "2"), stringsAsFactors = FALSE),
         question_attributes = data.frame(qid = c("1", "99"), attribute = "x",
                                          value = "1", stringsAsFactors = FALSE)),
    qids = "1")
  expect_length(st$notes, 2L)
  expect_match(st$notes[[1L]], "conditions table", fixed = TRUE)
  expect_match(st$notes[[2L]], "subquestion", fixed = TRUE)
})

# ---- (h3) the attribute reader ------------------------------------------------

kind_map <- function(kind) lss_kinds[match(kind, lss_kinds$kind), , drop = FALSE]

attr_lss <- function(...) {
  list(question_attributes = data.frame(qid = "1", ..., stringsAsFactors = FALSE))
}

a_multiple <- function() {
  list(code = "Q1", kind = "multiple",
       options = list(list(code = "1", text = list(fr = "A")),
                      list(code = "2", text = list(fr = "B"))))
}

test_that("the other option is refused on a kind that cannot carry one", {
  st <- conv_state()
  q <- list(code = "Q1", kind = "ranking",
            options = list(list(code = "1", text = list(fr = "A"))))
  expect_null(conv_attributes(st, list(), "1", q, kind_map("ranking"), "fr",
                              "Q1", other = TRUE))
  expect_identical(conv_table(st)$item, "other")
})

test_that("a language-less other label is reused for every language", {
  st <- conv_state()
  q <- list(code = "Q1", kind = "single",
            options = list(list(code = "1", text = list(fr = "A", en = "A"))))
  out <- conv_attributes(st, attr_lss(attribute = "other_replace_text",
                                      value = "Autre"),
                         "1", q, kind_map("single"), c("fr", "en"), "Q1",
                         other = TRUE)
  other <- out$options[[length(out$options)]]
  expect_true(isTRUE(other$other))
  expect_identical(other$text, list(fr = "Autre", en = "Autre"))
})

test_that("an other position the spec does not know is refused", {
  st <- conv_state()
  q <- list(code = "Q1", kind = "single",
            options = list(list(code = "1", text = list(fr = "A"))))
  expect_null(conv_attributes(st, attr_lss(attribute = "other_position",
                                           value = "au milieu"),
                              "1", q, kind_map("single"), "fr", "Q1",
                              other = TRUE))
  expect_identical(conv_table(st)$item, "other_position")
})

test_that("an exclusion is refused off a multiple choice, and on unknown codes", {
  st <- conv_state()
  q <- list(code = "Q1", kind = "single",
            options = list(list(code = "1", text = list(fr = "A"))))
  expect_null(conv_attributes(st, attr_lss(attribute = "exclude_all_others",
                                           value = "1"),
                              "1", q, kind_map("single"), "fr", "Q1",
                              other = FALSE))
  expect_identical(conv_table(st)$item, "exclude_all_others")

  st2 <- conv_state()
  expect_null(conv_attributes(st2, attr_lss(attribute = "exclude_all_others",
                                            value = "9"),
                              "1", a_multiple(), kind_map("multiple"), "fr",
                              "Q1", other = FALSE))
  expect_match(conv_table(st2)$reason, "9", fixed = TRUE)
})

test_that("a cap that is not a whole number is refused", {
  st <- conv_state()
  expect_null(conv_attributes(st, attr_lss(attribute = "max_answers",
                                           value = "beaucoup"),
                              "1", a_multiple(), kind_map("multiple"), "fr",
                              "Q1", other = FALSE))
  expect_identical(conv_table(st)$item, "max_answers")
})

test_that("an attribute stored under no declared language is kept and said", {
  # LimeSurvey localizes `prefix`, but this file stores it under a language
  # the survey does not declare: the value is not lost, and the author is
  # told it will be repeated under every language.
  st <- conv_state()
  out <- conv_attributes(
    st,
    attr_lss(attribute = "prefix", value = "CHF", language = "de"),
    "1", a_multiple(), kind_map("multiple"), "fr", "Q1", other = FALSE)
  expect_identical(out$attributes$prefix, "CHF")
  expect_match(st$notes[[1L]], "no value in any declared language", fixed = TRUE)
})

test_that("an attribute LimeSurvey does not localize, stored per language, is said", {
  st <- conv_state()
  lss <- list(question_attributes = data.frame(
    qid = "1", attribute = "public_statistics", value = c("1", "1"),
    language = c("fr", "en"), stringsAsFactors = FALSE))
  out <- conv_attributes(st, lss, "1", a_multiple(), kind_map("multiple"),
                         c("fr", "en"), "Q1", other = FALSE)
  expect_identical(out$attributes$public_statistics, "1")
  expect_match(st$notes[[1L]], "does not localize it", fixed = TRUE)
})

# ---- the position "default" of the other option ------------------------------
#
# A single choice, as a list or a dropdown, has a fourth position for its
# other option in LimeSurvey, "default" (before "No answer"), which is also
# its default value. It converts to no position, so that LimeSurvey applies
# it again on import. A multiple choice has no such position.

# One question per kind and position of the other option, all in one survey.
other_spec <- function(kinds = c("single", "dropdown", "multiple"),
                       positions = c("end", "beginning", "specific")) {
  questions <- list()
  for (kind in kinds) {
    for (pos in positions) {
      q <- list(code = paste0(kind, pos), kind = kind, text = "Choix ?",
                options = list(list(code = "1", text = "Un"),
                               list(code = "2", text = "Deux"),
                               list(text = "Autre", other = TRUE)),
                other_position = pos)
      if (identical(pos, "specific")) q$other_position_code <- "1"
      questions[[length(questions) + 1L]] <- q
    }
  }
  lss_spec(title = "Autre", languages = "fr",
           groups = list(list(title = "G", questions = questions)))
}

# The file of `other_spec()`, with every other_position stored as "default".
default_lss <- function(kinds) {
  lss <- conv_spec(other_spec(kinds, "end"))
  qa <- lss$question_attributes
  qa$value[qa$attribute == "other_position"] <- "default"
  lss$question_attributes <- qa
  lss
}

test_that("the three positions of the spec convert unchanged", {
  spec <- other_spec()
  back <- as_lss_spec(conv_spec(spec))
  position <- function(s) {
    lapply(s$groups[[1L]]$questions,
           function(q) c(q$other_position, q$other_position_code))
  }
  expect_identical(position(back), position(spec))
  expect_identical(position(back)[[3L]], c("specific", "1"))
})

test_that("\"default\" on a single choice converts to no position", {
  lss <- default_lss(c("single", "dropdown"))
  expect_identical(sum(lss$question_attributes$value == "default"), 2L)
  back <- as_lss_spec(lss)
  for (q in back$groups[[1L]]$questions) {
    expect_null(q$other_position)
    expect_false("other_position" %in% names(q$attributes))
  }
  # write_lss() writes no position, and reading the file back gives the
  # same specification
  again <- conv_spec(back)
  expect_false("other_position" %in% again$question_attributes$attribute)
  expect_identical(as_lss_spec(again), back)
})

test_that("\"default\" goes through the Word form, still written as none", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  spec <- as_lss_spec(default_lss(c("single", "dropdown")))
  form <- tempfile(fileext = ".docx")
  on.exit(unlink(form), add = TRUE)
  suppressMessages(write_form_docx(spec, form, lang = "fr"))
  back <- read_form_docx(form)
  for (q in back$groups[[1L]]$questions) expect_null(q$other_position)
  expect_identical(canonical_spec(back), canonical_spec(spec))
  again <- conv_spec(back)
  expect_false("other_position" %in% again$question_attributes$attribute)
})

test_that("\"default\" on a multiple choice is still refused", {
  items <- lss_unconvertible(default_lss("multiple"))
  expect_identical(items$item, "other_position")
  expect_identical(items$reason, "unknown position \"default\"")
})

# ---- (h4) the quota reader ----------------------------------------------------

quota_lss <- function(quotas, members = NULL, settings = NULL) {
  list(quotas = quotas, quota_members = members,
       quota_languagesettings = settings)
}

one_quota <- function(action = "1", active = "1") {
  data.frame(id = "1", name = "Q", qlimit = "10", action = action,
             active = active, autoload_url = "0", stringsAsFactors = FALSE)
}

test_that("a quota built on no member at all is refused", {
  st <- conv_state()
  expect_identical(conv_quotas(st, quota_lss(one_quota()), "fr", list(), list()),
                   list())
  expect_match(conv_table(st)$reason, "0 question(s)", fixed = TRUE)
})

test_that("a quota action other than terminate is refused", {
  st <- conv_state()
  members <- data.frame(quota_id = "1", qid = "1", code = "1",
                        stringsAsFactors = FALSE)
  conv_quotas(st, quota_lss(one_quota(action = "2"), members), "fr",
              list(), list("1" = "Q1"))
  expect_match(conv_table(st)$reason, "terminate action", fixed = TRUE)
})

test_that("a quota on a question the conversion dropped is refused", {
  st <- conv_state()
  members <- data.frame(quota_id = "1", qid = "9", code = "1",
                        stringsAsFactors = FALSE)
  conv_quotas(st, quota_lss(one_quota(), members), "fr", list(), list())
  expect_match(conv_table(st)$reason, "not part of the converted survey",
               fixed = TRUE)
})

test_that("a quota on a kind that has no single coded answer is refused", {
  st <- conv_state()
  members <- data.frame(quota_id = "1", qid = "1", code = "1",
                        stringsAsFactors = FALSE)
  defined <- list(Q1 = list(code = "Q1", kind = "text"))
  conv_quotas(st, quota_lss(one_quota(), members), "fr", defined,
              list("1" = "Q1"))
  expect_match(conv_table(st)$reason, "text", fixed = TRUE)
})

test_that("a quota naming an answer code the question does not have is refused", {
  st <- conv_state()
  members <- data.frame(quota_id = "1", qid = "1", code = "9",
                        stringsAsFactors = FALSE)
  defined <- list(Q1 = list(code = "Q1", kind = "yesno"))
  conv_quotas(st, quota_lss(one_quota(), members), "fr", defined,
              list("1" = "Q1"))
  expect_match(conv_table(st)$reason, "does not exist", fixed = TRUE)
})

test_that("an inactive quota is written active, and said", {
  st <- conv_state()
  members <- data.frame(quota_id = "1", qid = "1", code = "Y",
                        stringsAsFactors = FALSE)
  defined <- list(Q1 = list(code = "Q1", kind = "yesno"))
  out <- conv_quotas(st, quota_lss(one_quota(active = "0"), members), "fr",
                     defined, list("1" = "Q1"))
  expect_length(out, 1L)
  expect_identical(out[[1L]]$question, "Q1")
  expect_true(any(grepl("inactive", st$notes, fixed = TRUE)))
})

# ---- (h5) whole surveys that exercise the remaining branches ------------------

test_that("a survey that declares no language at all falls back to the default", {
  lss <- one_choice()
  lss$languages <- character(0)
  lss$base_language <- ""
  res <- lss_convert_spec(lss)
  expect_identical(res$spec$languages, lss_spec_defaults$language)
})

test_that("a survey with no title in its base language is refused by name", {
  lss <- one_choice()
  lss$survey_language_settings$surveyls_title <- ""
  res <- lss_convert_spec(lss)
  expect_null(res$spec)
  expect_true(any(res$unconvertible$item == "title"))
})

test_that("a group that holds no question is dropped with a note", {
  lss <- one_choice()
  lss$groups <- rbind(
    lss$groups,
    data.frame(gid = "2", sid = "1", group_order = "2", grelevance = "1",
               randomization_group = "", stringsAsFactors = FALSE))
  lss$group_l10ns <- rbind(
    lss$group_l10ns,
    data.frame(gid = "2", group_name = "G2", description = "",
               language = "fr", stringsAsFactors = FALSE))
  res <- lss_convert_spec(lss)
  expect_true(any(grepl("holds no question", res$notes, fixed = TRUE)))
  expect_length(res$spec$groups, 1L)
})

test_that("a specification the validator refuses is reported, not thrown", {
  # Every question converts on its own; the assembly is what fails, and the
  # refusal has to land in the report like any other unconvertible item.
  lss <- one_choice()
  testthat::local_mocked_bindings(
    lss_spec = function(...) lssdoc_abort("nope", class = "lssdoc_bad_spec"))
  res <- lss_convert_spec(lss)
  expect_null(res$spec)
  expect_true(any(res$unconvertible$item == "specification"))
})

test_that("a type lssdoc never heard of is named as such", {
  lss <- one_choice()
  lss$questions$type <- "@"
  lss$questions$question_theme_name <- "whatever"
  res <- lss_convert_spec(lss)
  expect_match(res$unconvertible$reason[[1L]], "is not a type lssdoc can author",
               fixed = TRUE)
})

test_that("a theme that is not the authorable one is replaced, and said", {
  lss <- one_choice()
  lss$questions$question_theme_name <- "listradio_custom"
  res <- lss_convert_spec(lss)
  expect_true(any(grepl("replaced by the authorable", res$notes, fixed = TRUE)))
})

test_that("soft mandatory is read as mandatory, and said", {
  lss <- one_choice()
  lss$questions$mandatory <- "S"
  res <- lss_convert_spec(lss)
  expect_true(res$spec$groups[[1L]]$questions[[1L]]$mandatory)
  expect_true(any(grepl("soft mandatory", res$notes, fixed = TRUE)))
})

test_that("an attribute refusal drops the question it belongs to", {
  lss <- one_choice()
  lss$questions$type <- "R"
  lss$questions$question_theme_name <- "ranking"
  lss$questions$other <- "Y"
  res <- lss_convert_spec(lss)
  expect_null(res$spec)
  expect_true(any(res$unconvertible$item == "other"))
})

test_that("an answer list with no scale column still reads, and empties", {
  # `scale_id` is optional in the wild: without it nothing is off-scale, and
  # the filter that keeps scale 0 keeps nothing, which is a shape refusal --
  # never a half-read question.
  lss <- one_choice()
  lss$answers$scale_id <- NULL
  res <- lss_convert_spec(lss)
  expect_null(res$spec)
  expect_true(any(res$unconvertible$item == "shape"))
})

test_that("an item with no label in the base language refuses its question", {
  lss <- one_choice()
  lss$answer_l10ns$answer <- c("", "")
  res <- lss_convert_spec(lss)
  expect_null(res$spec)
  expect_true(any(res$unconvertible$item == "options"))
})

test_that("a subquestion list with no scale column still reads, and empties", {
  # the mirror of the answers case above, on the other storage table
  lss <- one_choice()
  lss$questions$type <- "M"
  lss$questions$question_theme_name <- "multiplechoice"
  lss$answers <- NULL
  lss$answer_l10ns <- NULL
  lss$subquestions <- data.frame(
    qid = c("2", "3"), parent_qid = "1", title = c("S1", "S2"),
    question_order = c("1", "2"), stringsAsFactors = FALSE)
  res <- lss_convert_spec(lss)
  expect_null(res$spec)
  expect_true(any(res$unconvertible$item == "shape"))
})

# ---- default values ---------------------------------------------------------

# The lossy warning of a permissive conversion, as one string.
dv_warnings <- function(lss) {
  got <- character(0)
  withCallingHandlers(
    as_lss_spec(lss, strict = FALSE),
    lssdoc_lossy_conversion = function(w) {
      got <<- c(got, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  paste(got, collapse = "\n")
}

test_that("strict refuses the default values LimeSurvey applies, by question", {
  lss <- dv_lss()
  items <- lss_unconvertible(lss)
  row <- items[items$item == "defaultvalues", , drop = FALSE]
  expect_identical(nrow(row), 1L)
  expect_identical(row$code, "name, colour, pets, count")
  expect_match(row$reason, "no field for a default value", fixed = TRUE)
  expect_match(row$reason, "changing what the respondent meets", fixed = TRUE)
  err <- expect_error(as_lss_spec(lss), class = "lssdoc_unconvertible")
  expect_identical(err$items, items)
  expect_match(conditionMessage(err), "defaultvalues", fixed = TRUE)
  # The one-table form of the file gives the same row.
  expect_identical(lss_unconvertible(dv_lss("one_table")), items)
})

test_that("the owners of the default values are counted beyond six", {
  lss <- dv_lss()
  extra <- lss$questions[rep(1L, 4L), , drop = FALSE]
  extra$qid <- as.character(41:44)
  extra$title <- paste0("extra", 1:4)
  extra$question_order <- as.character(5:8)
  lss$questions <- rbind(lss$questions, extra)
  lss$defaultvalues <- rbind(lss$defaultvalues, data.frame(
    qid = extra$qid, sqid = "0", scale_id = "0", specialtype = "",
    language = "en", value = "v", stringsAsFactors = FALSE))
  items <- lss_unconvertible(lss)
  expect_identical(items$code[items$item == "defaultvalues"],
                   "name, colour, pets, count, extra1, extra2 and 2 more")
})

test_that("permissive mode converts and warns with the same item", {
  lss <- dv_lss()
  msg <- dv_warnings(lss)
  expect_match(msg, "name, colour, pets, count -- defaultvalues", fixed = TRUE)
  w <- tryCatch(as_lss_spec(lss, strict = FALSE),
                lssdoc_lossy_conversion = function(w) w)
  expect_identical(w$items, lss_unconvertible(lss))
  spec <- suppressWarnings(as_lss_spec(lss, strict = FALSE))
  expect_s3_class(spec, "lss_spec")
  expect_length(spec$groups[[1L]]$questions, 4L)
})

test_that("a default value LimeSurvey does not apply gives a note, not a refusal", {
  # In dv_lss() the French value of `count` is stored under same_default = 1:
  # the English one serves both languages.
  res <- lss_convert_spec(dv_lss())
  expect_length(grep("default value", res$notes), 1L)
  expect_match(res$notes[grep("default value", res$notes)],
               "^1 default value", perl = TRUE)

  # A ranking takes no default value: a note, and nothing refused.
  lss <- rk_lss(form = "R")
  lss$defaultvalues <- data.frame(
    qid = c("10", "10"), sqid = c("0", "21"), scale_id = "0",
    specialtype = "", language = "en", value = c("A", "1"),
    stringsAsFactors = FALSE)
  items <- lss_unconvertible(lss)
  expect_false("defaultvalues" %in% items$item)
  res <- lss_convert_spec(lss)
  note <- grep("default value", res$notes, value = TRUE)
  expect_length(note, 1L)
  expect_match(note, "^2 default value", perl = TRUE)
  expect_match(dv_warnings(lss), "2 default value", fixed = TRUE)

  # The "Other" text of a multiple choice takes none either, nor does a row
  # whose question is not in the survey.
  lss <- dv_lss()
  lss$defaultvalues <- data.frame(
    qid = c("12", "99"), sqid = "0", scale_id = "0",
    specialtype = c("other", ""), language = "en", value = "x",
    stringsAsFactors = FALSE)
  expect_false("defaultvalues" %in% lss_unconvertible(lss)$item)
  expect_match(grep("default value", lss_convert_spec(lss)$notes, value = TRUE),
               "^2 default value", perl = TRUE)
})

test_that("an empty default value is nothing", {
  lss <- dv_lss()
  n <- nrow(lss$defaultvalues)
  lss$defaultvalues$value <- rep_len(c("", " ", NA), n)
  res <- lss_convert_spec(lss)
  expect_false("defaultvalues" %in% res$unconvertible$item)
  expect_length(grep("default value", res$notes), 0L)
})

test_that("a survey without default values converts as before", {
  none <- lss_convert_spec(dv_lss("none"))
  expect_false("defaultvalues" %in% none$unconvertible$item)
  expect_length(grep("default value", none$notes), 0L)
  # An object without the element, built by an earlier version of the
  # package or by hand, gives the same result.
  lss <- dv_lss()
  lss$defaultvalues <- NULL
  expect_identical(lss_convert_spec(lss), none)
})

# ---- arrays of texts and of numbers, equations --------------------------------

test_that("arrays of texts and numbers and an equation survive the round trip", {
  for (languages in list("fr", c("fr", "en"))) {
    spec <- kinds_spec(languages)
    res <- lss_convert_spec(conv_spec(spec))
    expect_identical(nrow(res$unconvertible), 0L, info = languages)
    expect_identical(res$notes, character(0), info = languages)
    expect_identical(canonical_spec(res$spec), canonical_spec(spec),
                     info = languages)
    # converting twice changes nothing
    twice <- as_lss_spec(conv_spec(res$spec))
    expect_identical(canonical_spec(twice), canonical_spec(spec),
                     info = languages)
  }
})

test_that("the rows come from scale 0 and the columns from scale 1", {
  lss <- kinds_lss()
  # the editor of LimeSurvey numbers the subquestions of both scales in one
  # run, and an export lists them in any order
  sq <- lss$subquestions
  sq$question_order <- as.character(rev(seq_len(nrow(sq))))
  lss$subquestions <- sq[rev(seq_len(nrow(sq))), , drop = FALSE]
  spec <- as_lss_spec(lss)
  q <- spec$groups[[1L]]$questions
  codes <- function(items) vapply(items, `[[`, character(1), "code")
  expect_identical(codes(q[[1L]]$rows), c("e", "d", "c", "b", "a"))
  expect_identical(codes(q[[1L]]$columns), "1")
  expect_identical(codes(q[[2L]]$rows), c("home", "off"))
  expect_identical(codes(q[[2L]]$columns), c("y3", "y2", "y1"))
})

test_that("a subquestion on a third scale is refused", {
  lss <- kinds_lss()
  lss$subquestions$scale_id[[1L]] <- "2"
  items <- lss_unconvertible(lss)
  expect_identical(items$code, "Q1")
  expect_identical(items$item, "subquestions")
})

test_that("the text of an equation is kept as stored, markup included", {
  lss <- kinds_lss()
  i <- lss$question_l10ns$qid == lss$questions$qid[[3L]]
  expr <- "<p>{if(Q1_a_1.NAOK<5, \"low\", \"high\")}</p>"
  lss$question_l10ns$question[i] <- expr
  res <- lss_convert_spec(lss)
  expect_identical(res$html, character(0))
  expect_identical(res$spec$groups[[1L]]$questions[[3L]]$text, list(fr = expr))
})

test_that("a mandatory equation is converted with a note", {
  lss <- kinds_lss()
  lss$questions$mandatory[[3L]] <- "Y"
  lss$questions$encrypted[[3L]] <- "Y"
  res <- lss_convert_spec(lss)
  expect_identical(nrow(res$unconvertible), 0L)
  q <- res$spec$groups[[1L]]$questions[[3L]]
  expect_false(q$mandatory)
  # encrypted is kept: LimeSurvey stores the computed value encrypted
  expect_true(q$encrypted)
  expect_length(grep("Q3: mandatory is dropped", res$notes, fixed = TRUE), 1L)
})

test_that("an equation without a text converts when its attribute is set", {
  lss <- kinds_lss()
  qid <- lss$questions$qid[[3L]]
  lss$question_l10ns$question[lss$question_l10ns$qid == qid] <- ""
  i <- lss$question_attributes$qid == qid &
    lss$question_attributes$attribute == "equation"
  lss$question_attributes$value[i] <- "{Q1_a_1.NAOK * 2}"
  spec <- as_lss_spec(lss)
  q <- spec$groups[[1L]]$questions[[3L]]
  expect_null(q$text)
  expect_identical(q$attributes$equation, "{Q1_a_1.NAOK * 2}")
  # and survives the round trip
  back <- as_lss_spec(conv_spec(spec))
  expect_identical(canonical_spec(back), canonical_spec(spec))
  # with neither, it is refused on its text
  lss$question_attributes$value[i] <- ""
  items <- lss_unconvertible(lss)
  expect_identical(paste(items$code, items$item), "Q3 text")
})
