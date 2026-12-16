# The writer, the converter and the version follow the LimeSurvey release
# the package follows, 7.14.0 (DBVersion 724), as read in its source:
# write_lss() stores the items of a ranking as subquestions of type R, writes
# the fields of the `surveys` table of 7.14.0 and the DBVersion 724;
# read_lss() warns from 725 on; as_lss_spec() converts a ranking from every
# form a file can hold it in.

w7_langs <- c("en", "fr")
w7_txt <- function(en, fr = en) c(en = en, fr = fr)
# A spec with a ranking (its attributes `rk_attrs`), a multiple choice and a
# single choice, in English and French.
w7_spec <- function(rk_attrs = NULL) {
  rk <- list(code = "rk", kind = "ranking", text = w7_txt("Rank", "Classez"),
             options = list(list(text = w7_txt("Apples", "Pommes")),
                            list(text = w7_txt("Bread", "Pain")),
                            list(text = w7_txt("Cheese", "Fromage"))))
  if (!is.null(rk_attrs)) rk$attributes <- rk_attrs
  lss_spec(
    title = w7_txt("Probe", "Sonde"), languages = w7_langs,
    groups = list(list(title = w7_txt("G"), questions = list(
      rk,
      list(code = "mc", kind = "multiple", text = w7_txt("Pick", "Choisissez"),
           options = list(list(text = w7_txt("A")), list(text = w7_txt("B")))),
      list(code = "ls", kind = "single", text = w7_txt("One", "Un"),
           options = list(list(text = w7_txt("Yes", "Oui")),
                          list(text = w7_txt("No", "Non"))))
    )))
  )
}
w7_write <- function(spec, ...) {
  file <- tempfile(fileext = ".lss")
  suppressMessages(write_lss(spec, file, ...))
  file
}
# The smallest document read_lss() accepts, at `version`.
w7_version_file <- function(version, extra = NULL) {
  tmp <- tempfile(fileext = ".lss")
  writeLines(c(
    '<?xml version="1.0" encoding="UTF-8"?>',
    "<document>",
    "<LimeSurveyDocType>Survey</LimeSurveyDocType>",
    if (!is.null(version)) paste0("<DBVersion>", version, "</DBVersion>"),
    "<languages><language>en</language></languages>",
    extra,
    "</document>"
  ), tmp)
  tmp
}
w7_msg <- function(cnd) gsub("[[:space:]]+", " ", conditionMessage(cnd))

# ---- the version -------------------------------------------------------------

test_that("the package follows LimeSurvey 7.15.0, DBVersion 724", {
  expect_identical(LSS_DBVERSION, "724")
  expect_identical(LSS_LIMESURVEY_VERSION, "7.15.0")
  file <- w7_write(w7_spec())
  on.exit(unlink(file), add = TRUE)
  xml <- rawToChar(readBin(file, "raw", file.size(file)))
  expect_true(grepl("<DBVersion>724</DBVersion>", xml, fixed = TRUE,
                    useBytes = TRUE))
})

test_that("read_lss() is quiet below 800 on known sections, warns from 800", {
  for (v in c("400", "700", "721", "722", "723", "724", "725", "799")) {
    f <- w7_version_file(v)
    expect_no_warning(read_lss(f))
    unlink(f)
  }
  f <- w7_version_file("800")
  w <- expect_warning(read_lss(f), class = "lssdoc_untested_db_version")
  unlink(f)
  expect_s3_class(w, "lssdoc_newer_dbversion")
  expect_match(w7_msg(w), paste0(
    "lssdoc follows LimeSurvey 7.15.0 (DBVersion 724). It may not read ",
    "everything a newer file holds."), fixed = TRUE)
  expect_match(w7_msg(w), "Please report", fixed = TRUE)
  expect_false(grepl("does not read:", w7_msg(w), fixed = TRUE))
})

test_that("a newer file of LimeSurvey 7 with an unknown section is warned about", {
  f <- w7_version_file("725", extra = c(
    "<answers><fields><fieldname>aid</fieldname></fields><rows/></answers>",
    "<newsection><fields><fieldname>id</fieldname></fields><rows/></newsection>"
  ))
  on.exit(unlink(f), add = TRUE)
  w <- expect_warning(lss <- read_lss(f), class = "lssdoc_newer_dbversion")
  expect_s3_class(lss, "lss")
  expect_false(inherits(w, "lssdoc_untested_db_version"))
  expect_match(w7_msg(w),
               "It holds 1 section lssdoc does not read: newsection.",
               fixed = TRUE)
  expect_false(grepl("answers", w7_msg(w), fixed = TRUE))
  expect_false(grepl("Please report", w7_msg(w), fixed = TRUE))
  # The same file at the DBVersion the package follows: no check.
  f2 <- w7_version_file("724", extra = "<newsection/>")
  on.exit(unlink(f2), add = TRUE)
  expect_no_warning(read_lss(f2))
})

test_that("every section of a real export is known", {
  # The demo follows a real export of LimeSurvey 7.14.0, quotas, defaults
  # and conditions included. Under a later DBVersion of LimeSurvey 7 it
  # reads without a warning.
  txt <- readLines(system.file("extdata", "demo_survey.lss", package = "lssdoc"),
                   encoding = "UTF-8", warn = FALSE)
  expect_true(any(grepl("<DBVersion>724</DBVersion>", txt, fixed = TRUE)))
  f <- tempfile(fileext = ".lss")
  on.exit(unlink(f), add = TRUE)
  writeLines(sub("<DBVersion>724</DBVersion>", "<DBVersion>730</DBVersion>",
                 txt, fixed = TRUE), f, useBytes = TRUE)
  expect_no_warning(lss <- read_lss(f))
  expect_identical(lss$db_version, "730")
})

test_that("the release the messages name is the constant", {
  testthat::local_mocked_bindings(LSS_LIMESURVEY_VERSION = "9.9.9")
  f <- w7_version_file("800")
  on.exit(unlink(f), add = TRUE)
  w <- expect_warning(read_lss(f), class = "lssdoc_newer_dbversion")
  expect_match(w7_msg(w), "lssdoc follows LimeSurvey 9.9.9 (DBVersion 724)",
               fixed = TRUE)
  f2 <- w7_version_file(NULL)
  on.exit(unlink(f2), add = TRUE)
  w <- expect_warning(read_lss(f2), class = "lssdoc_unknown_db_version")
  expect_match(w7_msg(w), "to 724 (LimeSurvey 9.9.9)", fixed = TRUE)
})

test_that("the messages below 400 and without a DBVersion", {
  f <- w7_version_file(NULL)
  on.exit(unlink(f), add = TRUE)
  w <- expect_warning(read_lss(f), class = "lssdoc_unknown_db_version")
  expect_match(w7_msg(w), paste0(
    "lssdoc expects a DBVersion from 400 (LimeSurvey 4.0) to 724 ",
    "(LimeSurvey 7.15.0). The result may be incomplete."), fixed = TRUE)
  f2 <- w7_version_file("350")
  on.exit(unlink(f2), add = TRUE)
  e <- expect_error(read_lss(f2), class = "lssdoc_unsupported_db_version")
  expect_match(w7_msg(e), paste0(
    "lssdoc needs DBVersion 400 or later, the files of LimeSurvey 4.0 ",
    "and newer."), fixed = TRUE)
  expect_match(w7_msg(e), paste0(
    "Import the survey into a recent LimeSurvey, export it again, then ",
    "retry."), fixed = TRUE)
})

# ---- what write_lss() writes ---------------------------------------------------

test_that("a written ranking stores its items as subquestions of type R", {
  file <- w7_write(w7_spec())
  on.exit(unlink(file), add = TRUE)
  expect_no_warning(lss <- read_lss(file))
  qid <- function(code) lss$questions$qid[lss$questions$title == code]
  rk <- qid("rk")
  expect_false(any(lss$answers$qid == rk))
  sq <- lss$subquestions[lss$subquestions$parent_qid == rk, , drop = FALSE]
  expect_identical(sq$title, c("1", "2", "3"))
  expect_identical(unique(sq$type), "R")
  expect_identical(unique(sq$relevance), "1")
  expect_identical(unique(sq$scale_id), "0")
  expect_identical(unique(sq$mandatory), "N")
  expect_identical(sq$question_order, c("1", "2", "3"))
  # The texts of the items in question_l10ns, in both languages.
  l10 <- lss$question_l10ns[lss$question_l10ns$qid %in% sq$qid, , drop = FALSE]
  expect_identical(nrow(l10), 6L)
  expect_setequal(l10$question[l10$language == "fr"],
                  c("Pommes", "Pain", "Fromage"))
  expect_setequal(l10$question[l10$language == "en"],
                  c("Apples", "Bread", "Cheese"))
  # The multiple choice keeps its subquestions, the list its answers.
  mc <- lss$subquestions[lss$subquestions$parent_qid == qid("mc"), ]
  expect_identical(unique(mc$type), "M")
  expect_identical(sum(lss$answers$qid == qid("ls")), 2L)
  # Every qid is its own.
  expect_false(anyDuplicated(c(lss$questions$qid, lss$subquestions$qid)) > 0)
  # The model reads the items from the subquestions.
  m <- lss_model(lss, w7_langs)
  q <- m$groups[[1]]$questions[[1]]
  expect_identical(vapply(q$subquestions, function(s) s$code, ""),
                   c("1", "2", "3"))
})

test_that("the surveys row has the fields of LimeSurvey 7.14.0", {
  file <- w7_write(w7_spec())
  on.exit(unlink(file), add = TRUE)
  sv <- read_lss(file)$surveys
  n <- names(sv)
  expect_false(any(c("nokeyboard", "othersettings", "welcome_image") %in% n))
  expect_identical(
    unname(unlist(sv[1, c("showregisterpolicy", "showtokenpolicy",
                          "preselectnoanswer", "savequotaexit", "code")])),
    c("I", "I", "I", "N", "")
  )
  # Each new field sits among its neighbours of the 7.14.0 table.
  at <- function(x) match(x, n)
  expect_identical(at("savequotaexit"), at("refurl") + 1L)
  expect_identical(at("showsurveypolicynotice"), at("savequotaexit") + 1L)
  expect_identical(at("showregisterpolicy"), at("showsurveypolicynotice") + 1L)
  expect_identical(at("showtokenpolicy"), at("showregisterpolicy") + 1L)
  expect_identical(at("publicstatistics"), at("showtokenpolicy") + 1L)
  expect_identical(at("preselectnoanswer"), at("shownoanswer") + 1L)
  expect_identical(at("showqnumcode"), at("preselectnoanswer") + 1L)
  expect_identical(at("code"), at("lastmodified") + 1L)
  expect_identical(at("startdate"), at("code") + 1L)
})

test_that("the internal title (code) is written and read back", {
  # Without it, the field is listed and its cell holds no value, as the
  # other NULL columns of the table (`expires`, `startdate`).
  file <- w7_write(w7_spec())
  on.exit(unlink(file), add = TRUE)
  doc <- xml2::read_xml(file)
  cell <- xml2::xml_find_all(doc, "/document/surveys/rows/row/code")
  expect_length(cell, 1L)
  expect_identical(xml2::xml_text(cell), "")
  expect_identical(read_lss(file)$surveys$code, "")
  # With it, the value is written once, in the surveys row.
  file2 <- w7_write(w7_spec(), settings = list(code = "INT-01"))
  on.exit(unlink(file2), add = TRUE)
  doc2 <- xml2::read_xml(file2)
  expect_identical(
    xml2::xml_text(xml2::xml_find_all(doc2, "/document/surveys/rows/row/code")),
    "INT-01")
  expect_identical(read_lss(file2)$surveys$code, "INT-01")
})

test_that("a field 7.14.0 does not have is an unknown setting", {
  expect_error(write_lss(w7_spec(), tempfile(fileext = ".lss"),
                         settings = list(nokeyboard = "Y")),
               class = "lssdoc_bad_settings")
  expect_error(write_lss(w7_spec(), tempfile(fileext = ".lss"),
                         settings = list(othersettings = "")),
               class = "lssdoc_bad_settings")
  file <- w7_write(w7_spec(), settings = list(savequotaexit = "Y"))
  on.exit(unlink(file), add = TRUE)
  expect_identical(read_lss(file)$surveys$savequotaexit, "Y")
})

# ---- round trips ---------------------------------------------------------------

test_that("a spec with a ranking survives write -> read -> convert", {
  for (attrs in list(NULL, list(subquestion_order = "random"))) {
    spec <- w7_spec(attrs)
    file <- w7_write(spec)
    expect_no_warning(lss <- read_lss(file))
    back <- suppressWarnings(as_lss_spec(lss))
    expect_identical(canonical_spec(back), canonical_spec(spec))
    unlink(file)
  }
})

# The ranking of rk_xml() in `form`, converted, without the follow-up
# question's condition on a rank (the spec cannot express it).
w7_rk_spec <- function(form, attrs = list()) {
  lss <- rk_lss(form, attrs = attrs, nxt_relevance = "1")
  suppressWarnings(as_lss_spec(lss))$groups[[1]]$questions[[1]]
}

test_that("a ranking converts to the same spec from its three forms", {
  ref <- w7_rk_spec("answers")
  expect_identical(ref$kind, "ranking")
  expect_identical(vapply(ref$options, function(o) o$code, ""),
                   c("A", "B", "C"))
  for (form in c("R", "T")) {
    expect_identical(w7_rk_spec(form), ref, info = form)
  }
})

test_that("the order of a converted ranking is handed as subquestion_order", {
  skip_on_cran()
  attrs_of <- function(q) q$attributes
  ord <- function(x) list(subquestion_order = x)
  # The answer_order of a ranking stored as answer options becomes its
  # subquestion_order.
  expect_identical(attrs_of(w7_rk_spec("answers", list(
    c("answer_order", "alphabetical")))), ord("alphabetical"))
  for (form in c("answers", "R", "T")) {
    expect_identical(attrs_of(w7_rk_spec(form, list(
      c("subquestion_order", "alphabetical")))), ord("alphabetical"),
      info = form)
    # random_order 1 is the order random, and is not passed on.
    expect_identical(attrs_of(w7_rk_spec(form, list(c("random_order", "1")))),
                     ord("random"), info = form)
    expect_null(attrs_of(w7_rk_spec(form, list(c("random_order", "0")))),
                info = form)
    # random_order 1 wins over a subquestion_order, as in the
    # SortingStrategy of LimeSurvey 7.14.0. random_order 0 leaves it.
    expect_identical(attrs_of(w7_rk_spec(form, list(
      c("subquestion_order", "alphabetical"), c("random_order", "1")))),
      ord("random"), info = form)
    expect_identical(attrs_of(w7_rk_spec(form, list(
      c("subquestion_order", "alphabetical"), c("random_order", "0")))),
      ord("alphabetical"), info = form)
    # An empty subquestion_order is no order.
    expect_null(attrs_of(w7_rk_spec(form, list(
      c("subquestion_order", "")))), info = form)
  }
  # An answer_order left on a ranking stored as subquestions is not passed
  # on: LimeSurvey 7.14.0 does not read it.
  for (form in c("R", "T")) {
    expect_null(attrs_of(w7_rk_spec(form, list(
      c("answer_order", "alphabetical")))), info = form)
  }
  # The attributes of another kind are not touched.
  spec <- w7_spec()
  spec$groups[[1]]$questions[[3]]$attributes <- list(answer_order = "random",
                                                     random_order = "1")
  file <- w7_write(spec)
  on.exit(unlink(file), add = TRUE)
  back <- suppressWarnings(as_lss_spec(read_lss(file)))
  expect_identical(back$groups[[1]]$questions[[3]]$attributes,
                   list(answer_order = "random", random_order = "1"))
})

# ---- the map option of a short text -------------------------------------------

test_that("a short text with the map option converts and writes as a short text", {
  spec <- lss_spec(
    title = "Map", languages = "en",
    groups = list(list(title = "G", questions = list(
      list(code = "loc", kind = "shorttext", text = "Where?",
           attributes = list(location_mapservice = "100"))
    )))
  )
  file <- w7_write(spec)
  on.exit(unlink(file), add = TRUE)
  lss <- read_lss(file)
  # Still a short text in the tables of the object...
  expect_identical(lss$questions$type, "S")
  # ... which the model reads as a map question.
  expect_identical(lss_model(lss)$groups[[1]]$questions[[1]]$type, "J")
  res <- lss_convert_spec(lss)
  q <- res$spec$groups[[1]]$questions[[1]]
  expect_identical(q$kind, "shorttext")
  expect_identical(q$attributes$location_mapservice, "100")
  expect_identical(nrow(res$unconvertible), 0L)
})

# ---- the demo survey -------------------------------------------------------------

test_that("the demo ranking reads the same after convert -> write -> read", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  demo <- demo_lss()
  spec <- suppressWarnings(as_lss_spec(demo, strict = FALSE))
  file <- w7_write(spec)
  on.exit(unlink(file), add = TRUE)
  expect_no_warning(again <- read_lss(file))
  # The rows of the ranking in the table layout: its parent row, its rank
  # rows and its items, without the No column (the converted survey keeps
  # fewer questions, so its numbers differ).
  block <- function(lss, key = NULL) {
    grid <- parity_table_grid(parity_render(lss, "table", key = key))
    first <- which(grid[, "Variable"] == "devicerank[1]")
    heads <- which(grid[, "Field"] %in% c("Question", "Group"))
    start <- max(heads[heads < first])
    nxt <- heads[heads > first]
    end <- if (length(nxt)) nxt[1] - 1L else nrow(grid)
    grid[start:end, setdiff(colnames(grid), "No"), drop = FALSE]
  }
  expect_identical(block(again), block(demo, key = "demo"))
})
