test_that("read_lss validates its path argument", {
  expect_error(read_lss(123), class = "lssdoc_bad_path")
  expect_error(read_lss(c("a", "b")), class = "lssdoc_bad_path")
})

test_that("read_lss errors on a missing file", {
  expect_error(
    read_lss(tempfile(fileext = ".lss")),
    class = "lssdoc_file_not_found"
  )
})

test_that("read_lss errors on invalid XML", {
  bad <- tempfile(fileext = ".lss")
  writeLines("this is not xml <<<", bad)
  expect_error(read_lss(bad), class = "lssdoc_invalid_xml")
})

test_that("read_lss rejects an empty file without crashing", {
  # The XML pre-validation must catch a non-XML (here empty) file before it
  # reaches libxml2, which on some platforms aborts the session rather than
  # raising a catchable error.
  empty <- tempfile(fileext = ".lss")
  file.create(empty)
  on.exit(unlink(empty), add = TRUE)
  expect_error(read_lss(empty), class = "lssdoc_invalid_xml")
})

test_that("read_lss rejects bytes that are not valid UTF-8", {
  # Starts with "<" so the byte pre-check passes; the 0xFF 0xFE pair in the
  # middle is not valid UTF-8, so the file is refused before parsing.
  f <- tempfile(fileext = ".lss")
  on.exit(unlink(f), add = TRUE)
  writeBin(
    c(charToRaw("<document>"), as.raw(c(0xFF, 0xFE)), charToRaw("</document>")),
    f
  )
  expect_error(read_lss(f), class = "lssdoc_invalid_xml")
})

test_that("read_lss transcodes a UTF-16 export instead of choking on it", {
  xml <- paste0(
    "<document><LimeSurveyDocType>Survey</LimeSurveyDocType>",
    "<DBVersion>700</DBVersion>",
    "<languages><language>en</language></languages></document>"
  )
  body <- iconv(xml, from = "UTF-8", to = "UTF-16LE", toRaw = TRUE)[[1]]
  skip_if(is.null(body), "iconv() has no UTF-16LE converter here")

  f <- tempfile(fileext = ".lss")
  on.exit(unlink(f), add = TRUE)
  writeBin(c(as.raw(c(0xFF, 0xFE)), body), f)   # UTF-16LE BOM

  lss <- read_lss(f)
  expect_s3_class(lss, "lss")
  expect_identical(lss$languages, "en")
  expect_identical(lss$doc_type, "Survey")
})

test_that("a truncated export is refused, never left to libxml2", {
  # The first 2000 bytes of a real export: well-formed prefix, no closing
  # </document>. libxml2 would raise a fatal parse error (on some
  # toolchains an uncatchable one), so read_lss() must refuse it in R.
  src <- system.file("extdata", "demo_survey.lss", package = "lssdoc")
  skip_if_not(file.exists(src))

  f <- tempfile(fileext = ".lss")
  on.exit(unlink(f), add = TRUE)
  writeBin(readBin(src, what = "raw", n = 2000L), f)

  expect_error(read_lss(f), class = "lssdoc_invalid_xml")
})

test_that("read_lss rejects XML whose root is not <document>", {
  f <- tempfile(fileext = ".lss")
  on.exit(unlink(f), add = TRUE)
  writeLines("<survey><document>x</document></survey>", f)
  expect_error(read_lss(f), class = "lssdoc_invalid_xml")
})

test_that("read_lss rejects a document without LimeSurveyDocType", {
  f <- tempfile(fileext = ".lss")
  on.exit(unlink(f), add = TRUE)
  writeLines("<document><DBVersion>700</DBVersion></document>", f)
  expect_error(read_lss(f), class = "lssdoc_invalid_xml")
})

test_that("the bundled surveys keep their structure counts", {
  # Guards the encoding/parse rework: same tree, same counts, both files.
  counts <- function(path) {
    lss <- read_lss(path)
    c(
      languages = length(lss$languages),
      groups = nrow(lss$groups),
      questions = nrow(lss$questions),
      subquestions = nrow(lss$subquestions),
      answers = nrow(lss$answers)
    )
  }
  demo <- system.file("extdata", "demo_survey.lss", package = "lssdoc")
  audit <- system.file("extdata", "audit_demo.lss", package = "lssdoc")
  skip_if_not(file.exists(demo) && file.exists(audit))

  expect_identical(
    counts(demo),
    c(languages = 4L, groups = 6L, questions = 48L,
      subquestions = 63L, answers = 60L)
  )
  expect_identical(
    counts(audit),
    c(languages = 2L, groups = 2L, questions = 8L,
      subquestions = 3L, answers = 5L)
  )
})

test_that("read_lss rejects XML that is not a survey export", {
  not_survey <- tempfile(fileext = ".lss")
  writeLines(
    "<document><LimeSurveyDocType>Token</LimeSurveyDocType></document>",
    not_survey
  )
  expect_error(read_lss(not_survey), class = "lssdoc_not_a_survey")
})

test_that("read_lss reads the bundled demo survey", {
  path <- system.file("extdata", "demo_survey.lss", package = "lssdoc")
  skip_if_not(file.exists(path))
  lss <- lss_cached(path)

  expect_s3_class(lss, "lss")
  expect_identical(lss$languages, c("en", "de", "es", "fr"))
  expect_identical(lss$base_language, "fr")
  expect_identical(lss$doc_type, "Survey")

  expect_identical(nrow(lss$groups), 6L)
  expect_identical(nrow(lss$questions), 48L)
  expect_identical(nrow(lss$subquestions), 63L)
  expect_identical(nrow(lss$answers), 60L)
})

test_that("read_lss keeps localized text and distinguishes empty from absent", {
  path <- system.file("extdata", "demo_survey.lss", package = "lssdoc")
  skip_if_not(file.exists(path))
  lss <- lss_cached(path)

  expect_setequal(unique(lss$question_l10ns$language), c("en", "de", "es", "fr"))
  expect_true(all(c("question", "help") %in% names(lss$question_l10ns)))
  expect_true(any(nzchar(lss$question_l10ns$question)))

  # A present-but-empty <help/> reads as "", never NA.
  expect_false(anyNA(lss$question_l10ns$help))
})

test_that("DBVersion < 400 is rejected with a classed error", {
  tmp <- tempfile(fileext = ".lss")
  on.exit(unlink(tmp), add = TRUE)
  writeLines(c(
    '<?xml version="1.0" encoding="UTF-8"?>',
    "<document>",
    "<LimeSurveyDocType>Survey</LimeSurveyDocType>",
    "<DBVersion>350</DBVersion>",
    "<languages><language>en</language></languages>",
    "</document>"
  ), tmp)

  expect_error(read_lss(tmp), class = "lssdoc_unsupported_db_version")
})

test_that("DBVersion >= 800 emits a warning but parses", {
  tmp <- tempfile(fileext = ".lss")
  on.exit(unlink(tmp), add = TRUE)
  writeLines(c(
    '<?xml version="1.0" encoding="UTF-8"?>',
    "<document>",
    "<LimeSurveyDocType>Survey</LimeSurveyDocType>",
    "<DBVersion>800</DBVersion>",
    "<languages><language>en</language></languages>",
    "</document>"
  ), tmp)

  # `expect_warning(...)` returns the warning, not the function result --
  # assign with `<-` inside the expression so we can inspect both.
  expect_warning(
    out <- read_lss(tmp),
    class = "lssdoc_untested_db_version"
  )
  expect_s3_class(out, "lss")
  expect_identical(out$db_version, "800")
})

test_that("a missing DBVersion is warned about but parses", {
  tmp <- tempfile(fileext = ".lss")
  on.exit(unlink(tmp), add = TRUE)
  writeLines(c(
    '<?xml version="1.0" encoding="UTF-8"?>',
    "<document>",
    "<LimeSurveyDocType>Survey</LimeSurveyDocType>",
    "<languages><language>en</language></languages>",
    "</document>"
  ), tmp)

  expect_warning(read_lss(tmp), class = "lssdoc_unknown_db_version")
})

# ---- the remaining decoding paths --------------------------------------------

test_that("read_lss transcodes a big-endian UTF-16 export", {
  xml <- paste0(
    "<document><LimeSurveyDocType>Survey</LimeSurveyDocType>",
    "<DBVersion>700</DBVersion>",
    "<languages><language>en</language></languages></document>"
  )
  body <- iconv(xml, from = "UTF-8", to = "UTF-16BE", toRaw = TRUE)[[1]]
  skip_if(is.null(body), "iconv() has no UTF-16BE converter here")

  f <- tempfile(fileext = ".lss")
  on.exit(unlink(f), add = TRUE)
  writeBin(c(as.raw(c(0xFE, 0xFF)), body), f)   # UTF-16BE BOM

  lss <- read_lss(f)
  expect_s3_class(lss, "lss")
  expect_identical(lss$languages, "en")
})

test_that("a UTF-16 body that cannot be converted is refused", {
  # A UTF-16LE BOM followed by an odd number of bytes: the last code unit is
  # truncated, so `iconv()` returns NA and the file is refused as invalid XML
  # rather than handed to libxml2 half-decoded.
  f <- tempfile(fileext = ".lss")
  on.exit(unlink(f), add = TRUE)
  writeBin(as.raw(c(0xFF, 0xFE, 0x3C, 0x00, 0x64)), f)
  expect_error(read_lss(f), class = "lssdoc_invalid_xml")
})

test_that("a parser that fails or returns no document is refused, not trusted", {
  # Both branches are unreachable from a file that passed the byte and
  # structural gates above, and both must stay: libxml2 is a C library and
  # `RECOVER` is a request, not a promise. Mocking the parser is the only way
  # to exercise what happens when it does not keep it.
  f <- tempfile(fileext = ".lss")
  on.exit(unlink(f), add = TRUE)
  writeLines(c("<document>",
               "<LimeSurveyDocType>Survey</LimeSurveyDocType>",
               "<DBVersion>700</DBVersion>",
               "<languages><language>en</language></languages>",
               "</document>"), f)

  local({
    testthat::local_mocked_bindings(
      read_xml = function(...) stop("libxml2 gave up"),
      .package = "xml2"
    )
    expect_error(read_lss(f), class = "lssdoc_invalid_xml")
  })

  local({
    testthat::local_mocked_bindings(
      read_xml = function(...) NULL,
      .package = "xml2"
    )
    expect_error(read_lss(f), class = "lssdoc_invalid_xml")
  })
})

test_that("the demo survey has a condition on a group, a question and subquestions", {
  lss <- read_lss(system.file("extdata", "demo_survey.lss", package = "lssdoc"))
  set <- function(x) !is.na(x) & nzchar(trimws(x)) & trimws(x) != "1"
  # Group 3, in the order of the groups.
  g <- lss$groups[order(as.integer(lss$groups$group_order)), , drop = FALSE]
  expect_identical(which(set(g$grelevance)), 3L)
  expect_identical(g$grelevance[3], "age >= 18")
  # The question workhours.
  q <- lss$questions
  expect_identical(q$title[set(q$relevance)], "workhours")
  expect_identical(q$relevance[q$title == "workhours"], "workstatus == \"1\"")
  # The subquestions WORK and STUD of weeklyhours.
  s <- lss$subquestions
  hit <- s[set(s$relevance), , drop = FALSE]
  expect_identical(unique(hit$parent_qid),
                   q$qid[q$title == "weeklyhours"])
  expect_identical(stats::setNames(hit$relevance, hit$title),
                   c(WORK = "workstatus == \"1\"", STUD = "workstatus == \"3\""))
})
