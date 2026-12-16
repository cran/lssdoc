# The assessments of a survey: the section `assessments` of the file, the
# scores and rules of the model, and the section "Assessments" of
# render_documentation().

# The demo cut to five questions, with assessments on, scores on a single
# choice (respondentrole, its first option 2), on a dual-scale array
# (trustinstitutions) and on a multiple choice (nationality, CH set to 3, the
# others without the attribute), a single choice whose options all score 0
# (healthself) and two rules: a group rule (id 2, on the group of
# trustinstitutions, named in French only, a message in English only) and a
# total rule (id 10, HTML in its English message).
as_lss <- function() {
  hit <- lss_fixture_cache[["assess"]]
  if (!is.null(hit)) return(hit)
  lss <- demo_lss()
  qid <- function(code) lss$questions$qid[lss$questions$title == code]
  ans <- lss$answers
  rr <- which(ans$qid == qid("respondentrole"))
  rr <- rr[order(as.integer(ans$sortorder[rr]))]
  ans$assessment_value[rr[1]] <- "2"
  ti <- ans$qid == qid("trustinstitutions")
  ans$assessment_value[ti] <- c("1", "2", "3", "0", "0", "5")[
    match(ans$sortorder[ti], as.character(0:5))
  ]
  lss$answers <- ans
  ch <- lss$subquestions$qid[lss$subquestions$parent_qid == qid("nationality") &
                               lss$subquestions$title == "CH"]
  qa <- lss$question_attributes
  lss$question_attributes <- rbind(qa, data.frame(
    qid = ch, attribute = "assessment_value", value = "3", language = "",
    stringsAsFactors = FALSE
  ))
  lss$surveys$assessments <- "Y"
  gid <- lss$questions$gid[lss$questions$title == "trustinstitutions"]
  lss$assessments <- data.frame(
    id = c("10", "10", "2", "2"), sid = lss$surveys$sid,
    scope = c("T", "T", "G", "G"), gid = c("0", "0", gid, gid),
    name = c("Overall", "Global", "", "Confiance"),
    minimum = c("0", "0", "5", "5"), maximum = c("10", "10", "20", "20"),
    message = c("<p>Your total is <b>{TOTAL}</b>.</p>", "Votre total : {TOTAL}",
                "High trust", ""),
    language = c("en", "fr", "en", "fr"),
    stringsAsFactors = FALSE
  )
  lss$questions <- lss$questions[lss$questions$title %in% c(
    "respondentrole", "nationality", "healthself", "trustinstitutions", "age"
  ), , drop = FALSE]
  lss_fixture_cache[["assess"]] <- lss
  lss
}

as_theme <- function(lang = "en") {
  th <- lss_render_theme()
  th$chrome <- lss_chrome_strings(lang)
  th
}

as_question <- function(m, code) {
  for (g in m$groups) {
    for (q in g$questions) if (identical(q$code, code)) return(q)
  }
  NULL
}

# The scores the fixture expects, in the order of the questionnaire.
as_expected_scores <- function(m) {
  rr <- as_question(m, "respondentrole")
  codes <- vapply(rr$answers, function(a) a$code, "")
  c(
    respondentrole = paste(sprintf("%s = %s", codes,
                                   c("2", rep("0", length(codes) - 1L))),
                           collapse = ", "),
    nationality = "CH = 3, FR = 1, DE = 1, IT = 1",
    trustinstitutions = paste0("scale 1: L = 1, M = 2, H = 3\n",
                               "scale 2: L = 0, M = 0, H = 5")
  )
}

# ---- reading --------------------------------------------------------------

test_that("read_lss() gives the rules as a data frame of nine columns", {
  lss <- demo_lss()
  expect_s3_class(lss$assessments, "data.frame")
  expect_identical(names(lss$assessments), LSS_ASSESSMENT_COLS)
  expect_identical(nrow(lss$assessments), 0L)
  xml <- xml2::read_xml(paste0(
    "<document><assessments><fields><fieldname>id</fieldname>",
    "<fieldname>scope</fieldname><fieldname>name</fieldname>",
    "<fieldname>language</fieldname><fieldname>extra</fieldname></fields>",
    "<rows><row><id>1</id><scope>T</scope><name>Low</name>",
    "<language>en</language><extra>x</extra></row>",
    "<row><id>1</id><scope>T</scope><name>Bas</name>",
    "<language>fr</language></row></rows></assessments></document>"
  ))
  tab <- lss_assessments(xml)
  expect_identical(names(tab), LSS_ASSESSMENT_COLS)
  expect_identical(tab$name, c("Low", "Bas"))
  expect_identical(tab$minimum, c(NA_character_, NA_character_))
  empty <- lss_assessments(xml2::read_xml("<document/>"))
  expect_identical(names(empty), LSS_ASSESSMENT_COLS)
  expect_identical(nrow(empty), 0L)
})

# ---- the model ------------------------------------------------------------

test_that("the score of an option of a multiple choice is 1 unless set", {
  expect_identical(lss_option_score(NULL), "1")
  attrs <- data.frame(attribute = c("other", "assessment_value"),
                      value = c("x", " 4 "), stringsAsFactors = FALSE)
  expect_identical(lss_option_score(attrs), "4")
  attrs$value[2] <- ""
  expect_identical(lss_option_score(attrs), "1")
})

test_that("the model keeps the scores and the rules", {
  m <- lss_model(as_lss(), c("en", "fr"))
  rr <- as_question(m, "respondentrole")
  expect_identical(rr$answers[[1]]$assessment_value, "2")
  nat <- as_question(m, "nationality")
  expect_identical(
    vapply(nat$subquestions, function(s) s$assessment_value, ""),
    c("3", "1", "1", "1")
  )
  expect_length(m$assessments, 2L)
  expect_identical(vapply(m$assessments, function(r) r$id, ""), c("2", "10"))
  r2 <- m$assessments[[1]]
  expect_identical(r2$scope, "G")
  expect_identical(r2$names, list(en = "", fr = "Confiance"))
  expect_identical(r2$messages, list(en = "High trust", fr = ""))
  expect_identical(m$assessments[[2]]$maximum, "10")
  # A file without the column or the section reads as before.
  lss <- as_lss()
  lss$answers$assessment_value <- NULL
  lss$assessments <- NULL
  m0 <- lss_model(lss, "en")
  expect_identical(
    as_question(m0, "respondentrole")$answers[[1]]$assessment_value,
    NA_character_
  )
  expect_identical(m0$assessments, list())
  expect_false(lss_assessments_present(m0))
  # The multiple choice keeps its scores, the other questions have none.
  expect_identical(lss_assessment_score_rows(m0, as_theme())$question,
                   "nationality")
})

# ---- the rows of the section ----------------------------------------------

test_that("the rows of the rules", {
  m <- lss_model(as_lss(), c("en", "fr"))
  rows <- lss_assessment_rule_rows(m, as_theme())
  gi <- which(vapply(m$groups, function(g) {
    any(vapply(g$questions, function(q) q$code == "trustinstitutions", NA))
  }, NA))
  title <- lss_group_title(m$groups[[gi]], c("en", "fr"))
  expect_identical(rows$rule, c("Confiance", "Overall"))
  expect_identical(rows$scope, c(paste("Group", title), "Whole survey"))
  expect_identical(rows$total, c("5 to 20", "0 to 10"))
  expect_identical(rows$messages[[1]], c(en = "High trust"))
  expect_identical(rows$messages[[2]],
                   c(en = "Your total is {TOTAL} .",
                     fr = "Votre total : {TOTAL}"))
  fr <- lss_assessment_rule_rows(m, as_theme("fr"))
  expect_identical(fr$total, c("de 5 \u00E0 20", "de 0 \u00E0 10"))
  expect_identical(fr$scope[2], "Tout le questionnaire")
})

test_that("the rows of the scores", {
  m <- lss_model(as_lss(), c("en", "fr"))
  rows <- lss_assessment_score_rows(m, as_theme())
  exp <- as_expected_scores(m)
  expect_identical(rows$question, names(exp))
  expect_identical(rows$scores, unname(exp))
  # healthself, whose options all score 0, and age, which has no scores,
  # are left out.
  expect_false(any(c("healthself", "age") %in% rows$question))
  fr <- lss_assessment_score_rows(m, as_theme("fr"))
  expect_identical(fr$scores[3], paste0(
    "\u00E9chelle 1\u00A0: L = 1, M = 2, H = 3\n",
    "\u00E9chelle 2\u00A0: L = 0, M = 0, H = 5"
  ))
})

test_that("the note follows the setting assessments", {
  th <- as_theme()
  lss <- as_lss()
  expect_identical(lss_assessment_note(lss, th), th$chrome$assess_note_on)
  lss$surveys$assessments <- "N"
  expect_identical(lss_assessment_note(lss, th), th$chrome$assess_note_off)
  lss$surveys$assessments <- "I"
  expect_identical(lss_assessment_note(lss, th), th$chrome$assess_note_inherit)
  lss$surveys$assessments <- NA_character_
  expect_identical(lss_assessment_note(lss, th), th$chrome$assess_note_inherit)
  lss$surveys$assessments <- NULL
  expect_identical(lss_assessment_note(lss, th), th$chrome$assess_note_inherit)
})

# ---- the section in a document --------------------------------------------

test_that("the table of contents links to the section", {
  skip_if_not_installed("officer")
  m <- lss_model(as_lss(), c("en", "fr"))
  th <- as_theme()
  out <- tempfile(fileext = ".docx")
  dir <- tempfile()
  on.exit(unlink(c(out, dir), recursive = TRUE), add = TRUE)
  toc <- function(on) {
    doc <- lss_render_toc(officer::read_docx(), m, th,
                          sections = list(quotas = TRUE, assessments = on,
                                          index = TRUE))
    print(doc, target = out)
    unlink(dir, recursive = TRUE)
    utils::unzip(out, exdir = dir)
    xml <- xml2::read_xml(file.path(dir, "word", "document.xml"))
    rels <- xml2::xml_ns_strip(xml2::read_xml(
      file.path(dir, "word", "_rels", "document.xml.rels")
    ))
    rel <- xml2::xml_find_all(rels, "//Relationship")
    target <- stats::setNames(xml2::xml_attr(rel, "Target"),
                              xml2::xml_attr(rel, "Id"))
    ns <- c(parity_w,
            r = paste0("http://schemas.openxmlformats.org/",
                       "officeDocument/2006/relationships"))
    links <- xml2::xml_find_all(xml, "//w:hyperlink[@r:id]", ns)
    stats::setNames(unname(target[xml2::xml_attr(links, "r:id", ns)]),
                    xml2::xml_text(links))
  }
  on <- toc(TRUE)
  expect_identical(on[["Assessments"]], "#lssdoc_section_assessments")
  # After the quotas, before the variable index.
  at <- match(c("Quotas", "Assessments", "Variable index"), names(on))
  expect_false(anyNA(at))
  expect_identical(order(at), 1:3)
  expect_false("Assessments" %in% names(toc(FALSE)))
})

test_that("the entry of the section takes a page number as the others do", {
  skip_if_not_installed("officer")
  m <- lss_model(as_lss(), c("en", "fr"))
  out <- tempfile(fileext = ".docx")
  dir <- tempfile()
  on.exit(unlink(c(out, dir), recursive = TRUE), add = TRUE)
  doc <- lss_render_toc(officer::read_docx(), m, as_theme(),
                        sections = list(quotas = TRUE, assessments = TRUE,
                                        index = TRUE),
                        page_numbers = TRUE)
  print(doc, target = out)
  utils::unzip(out, exdir = dir)
  xml <- xml2::read_xml(file.path(dir, "word", "document.xml"))
  instr <- xml2::xml_text(xml2::xml_find_all(xml, "//w:instrText", parity_w))
  expect_true(any(grepl(lss_section_bookmark("assessments"), instr,
                        fixed = TRUE)))
})

as_section_text <- function(doc) {
  w <- parity_w
  kids <- xml2::xml_find_all(doc$xml, "/w:document/w:body/*", w)
  marks <- vapply(kids, function(k) {
    b <- xml2::xml_find_first(k, ".//w:bookmarkStart", w)
    if (inherits(b, "xml_missing")) NA_character_ else xml2::xml_attr(b, "name")
  }, character(1))
  from <- which(marks %in% lss_section_bookmark("assessments"))
  to <- which(marks %in% lss_section_bookmark("index"))
  list(from = from, to = to, kids = kids)
}

for (template in c("cards", "table")) {
  test_that(paste("the section Assessments in the", template, "layout"), {
    skip_on_cran()
    skip_if_not_installed("officer")
    skip_if_not_installed("flextable")
    lss <- as_lss()
    doc <- parity_render(lss, template, key = "assess")
    sec <- as_section_text(doc)
    expect_length(sec$from, 1L)
    expect_length(sec$to, 1L)
    expect_true(sec$from < sec$to)
    texts <- vapply(sec$kids[sec$from:(sec$to - 1L)], parity_node_text, "")
    expect_identical(texts[1], "Assessments")
    chrome <- lss_chrome_strings("en")
    expect_true(chrome$assess_note_on %in% texts)
    # The entry of the table of contents (its target: the test below).
    links <- xml2::xml_find_all(doc$xml, "//w:hyperlink", parity_w)
    expect_identical(sum(xml2::xml_text(links) == "Assessments"),
                     1L)
    # The rules, then the scores.
    rules <- Filter(function(t) identical(t[[1]], c("Rule", "Scope", "Total",
                                                     "Message")), doc$tables)
    expect_length(rules, 1L)
    rules <- rules[[1]]
    expect_length(rules, 3L)
    expect_identical(rules[[2]][1], "Confiance")
    expect_identical(rules[[2]][3], "5 to 20")
    expect_identical(rules[[2]][4], "English  High trust")
    expect_identical(rules[[3]][2], "Whole survey")
    expect_identical(rules[[3]][4], paste0(
      "English  Your total is {TOTAL} .\nFran\u00E7ais  Votre total : {TOTAL}"
    ))
    scores <- Filter(function(t) identical(t[[1]], c("Question", "Scores")),
                     doc$tables)
    expect_length(scores, 1L)
    exp <- as_expected_scores(lss_model(lss, c("en", "fr")))
    expect_identical(vapply(scores[[1]][-1L], function(r) r[1], ""), names(exp))
    expect_identical(vapply(scores[[1]][-1L], function(r) r[2], ""),
                     unname(exp))
  })
}

test_that("a survey without rules prints no section and nothing changes", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  lss <- small_lss(c("en", "fr"))
  expect_identical(nrow(lss$assessments), 0L)
  on <- parity_render(lss, "cards")
  off <- parity_render(lss, "cards", show_assessments = FALSE)
  marks <- xml2::xml_attr(
    xml2::xml_find_all(on$xml, "//w:bookmarkStart", parity_w), "name"
  )
  expect_false(lss_section_bookmark("assessments") %in% marks)
  body_text <- function(doc) {
    vapply(xml2::xml_find_all(doc$xml, "/w:document/w:body/*", parity_w),
           parity_node_text, "")
  }
  # The cover prints the time of the render to the minute, and the two
  # renders may fall on either side of a minute: the time is masked.
  no_time <- function(x) {
    if (is.list(x)) return(lapply(x, no_time))
    gsub("[0-9]{4}-[0-9]{2}-[0-9]{2} [0-9]{2}:[0-9]{2}", "<time>", x)
  }
  expect_identical(no_time(body_text(on)), no_time(body_text(off)))
  expect_identical(no_time(on$tables), no_time(off$tables))
  # show_assessments = FALSE leaves out the section of a survey with rules.
  lss$assessments <- as_lss()$assessments
  doc <- parity_render(lss, "cards", show_assessments = FALSE)
  marks <- xml2::xml_attr(
    xml2::xml_find_all(doc$xml, "//w:bookmarkStart", parity_w), "name"
  )
  expect_false(lss_section_bookmark("assessments") %in% marks)
  expect_false("Assessments" %in% body_text(doc))
})
