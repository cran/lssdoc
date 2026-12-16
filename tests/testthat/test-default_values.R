# The default values of the questions: read by read_lss() from the two forms
# a file can hold them in, kept on the questions of the model, and printed
# by both layouts of render_documentation() in a "Default value" row, where
# LimeSurvey 7.14.0 applies them (createFieldMap(),
# application/helpers/common_helper.php): a question without subquestions
# (the ranking and the file upload apart), the "Other" text of a list, a
# subquestion of the types with one answer per subquestion. A text display,
# an equation and a language switch have no field a default would fill, and
# print none. The fixtures are in helper-defaults.R.

DV_COLS <- c("qid", "sqid", "scale_id", "specialtype", "language", "value")

# ---- read_lss() ----------------------------------------------------------------

test_that("read_lss() reads the default values of the two forms into one data frame", {
  two <- dv_lss("two_tables")$defaultvalues
  one <- dv_lss("one_table")$defaultvalues
  expect_s3_class(two, "data.frame")
  expect_identical(names(two), DV_COLS)
  expect_identical(two, one)
  expect_identical(nrow(two), 12L)
  expect_identical(two$language, rep(c("en", "fr"), 6L))
  expect_identical(two$value, c("Alice", "Alice", "B", "C", "Sky", "Ciel",
                                "Y", "Y", "Y", "Y", "3", "7"))
  expect_identical(two$specialtype[two$value == "Sky"], "other")
  expect_identical(unique(two$specialtype[two$value != "Sky" &
                                             two$value != "Ciel"]), "")
  expect_identical(two$sqid[two$qid == "12"], c("21", "21", "23", "23"))
  expect_identical(unique(two$scale_id), "0")
})

test_that("a file without default values gives the empty data frame", {
  for (lss in list(dv_lss("none"), flawed_lss())) {
    dv <- lss$defaultvalues
    expect_s3_class(dv, "data.frame")
    expect_identical(names(dv), DV_COLS)
    expect_identical(nrow(dv), 0L)
    expect_true(all(vapply(dv, is.character, logical(1))))
  }
})

test_that("the demo survey reads the default answer of langhome", {
  # One row of defaultvalues and three translations: none in Spanish.
  lss <- demo_lss()
  dv <- lss$defaultvalues
  expect_identical(names(dv), DV_COLS)
  qid <- lss$questions$qid[lss$questions$title == "langhome"]
  expect_identical(dv$qid, rep(qid, 3L))
  expect_identical(dv$sqid, rep("0", 3L))
  expect_identical(dv$scale_id, rep("0", 3L))
  expect_identical(dv$specialtype, rep("", 3L))
  expect_identical(dv$language, c("en", "de", "fr"))
  expect_identical(dv$value, c("4", "2", "1"))
})

test_that("the two tables are joined on dvid, in the order of defaultvalues", {
  xml <- function(...) {
    f <- tempfile(fileext = ".lss")
    writeLines(c(
      '<?xml version="1.0" encoding="UTF-8"?>', "<document>",
      " <LimeSurveyDocType>Survey</LimeSurveyDocType>",
      " <DBVersion>722</DBVersion>", ..., "</document>"
    ), f)
    on.exit(unlink(f))
    read_lss(f)$defaultvalues
  }
  dv <- xml(
    dv_section("defaultvalues", list(
      list(dvid = "1", qid = "10", scale_id = "0", sqid = "0", specialtype = ""),
      list(dvid = "2", qid = "11", scale_id = "1", sqid = "5", specialtype = ""),
      list(dvid = "3", qid = "12", scale_id = "0", sqid = "0", specialtype = "")
    )),
    dv_section("defaultvalue_l10ns", list(
      list(id = "1", dvid = "2", language = "en", defaultvalue = "b"),
      list(id = "2", dvid = "9", language = "en", defaultvalue = "x"),
      list(id = "3", dvid = "1", language = "fr", defaultvalue = "a"),
      list(id = "4", dvid = "1", language = "en", defaultvalue = "")
    ))
  )
  # A translation of a dvid that defaultvalues does not hold is dropped, and
  # so is a row of defaultvalues without a translation (dvid 3).
  expect_identical(dv$qid, c("10", "10", "11"))
  expect_identical(dv$language, c("fr", "en", "en"))
  expect_identical(dv$value, c("a", "", "b"))
  expect_identical(dv$sqid, c("0", "0", "5"))
  expect_identical(dv$scale_id, c("0", "0", "1"))
  # A section that declares its fields and holds no row.
  dv <- xml(" <defaultvalues>", "  <fields>",
            "   <fieldname>dvid</fieldname><fieldname>qid</fieldname>",
            "  </fields>", "  <rows>", "  </rows>", " </defaultvalues>")
  expect_identical(names(dv), DV_COLS)
  expect_identical(nrow(dv), 0L)
  # The rows of the two-table form without their translations.
  dv <- xml(dv_section("defaultvalues", list(
    list(dvid = "1", qid = "10", scale_id = "0", sqid = "0", specialtype = "")
  )))
  expect_identical(names(dv), DV_COLS)
  expect_identical(nrow(dv), 0L)
  # A one-table form with a column missing: that column is NA.
  dv <- xml(dv_section("defaultvalues", list(
    list(qid = "10", sqid = "0", language = "en", defaultvalue = "z")
  )))
  expect_identical(dv$value, "z")
  expect_identical(dv$scale_id, NA_character_)
  expect_identical(dv$specialtype, NA_character_)
})

# ---- The model -----------------------------------------------------------------

test_that("the model keeps same_default and the default rows of each question", {
  m <- lss_model(dv_lss())
  qs <- m$groups[[1]]$questions
  names(qs) <- vapply(qs, function(q) q$code, "")
  expect_identical(qs$count$same_default, "1")
  expect_identical(qs$name$same_default, "0")
  expect_identical(qs$count$defaults$value, c("3", "7"))
  expect_identical(qs$pets$defaults$sqid, c("21", "21", "23", "23"))
  expect_identical(names(qs$colour$defaults), DV_COLS)
  # A question without default values has an empty table.
  m <- lss_model(dv_lss("none"))
  expect_identical(nrow(m$groups[[1]]$questions[[1]]$defaults), 0L)
})

# ---- The default of an item ----------------------------------------------------

# A question of the model of type `type` with the default rows `rows`, each
# c(sqid, specialtype, language, value).
dvt_q <- function(type, rows = list(), same = "0", other = "N",
                  subquestions = NULL) {
  dv <- if (length(rows)) {
    do.call(rbind, lapply(rows, function(r) {
      data.frame(qid = "1", sqid = r[[1]], scale_id = "0",
                 specialtype = r[[2]], language = r[[3]], value = r[[4]],
                 stringsAsFactors = FALSE)
    }))
  } else {
    NULL
  }
  list(qid = "1", code = "q", type = type, other = other, same_default = same,
       subquestions = subquestions, defaults = dv)
}
dvt_sq <- function(qid, code) list(qid = qid, code = code)
dvt_theme <- function(lang = "en") {
  th <- lss_render_theme()
  th$chrome <- lss_chrome_strings(lang)
  th
}
L2 <- c("en", "fr")

test_that("a question without subquestions takes the row of sqid 0", {
  for (type in c("5", "D", "G", "L", "!", "O", "N", "S", "T", "U", "Y",
                 "J")) {
    q <- dvt_q(type, list(c("0", "", "en", "a"), c("0", "", "fr", "b")))
    expect_identical(lss_item_default(q, L2, "en"), list(en = "a", fr = "b"),
                     info = type)
  }
  # A language without a row has none.
  q <- dvt_q("S", list(c("0", "", "en", "a")))
  expect_identical(lss_item_default(q, L2, "en"),
                   list(en = "a", fr = NA_character_))
  # A row of another subquestion or with a special type is not the
  # question's.
  q <- dvt_q("S", list(c("5", "", "en", "a"), c("0", "other", "en", "b"),
                       c("0", "comment", "en", "c")))
  expect_null(lss_item_default(q, L2, "en"))
  # An empty value, or no row, is no default.
  expect_null(lss_item_default(dvt_q("S", list(c("0", "", "en", " "))), L2, "en"))
  expect_null(lss_item_default(dvt_q("S"), L2, "en"))
  expect_null(lss_item_default(list(type = "S"), L2, "en"))
  expect_null(lss_item_default(list(defaults = dvt_q("S", list(
    c("0", "", "en", "a")))$defaults), L2, "en"))
})

test_that("the \"Other\" text of a list takes the row of the special type other", {
  rows <- list(c("0", "", "en", "A2"), c("0", "other", "en", "Sky"),
               c("0", "other", "fr", "Ciel"))
  for (type in c("L", "!")) {
    q <- dvt_q(type, rows, other = "Y")
    expect_identical(lss_item_default(q, L2, "en", other = TRUE),
                     list(en = "Sky", fr = "Ciel"), info = type)
    expect_identical(lss_item_default(q, L2, "en"),
                     list(en = "A2", fr = NA_character_), info = type)
    # Without "Other", no field takes it.
    expect_null(lss_item_default(dvt_q(type, rows), L2, "en", other = TRUE),
                info = type)
  }
  # The "Other" text of a multiple choice, of a list with comment: none.
  for (type in c("M", "P", "O")) {
    expect_null(lss_item_default(dvt_q(type, rows, other = "Y"), L2, "en",
                                 other = TRUE), info = type)
  }
})

test_that("a subquestion of the ten types takes the row of its own id", {
  rows <- list(c("5", "", "en", "x"), c("5", "", "fr", "y"),
               c("6", "", "en", "z"), c("0", "", "en", "q"))
  for (type in c("M", "P", "A", "B", "C", "E", "F", "H", "K", "Q")) {
    q <- dvt_q(type, rows)
    expect_identical(lss_item_default(q, L2, "en", sq = dvt_sq("5", "A1")),
                     list(en = "x", fr = "y"), info = type)
    expect_identical(lss_item_default(q, L2, "en", sq = dvt_sq("6", "A2")),
                     list(en = "z", fr = NA_character_), info = type)
    expect_null(lss_item_default(q, L2, "en", sq = dvt_sq("7", "A3")),
                info = type)
    # The question itself has no field of its own.
    expect_null(lss_item_default(q, L2, "en"), info = type)
  }
})

test_that("an array of numbers or of texts, a dual scale, a ranking and a file upload take none", {
  rows <- list(c("5", "", "en", "x"), c("0", "", "en", "q"),
               c("0", "other", "en", "o"))
  for (type in c(":", ";", "1", "R", "|")) {
    q <- dvt_q(type, rows, other = "Y")
    expect_null(lss_item_default(q, L2, "en"), info = type)
    expect_null(lss_item_default(q, L2, "en", sq = dvt_sq("5", "A1")),
                info = type)
    expect_null(lss_item_default(q, L2, "en", other = TRUE), info = type)
  }
})

test_that("a text display, an equation and a language switch take none", {
  # createFieldMap() gives their field the default of a question without
  # subquestions, but the respondent finds no field it would fill, and the
  # editor of LimeSurvey offers these types no default value.
  rows <- list(c("0", "", "en", "a"), c("0", "", "fr", "b"))
  for (type in c("X", "*", "I")) {
    q <- dvt_q(type, rows)
    expect_null(lss_item_default(q, L2, "en"), info = type)
    expect_null(lss_default_row(q, L2, dvt_theme(), "en"), info = type)
  }
})

test_that("same_default = 1: the value of the base language serves every language", {
  rows <- list(c("0", "", "en", "1"), c("0", "", "fr", "2"))
  q <- dvt_q("N", rows, same = "1")
  expect_identical(lss_item_default(q, L2, "en"), list(en = "1", fr = "1"))
  expect_identical(lss_item_default(q, L2, "fr"), list(en = "2", fr = "2"))
  expect_identical(lss_item_default(q, c("fr", "de"), "en"),
                   list(fr = "1", de = "1"))
  # The base language holds none: no language has one.
  q <- dvt_q("N", list(c("0", "", "fr", "2")), same = "1")
  expect_null(lss_item_default(q, L2, "en"))
  # same_default = 0: each language its own value, whatever the base.
  q <- dvt_q("N", rows, same = "0")
  expect_identical(lss_item_default(q, L2, "fr"), list(en = "1", fr = "2"))
})

test_that("the text of a multiple choice lists the options checked, then the other values", {
  ch <- lss_chrome_strings("en")
  subs <- list(dvt_sq("21", "A1"), dvt_sq("22", "A2"), dvt_sq("23", "A3"))
  rows <- list(c("21", "", "en", "Y"), c("21", "", "fr", "Y"),
               c("23", "", "en", "Y"), c("23", "", "fr", "Y"),
               c("22", "", "en", "{x > 1}"), c("0", "other", "en", "Y"))
  for (type in c("M", "P")) {
    q <- dvt_q(type, rows, subquestions = subs, other = "Y")
    expect_identical(
      lss_default_options_text(q, L2, "en", ch),
      list(en = "A1, A3: checked by default\nA2: {x > 1}",
           fr = "A1, A3: checked by default"),
      info = type
    )
  }
  # Only another value; nothing at all.
  q <- dvt_q("M", list(c("22", "", "fr", "N")), subquestions = subs)
  expect_identical(lss_default_options_text(q, L2, "en", ch),
                   list(en = NA_character_, fr = "A2: N"))
  expect_null(lss_default_options_text(dvt_q("M", subquestions = subs), L2,
                                       "en", ch))
  # The French pack writes its colons with a no-break space.
  q <- dvt_q("M", rows, subquestions = subs)
  fr <- lss_chrome_strings("fr")
  expect_identical(
    lss_default_options_text(q, "en", "en", fr)$en,
    paste0("A1, A3\u00A0: coch\u00E9 par d\u00E9faut\nA2\u00A0: {x > 1}")
  )
})

test_that("the row of a default spans the languages when they agree", {
  th <- dvt_theme()
  q <- dvt_q("S", list(c("0", "", "en", "a"), c("0", "", "fr", "a")))
  r <- lss_default_row(q, L2, th, "en")
  expect_identical(r$label, "Default value")
  expect_identical(r$kind, "default")
  expect_identical(r$texts, list(en = "a", fr = "a"))
  expect_true(r$span_note)
  q <- dvt_q("S", list(c("0", "", "en", "a"), c("0", "", "fr", "b")))
  expect_false(lss_default_row(q, L2, th, "en")$span_note)
  q <- dvt_q("S", list(c("0", "", "en", "a")))
  r <- lss_default_row(q, L2, th, "en")
  expect_false(r$span_note)
  expect_identical(r$texts, list(en = "a", fr = NA_character_))
  # A multiple choice: the text of its options.
  q <- dvt_q("M", list(c("21", "", "en", "Y"), c("21", "", "fr", "Y")),
             subquestions = list(dvt_sq("21", "A1")))
  expect_identical(lss_default_row(q, L2, th, "en")$texts,
                   list(en = "A1: checked by default",
                        fr = "A1: checked by default"))
  expect_null(lss_default_row(dvt_q("S"), L2, th, "en"))
  expect_null(lss_default_row(dvt_q("M", subquestions = list()), L2, th, "en"))
})

test_that("the strings of the default values are those of the five packs", {
  want <- list(
    item_default = c(
      en = "Default value", fr = "Valeur par d\u00E9faut", de = "Vorgabewert",
      es = "Valor por defecto", it = "Valore di default"
    ),
    default_checked_fmt = c(
      en = "%s: checked by default", fr = "%s\u00A0: coch\u00E9 par d\u00E9faut",
      de = "%s: als Vorgabe markiert", es = "%s: marcado por defecto",
      it = "%s: selezionata di default"
    )
  )
  for (key in names(want)) {
    for (lg in names(want[[key]])) {
      expect_identical(lss_chrome_strings(lg)[[key]], want[[key]][[lg]],
                       info = paste(key, lg))
    }
  }
})

# ---- The documents -------------------------------------------------------------

# Default rows added to `lss`: the values in English and in French (NA
# leaves the language out), on the question `code`, its subquestion `sq`
# (a code) or its special type.
dvr_add <- function(lss, code, en, fr = en, sq = NULL, specialtype = "") {
  qid <- lss$questions$qid[lss$questions$title == code]
  sqid <- if (is.null(sq)) {
    "0"
  } else {
    s <- lss$subquestions
    s$qid[s$parent_qid == qid & s$title == sq]
  }
  stopifnot(length(qid) == 1L, length(sqid) == 1L)
  v <- c(en = en, fr = fr)
  v <- v[!is.na(v)]
  lss$defaultvalues <- rbind(lss$defaultvalues, data.frame(
    qid = qid, sqid = sqid, scale_id = "0", specialtype = specialtype,
    language = names(v), value = unname(v), stringsAsFactors = FALSE
  ))
  lss
}

# The demo cut to the questions the tests read, with default values where
# LimeSurvey applies them and where it does not. The base language of the
# demo is French. internetpurposes becomes an array by column (type H).
dvr_lss <- function() {
  hit <- lss_fixture_cache[["defaults"]]
  if (!is.null(hit)) return(hit)
  lss <- demo_lss()
  # The demo holds a default value of its own (langhome): it is dropped,
  # so that the rows added below are the only ones the counts see.
  lss$defaultvalues <- lss$defaultvalues[0L, , drop = FALSE]
  lss <- parity_add_file_upload(lss, "idscan", "langhome",
                                c(en = "Upload a scan."))
  ip <- lss$questions$title == "internetpurposes"
  lss$questions$type[ip] <- "H"
  lss$subquestions$type[lss$subquestions$parent_qid == lss$questions$qid[ip]] <- "H"
  ed <- lss$questions$title == "education"
  lss$questions$same_default[ed] <- "1"
  # Where LimeSurvey applies them.
  lss <- dvr_add(lss, "age", "30")
  lss <- dvr_add(lss, "occupation", "Teacher", NA)
  lss <- dvr_add(lss, "respondentrole", "2", "3")
  lss <- dvr_add(lss, "respondentrole", "Volunteer", "B\u00E9n\u00E9vole",
                 specialtype = "other")
  lss <- dvr_add(lss, "education", "1", "3")
  lss <- dvr_add(lss, "height", "{if(age<b, 1, 2)}")
  lss <- dvr_add(lss, "nationality", "Y", sq = "CH")
  lss <- dvr_add(lss, "nationality", "Y", sq = "DE")
  lss <- dvr_add(lss, "nationality", "{age}", sq = "IT")
  lss <- dvr_add(lss, "eservices", "Y", sq = "BANK")
  lss <- dvr_add(lss, "loneliness", "3", sq = "COMP")
  lss <- dvr_add(lss, "lifedomains", "7", sq = "HOUS")
  lss <- dvr_add(lss, "healthbehaviours", "Y", sq = "SALT")
  lss <- dvr_add(lss, "changes12m", "I", sq = "LOAD")
  lss <- dvr_add(lss, "dailyresources", "2", sq = "MONEY")
  lss <- dvr_add(lss, "internetpurposes", "1", sq = "COMM")
  lss <- dvr_add(lss, "sleephours", "8", sq = "WEEK")
  lss <- dvr_add(lss, "weeklyhours", "<b>full</b> time", sq = "WORK")
  # Where it does not.
  lss <- dvr_add(lss, "nationality", "Elsewhere", specialtype = "other")
  lss <- dvr_add(lss, "eservices", "Nowhere", specialtype = "other")
  lss <- dvr_add(lss, "loneliness", "9")
  lss <- dvr_add(lss, "adaptability", "5", sq = "NEW")
  lss <- dvr_add(lss, "adaptability", "6")
  lss <- dvr_add(lss, "mediaquality", "abc", sq = "REL")
  lss <- dvr_add(lss, "trustinstitutions", "1", sq = "PARL")
  lss <- dvr_add(lss, "devicerank", "SP", sq = "SP")
  lss <- dvr_add(lss, "devicerank", "PC")
  lss <- dvr_add(lss, "idscan", "file.pdf")
  # A text display and an equation: no field a default would fill.
  lss <- dvr_add(lss, "introtext", "Unseen")
  lss <- dvr_add(lss, "imc", "Uncomputed")
  keep <- c("age", "occupation", "respondentrole", "education", "height",
            "nationality", "eservices", "loneliness", "lifedomains",
            "healthbehaviours", "changes12m", "dailyresources",
            "internetpurposes", "sleephours", "weeklyhours", "adaptability",
            "mediaquality", "trustinstitutions", "devicerank", "idscan",
            "langhome", "introtext", "imc")
  lss$questions <- lss$questions[lss$questions$title %in% keep, , drop = FALSE]
  lss_fixture_cache[["defaults"]] <- lss
  lss
}

dvr_render <- function(template) parity_render(dvr_lss(), template, key = "defaults")
dvr_labels <- function(rows) vapply(rows, function(r) r[1], "")
# The row "Default value" of the card of `variable`, NULL without one.
dvr_card_row <- function(variable) {
  rows <- parity_card_rows(dvr_render("cards"), variable)
  hit <- Filter(function(r) identical(r[1], "Default value"), rows)
  expect_true(length(hit) <= 1L, info = variable)
  if (length(hit)) hit[[1]]
}
# The w:tc of the row labelled `label` of the card of `variable`.
dvr_card_tcs <- function(variable, label = "Default value") {
  doc <- dvr_render("cards")
  tbls <- xml2::xml_find_all(doc$xml, "/w:document/w:body/w:tbl", parity_w)
  hit <- which(vapply(doc$tables, function(t) {
    any(vapply(t, function(r) variable %in% r, logical(1)))
  }, logical(1)))
  trs <- xml2::xml_find_all(tbls[[hit[1] + 1L]], "w:tr", parity_w)
  first <- vapply(trs, function(tr) {
    parity_node_text(xml2::xml_find_first(tr, "w:tc", parity_w))
  }, "")
  xml2::xml_find_all(trs[[which(first == label)[1]]], "w:tc", parity_w)
}
dvr_grid <- function() parity_table_grid(dvr_render("table"))
# The w:tc of the body row `i` of the dense table.
dvr_table_tcs <- function(i) {
  doc <- dvr_render("table")
  tbls <- xml2::xml_find_all(doc$xml, "/w:document/w:body/w:tbl", parity_w)
  big <- which(vapply(doc$tables, function(t) {
    length(t) > 1L && length(t[[1]]) == 9L && identical(t[[1]][3], "Variable")
  }, logical(1)))
  tr <- xml2::xml_find_all(tbls[[big]], "w:tr", parity_w)[[i + 1L]]
  xml2::xml_find_all(tr, "w:tc", parity_w)
}
# The rows of the table from the row of `variable` to the next row that
# carries a variable, a question or a group.
dvr_block <- function(variable) {
  grid <- dvr_grid()
  i <- which(grid[, "Variable"] == variable)
  stopifnot(length(i) == 1L)
  nxt <- which((nzchar(grid[, "Variable"]) |
                  grid[, "Field"] %in% c("Group", "Question")) &
                 seq_len(nrow(grid)) > i)
  last <- if (length(nxt)) nxt[1] - 1L else nrow(grid)
  list(from = i, rows = grid[i:last, , drop = FALSE])
}
dvr_table_row <- function(variable) {
  b <- dvr_block(variable)
  k <- which(b$rows[, "Field"] == "Default value")
  expect_true(length(k) <= 1L, info = variable)
  if (length(k)) unname(b$rows[k, c("en", "fr")])
}

test_that("the cards print the default of a question, a subquestion and an \"Other\"", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  dv <- "Default value"
  em <- lss_render_theme()$empty_marker
  expect_identical(dvr_card_row("age"), c(dv, "30", "30"))
  expect_identical(dvr_card_row("occupation"), c(dv, "Teacher", em))
  expect_identical(dvr_card_row("respondentrole"), c(dv, "2", "3"))
  expect_identical(dvr_card_row("respondentrole[other]"),
                   c(dv, "Volunteer", "B\u00E9n\u00E9vole"))
  # same_default = 1: the value of the base language (French) in both.
  expect_identical(dvr_card_row("education"), c(dv, "3", "3"))
  # As stored: an expression, a text that looks like HTML.
  expect_identical(dvr_card_row("height"), c(dv, "{if(age<b, 1, 2)}",
                                             "{if(age<b, 1, 2)}"))
  expect_identical(dvr_card_row("weeklyhours[WORK]"),
                   c(dv, "<b>full</b> time", "<b>full</b> time"))
  # A subquestion of each type with one answer per subquestion.
  cases <- list(c("loneliness[COMP]", "3"), c("lifedomains[HOUS]", "7"),
                c("healthbehaviours[SALT]", "Y"), c("changes12m[LOAD]", "I"),
                c("dailyresources[MONEY]", "2"),
                c("internetpurposes[COMM]", "1"), c("sleephours[WEEK]", "8"))
  for (cs in cases) {
    expect_identical(dvr_card_row(cs[1]), c(dv, cs[2], cs[2]), info = cs[1])
  }
  # The other subquestions of these questions have none.
  for (v in c("loneliness[ISOL]", "lifedomains[FIN]", "sleephours[WKND]",
              "weeklyhours[STUD]", "internetpurposes[INFO]")) {
    expect_null(dvr_card_row(v), info = v)
  }
})

test_that("the cards print no default where no field takes one", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  for (v in c("adaptability[NEW_NOW]", "adaptability[NEW_PAST]",
              "mediaquality[REL_EX]", "trustinstitutions[PARL][1]",
              "devicerank[*]", "idscan", "nationality[other]",
              "eservices[other]", "idscan[filecount]", "langhome[comment]",
              "introtext", "imc")) {
    expect_null(dvr_card_row(v), info = v)
  }
  ct <- dvr_render("cards")$content
  for (txt in c("Elsewhere", "Nowhere", "file.pdf", "abc", "Unseen",
                "Uncomputed")) {
    expect_false(any(grepl(txt, ct, fixed = TRUE)), info = txt)
  }
  # 18 items take a default: 16 rows (the options of a multiple choice
  # share one).
  expect_identical(sum(ct == "Default value"), 16L)
})

test_that("the row of a card comes after the attribute rows, before the Order and Value rows", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  for (v in c("age", "occupation", "height", "loneliness[COMP]",
              "dailyresources[MONEY]", "sleephours[WEEK]")) {
    lb <- dvr_labels(parity_card_rows(dvr_render("cards"), v))
    expect_identical(lb[which(lb == "Default value") + 1L], "Value", info = v)
  }
  lb <- dvr_labels(parity_card_rows(dvr_render("cards"), "age"))
  expect_identical(lb[seq_len(which(lb == "Default value"))],
                   c("Language", "Question", "Suffix", "Validation",
                     "Default value"))
  # The "Other" of a list: after its Question row.
  lb <- dvr_labels(parity_card_rows(dvr_render("cards"), "respondentrole[other]"))
  expect_identical(lb, c("Language", "Question", "Default value", "Value"))
  # A multiple choice: before its options.
  lb <- dvr_labels(parity_card_rows(dvr_render("cards"), "nationality[*]"))
  expect_identical(lb[which(lb == "Default value") + 1L], "Options (4)")
})

test_that("the cards print one row for the options of a multiple choice", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  txt <- "CH, DE: checked by default\nIT: {age}"
  expect_identical(dvr_card_row("nationality[*]"), c("Default value", txt, txt))
  expect_identical(dvr_card_row("eservices[*]"),
                   c("Default value", "BANK: checked by default",
                     "BANK: checked by default"))
  expect_length(dvr_card_tcs("nationality[*]"), 2L)
})

test_that("the row of a card spans the languages when they agree", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  expect_length(dvr_card_tcs("age"), 2L)
  expect_length(dvr_card_tcs("education"), 2L)
  expect_length(dvr_card_tcs("respondentrole"), 3L)
  expect_length(dvr_card_tcs("occupation"), 3L)
  # The value face: the body font, upright, the text colour.
  th <- lss_render_theme()
  for (tc in c(dvr_card_tcs("age")[2], dvr_card_tcs("respondentrole")[2:3])) {
    rpr <- xml2::xml_find_first(tc, ".//w:r/w:rPr", parity_w)
    expect_identical(xml2::xml_attr(xml2::xml_find_first(rpr, "w:rFonts", parity_w),
                                    "ascii"), th$font_body)
    expect_true(inherits(xml2::xml_find_first(rpr, "w:i", parity_w), "xml_missing") ||
                  xml2::xml_attr(xml2::xml_find_first(rpr, "w:i", parity_w), "val") %in%
                  c("false", "0"))
    expect_identical(toupper(xml2::xml_attr(xml2::xml_find_first(rpr, "w:color", parity_w),
                                            "val")),
                     toupper(sub("#", "", th$color_text)))
  }
})

test_that("the table prints the default under the row of its item", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  em <- lss_render_theme()$empty_marker
  expect_identical(dvr_table_row("age"), c("30", "30"))
  expect_identical(dvr_table_row("occupation"), c("Teacher", em))
  expect_identical(dvr_table_row("respondentrole"), c("2", "3"))
  expect_identical(dvr_table_row("respondentrole[other]"),
                   c("Volunteer", "B\u00E9n\u00E9vole"))
  expect_identical(dvr_table_row("education"), c("3", "3"))
  expect_identical(dvr_table_row("height"), rep("{if(age<b, 1, 2)}", 2L))
  expect_identical(dvr_table_row("weeklyhours[WORK]"),
                   rep("<b>full</b> time", 2L))
  cases <- list(c("loneliness[COMP]", "3"), c("lifedomains[HOUS]", "7"),
                c("healthbehaviours[SALT]", "Y"), c("changes12m[LOAD]", "I"),
                c("dailyresources[MONEY]", "2"),
                c("internetpurposes[COMM]", "1"), c("sleephours[WEEK]", "8"))
  for (cs in cases) {
    expect_identical(dvr_table_row(cs[1]), c(cs[2], cs[2]), info = cs[1])
  }
  for (v in c("loneliness[ISOL]", "sleephours[WKND]", "adaptability[NEW_NOW]",
              "mediaquality[REL_EX]", "trustinstitutions[PARL][1]",
              "devicerank[1]", "idscan", "idscan[filecount]",
              "nationality[other]", "eservices[other]", "langhome[comment]",
              "introtext", "imc")) {
    expect_null(dvr_table_row(v), info = v)
  }
  grid <- dvr_grid()
  expect_identical(sum(grid[, "Field"] == "Default value"), 16L)
  for (txt in c("Elsewhere", "Nowhere", "file.pdf", "abc", "Unseen",
                "Uncomputed")) {
    expect_false(any(grepl(txt, grid, fixed = TRUE)), info = txt)
  }
  # After the attribute rows of the item, before its value rows and its
  # Order row; its meta cells stay empty.
  b <- dvr_block("age")
  expect_identical(unname(b$rows[, "Field"]),
                   c("Question", "Suffix", "Validation", "Default value"))
  k <- b$from + 3L
  expect_identical(unname(grid[k, c("No", "Variable", "Type", "Mandatory",
                                    "Filter", "Value")]), rep("", 6L))
  b <- dvr_block("respondentrole")
  f <- unname(b$rows[, "Field"])
  expect_identical(f[1:2], c("Question", "Default value"))
  expect_true(all(f[-(1:2)] %in% c("", "Order")))
})

test_that("the table prints one row for the options of a multiple choice, before them", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  grid <- dvr_grid()
  i <- which(grid[, "Variable"] == "nationality[CH]")
  txt <- "CH, DE: checked by default\nIT: {age}"
  expect_identical(unname(grid[i - 1L, c("Field", "en", "fr")]),
                   c("Default value", txt, txt))
  i <- which(grid[, "Variable"] == "eservices[BANK]")
  expect_identical(unname(grid[i - 1L, c("Field", "en")]),
                   c("Default value", "BANK: checked by default"))
  expect_length(dvr_table_tcs(which(grid[, "Variable"] == "nationality[CH]") - 1L),
                8L)
})

test_that("the row of the table spans the languages when they agree", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  grid <- dvr_grid()
  row_of <- function(v) {
    b <- dvr_block(v)
    b$from - 1L + which(b$rows[, "Field"] == "Default value")
  }
  expect_length(dvr_table_tcs(row_of("age")), 8L)
  expect_length(dvr_table_tcs(row_of("education")), 8L)
  expect_length(dvr_table_tcs(row_of("respondentrole")), 9L)
  expect_length(dvr_table_tcs(row_of("occupation")), 9L)
  th <- lss_render_theme()
  for (tc in dvr_table_tcs(row_of("respondentrole"))[8:9]) {
    rpr <- xml2::xml_find_first(tc, ".//w:r/w:rPr", parity_w)
    expect_identical(xml2::xml_attr(xml2::xml_find_first(rpr, "w:rFonts", parity_w),
                                    "ascii"), th$font_body)
    expect_true(inherits(xml2::xml_find_first(rpr, "w:i", parity_w), "xml_missing") ||
                  xml2::xml_attr(xml2::xml_find_first(rpr, "w:i", parity_w), "val") %in%
                  c("false", "0"))
    expect_identical(toupper(xml2::xml_attr(xml2::xml_find_first(rpr, "w:color", parity_w),
                                            "val")),
                     toupper(sub("#", "", th$color_text)))
  }
})

test_that("the label and the sentence follow the chrome language in both layouts", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  lss <- dvr_lss()
  lss$questions <- lss$questions[lss$questions$title %in%
                                   c("age", "nationality"), , drop = FALSE]
  for (lg in c("en", "fr", "de", "es", "it")) {
    ch <- lss_chrome_strings(lg)
    want <- paste0(sprintf(ch$default_checked_fmt, "CH, DE"), "\n",
                   sprintf(ch$filter_level_fmt, "IT", "{age}"))
    for (template in c("cards", "table")) {
      out <- tempfile(fileext = ".docx")
      suppressMessages(suppressWarnings(render_documentation(
        lss, out, languages = "en", template = template, chrome_lang = lg,
        show_audit = FALSE
      )))
      doc <- parity_read_docx(out)
      unlink(out)
      expect_identical(sum(doc$content == ch$item_default), 2L,
                       info = paste(lg, template))
      expect_true(want %in% doc$content, info = paste(lg, template))
      expect_true("30" %in% doc$content, info = paste(lg, template))
    }
  }
})
