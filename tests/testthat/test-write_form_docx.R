# The Word authoring form is half of a contract: everything asserted here is
# something `read_form_docx()` relies on. The structural checks go
# through the raw WML rather than through officer's summary whenever the
# stricter statement is about elements (a `w:vMerge` restart with no
# continuation is invisible to `docx_summary()` but fatal to the parser).

skip_if_no_docx <- function() {
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
}

# One row per Word paragraph of a table cell, columns taken BY NAME: officer
# added `para_id` between 0.7.6 and 0.7.7, so any positional access would
# break on the next release.
form_cells <- function(path) {
  s <- officer::docx_summary(officer::read_docx(path))
  stopifnot(all(c("content_type", "text", "table_index", "row_id", "cell_id",
                  "col_span", "row_span") %in% names(s)))
  s[s$content_type == "table cell", , drop = FALSE]
}

# The key column of one block, hints dropped: the reader only ever reads the
# first line of a key cell.
form_keys <- function(cells, table_index) {
  b <- cells[cells$table_index == table_index & cells$cell_id == 1L, ,
             drop = FALSE]
  b <- b[order(b$doc_index), , drop = FALSE]
  sub("\n.*$", "", b$text)
}

# The raw key cell of the title row of every block, hint included: the first
# key cell of each table in document order.
form_title_keys <- function(cells) {
  k <- cells[cells$cell_id == 1L, , drop = FALSE]
  k <- k[order(k$table_index, k$doc_index), , drop = FALSE]
  k$text[!duplicated(k$table_index)]
}

form_values <- function(cells, table_index) {
  b <- cells[cells$table_index == table_index & cells$cell_id == 2L, ,
             drop = FALSE]
  b <- b[order(b$doc_index), , drop = FALSE]
  b$text
}

form_document_xml <- function(path) {
  dir <- tempfile()
  dir.create(dir)
  utils::unzip(path, files = "word/document.xml", exdir = dir)
  xml2::read_xml(file.path(dir, "word", "document.xml"))
}

one_lang_spec <- function(kinds) {
  lss_example_spec(kinds = kinds, lang = "fr")
}

# The rows a Question block must carry, derived from `lss_kinds` alone -- the
# same rule the renderer implements, restated independently so a drift in
# either one fails the test.
expected_keys <- function(kind, chrome) {
  row <- lss_kinds[match(kind, lss_kinds$kind), , drop = FALSE]
  keys <- chrome$meta_type
  if (isTRUE(row$collects_response)) {
    if (isTRUE(row$mandatory_allowed)) keys <- c(keys, chrome$meta_mandatory)
    keys <- c(keys, chrome$form_encrypted)
  }
  keys <- c(keys, chrome$meta_filter, chrome$form_wording, chrome$item_help)
  if (row$options == "required") keys <- c(keys, chrome$item_options)
  if (isTRUE(row$exclusive_allowed)) keys <- c(keys, chrome$item_exclusive)
  if (row$rows == "required") keys <- c(keys, chrome$form_rows)
  if (row$columns == "required") keys <- c(keys, chrome$form_columns)
  if (row$max_answers_rule != "none") {
    keys <- c(keys, chrome$form_min_answers, chrome$form_max_answers)
  }
  if (isTRUE(row$other_allowed)) keys <- c(keys, chrome$form_other_position)
  keys
}


test_that("lss_template_docx() writes a document with one table per block", {
  # Sweeps the whole kind table, or the five chrome languages, through a
  # real Word document. Exhaustive on purpose, and expensive: it runs
  # locally and in CI, where nothing is on a ten-minute budget.
  skip_on_cran()
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)

  expect_invisible(lss_template_docx(path, lang = "fr"))
  expect_true(file.exists(path))
  expect_gt(file.size(path), 5000)

  spec <- lss_example_spec(lang = "fr")
  n_questions <- sum(vapply(spec$groups, function(g) length(g$questions),
                            integer(1)))
  cells <- form_cells(path)
  expect_identical(
    length(unique(cells$table_index)),
    1L + length(spec$groups) + n_questions + length(spec$quotas)
  )
  # every block has exactly two columns and no header part
  expect_setequal(unique(cells$cell_id), c(1L, 2L))
  expect_false(any(cells$is_header))
})

test_that("the first table is the Survey block, in the chrome language", {
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  lss_template_docx(path, lang = "fr", kinds = c("single", "text"))

  cells <- form_cells(path)
  first <- min(cells$table_index)
  keys <- form_keys(cells, first)
  chrome <- lss_chrome_strings("fr")
  expect_identical(keys[[1L]], chrome$form_block_survey)
  expect_identical(
    keys,
    c(chrome$form_block_survey, chrome$form_title, chrome$cover_languages,
      chrome$welcome_text_title, chrome$end_text_title)
  )
  # the title row's value cell stays empty; the Languages cell carries the
  # declared codes
  values <- form_values(cells, first)
  expect_identical(values[[1L]], "")
  expect_identical(values[[3L]], "fr")
})

test_that("a Question block carries exactly the rows its kind implies", {
  # Nine kinds through a real Word document, one more kind sweep: local
  # and CI keep it, the CRAN budget does not.
  skip_on_cran()
  skip_if_no_docx()
  chrome <- lss_chrome_strings("fr")
  kinds <- c("single", "multiple", "array", "array5", "ranking", "display",
             "dropdown", "yesno", "multitext")
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  spec <- one_lang_spec(kinds)
  write_form_docx(spec, path, lang = "fr")

  cells <- form_cells(path)
  tables <- sort(unique(cells$table_index))
  questions <- unlist(lapply(spec$groups, `[[`, "questions"), recursive = FALSE)
  # 1 survey + per group (1 group block + its questions) + quotas, in order
  q_tables <- tables[vapply(tables, function(ti) {
    identical(form_keys(cells, ti)[[1L]], chrome$form_block_question)
  }, logical(1))]
  expect_identical(length(q_tables), length(questions))

  for (i in seq_along(questions)) {
    q <- questions[[i]]
    keys <- form_keys(cells, q_tables[[i]])
    expect_identical(
      keys, c(chrome$form_block_question, expected_keys(q$kind, chrome)),
      info = paste("kind", q$kind)
    )
    # the question code lives in the value cell of the title row
    expect_identical(form_values(cells, q_tables[[i]])[[1L]], q$code)
  }
})

test_that("every kind of the table gets its rows, and only those", {
  # Sweeps the whole kind table, or the five chrome languages, through a
  # real Word document. Exhaustive on purpose, and expensive: it runs
  # locally and in CI, where nothing is on a ten-minute budget.
  skip_on_cran()
  skip_if_no_docx()
  chrome <- lss_chrome_strings("en")
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  spec <- lss_example_spec(lang = "en")
  write_form_docx(spec, path, lang = "en")

  cells <- form_cells(path)
  tables <- sort(unique(cells$table_index))
  questions <- unlist(lapply(spec$groups, `[[`, "questions"), recursive = FALSE)
  q_tables <- tables[vapply(tables, function(ti) {
    identical(form_keys(cells, ti)[[1L]], chrome$form_block_question)
  }, logical(1))]
  expect_identical(length(q_tables), nrow(lss_kinds))
  for (i in seq_along(questions)) {
    expect_identical(
      form_keys(cells, q_tables[[i]])[-1L],
      expected_keys(questions[[i]]$kind, chrome),
      info = paste("kind", questions[[i]]$kind)
    )
  }
})

test_that("option, exclusive, cap and other-position values follow the contract", {
  skip_on_cran()
  skip_if_no_docx()
  chrome <- lss_chrome_strings("fr")
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  # blocks follow the order of `lss_kinds`: single, multiple, array, ranking
  spec <- one_lang_spec(c("single", "multiple", "ranking", "array"))
  write_form_docx(spec, path, lang = "fr")
  cells <- form_cells(path)
  tables <- sort(unique(cells$table_index))
  q_tables <- tables[vapply(tables, function(ti) {
    identical(form_keys(cells, ti)[[1L]], chrome$form_block_question)
  }, logical(1))]
  block <- function(i) {
    k <- form_keys(cells, q_tables[[i]])
    v <- form_values(cells, q_tables[[i]])
    stats::setNames(v, k)
  }

  single <- block(1L)
  # every coded option is written `code = label`; the native other option is
  # written with the reserved word of the chrome language
  expect_match(single[[chrome$item_options]], "^1 = ")
  expect_match(single[[chrome$item_options]], "\nAutre = ")
  expect_identical(single[[chrome$form_other_position]],
                   chrome$form_other_position_end)
  expect_identical(single[[chrome$meta_mandatory]], chrome$mandatory_yes)
  # Type carries the spec kind, not the many-to-one review label
  expect_identical(single[[chrome$meta_type]], "single")

  multiple <- block(2L)
  expect_identical(multiple[[chrome$item_exclusive]], "4")
  expect_identical(multiple[[chrome$form_max_answers]], "3")
  expect_identical(multiple[[chrome$form_min_answers]], "")
  expect_identical(multiple[[chrome$form_other_position]],
                   sprintf(chrome$form_other_position_after_fmt, "3"))

  ranking <- block(4L)
  expect_identical(ranking[[chrome$form_min_answers]], "3")
  expect_identical(ranking[[chrome$form_max_answers]], "3")

  array <- block(3L)
  expect_match(array[[chrome$form_rows]], "^1 = ")
  expect_match(array[[chrome$form_columns]], "^1 = ")
  # several values in one cell are separated by soft returns
  expect_identical(length(strsplit(array[[chrome$form_columns]], "\n")[[1L]]), 4L)
})

# ---- the position of Other when the spec sets none ---------------------------
#
# write_lss() writes no position then, and LimeSurvey applies the default of
# the type: "default" on a single choice (before "No answer"), "end" on a
# multiple choice. The form shows that position, and reads it back as none.

# A single choice, a dropdown and a multiple choice with an other option,
# the position of Other set to `pos` on each (NULL: unset).
pos_spec <- function(pos = NULL) {
  question <- function(code, kind) {
    q <- list(code = code, kind = kind, text = "Choix ?",
              options = list(list(code = "1", text = "Un"),
                             list(code = "2", text = "Deux"),
                             list(text = "Autre", other = TRUE)))
    q$other_position <- pos
    q
  }
  lss_spec(title = "Autre", languages = "fr",
           groups = list(list(title = "G", questions = list(
             question("Q1", "single"), question("Q2", "dropdown"),
             question("Q3", "multiple")))))
}

# The Position of "Other" cell of each Question block, in order.
pos_cells <- function(path, chrome) {
  cells <- form_cells(path)
  tables <- sort(unique(cells$table_index))
  q_tables <- tables[vapply(tables, function(ti) {
    identical(form_keys(cells, ti)[[1L]], chrome$form_block_question)
  }, logical(1))]
  vapply(q_tables, function(ti) {
    form_values(cells, ti)[form_keys(cells, ti) == chrome$form_other_position]
  }, character(1))
}

# The other_position attributes write_lss() writes, named by question code.
pos_written <- function(spec) {
  file <- tempfile(fileext = ".lss")
  on.exit(unlink(file))
  suppressMessages(write_lss(spec, file))
  lss <- read_lss(file)
  qa <- lss$question_attributes
  qa <- qa[qa$attribute == "other_position", , drop = FALSE]
  stats::setNames(qa$value,
                  lss$questions$title[match(qa$qid, lss$questions$qid)])
}

test_that("an unset position of Other is shown as LimeSurvey applies it", {
  skip_on_cran()
  skip_if_no_docx()
  spec <- pos_spec()
  for (lang in c("en", "fr")) {
    chrome <- lss_chrome_strings(lang)
    path <- tempfile(fileext = ".docx")
    suppressMessages(write_form_docx(spec, path, lang = lang))
    expect_identical(unname(pos_cells(path, chrome)),
                     c(chrome$form_other_position_default,
                       chrome$form_other_position_default,
                       chrome$form_other_position_end), info = lang)
    # read back: no position on the single choices, End on the multiple
    # choice, which is the same position there
    back <- read_form_docx(path)
    unlink(path)
    qs <- back$groups[[1L]]$questions
    expect_null(qs[[1L]]$other_position)
    expect_null(qs[[2L]]$other_position)
    expect_identical(qs[[3L]]$other_position, "end")
    expect_identical(canonical_spec(back), canonical_spec(spec), info = lang)
    # so write_lss() writes no position on the single choices
    expect_identical(pos_written(back), c(Q3 = "end"), info = lang)
  }
  expect_identical(lss_chrome_strings("en")$form_other_position_default,
                   "Before \"No answer\"")
  expect_identical(lss_chrome_strings("fr")$form_other_position_default,
                   "Avant \u00AB\u00A0Sans r\u00E9ponse\u00A0\u00BB")
})

test_that("an explicit End stays End, read back and written", {
  skip_on_cran()
  skip_if_no_docx()
  chrome <- lss_chrome_strings("fr")
  spec <- pos_spec("end")
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  suppressMessages(write_form_docx(spec, path, lang = "fr"))
  expect_identical(unname(pos_cells(path, chrome)),
                   rep(chrome$form_other_position_end, 3L))
  back <- read_form_docx(path)
  expect_identical(vapply(back$groups[[1L]]$questions, `[[`, character(1),
                          "other_position"), rep("end", 3L))
  expect_identical(canonical_spec(back), canonical_spec(spec))
  expect_identical(pos_written(back), c(Q1 = "end", Q2 = "end", Q3 = "end"))
})

# ---- the Filter row --------------------------------------------------------

test_that("the Filter row shows != and a box as written, and reads back", {
  skip_on_cran()
  skip_if_no_docx()
  chrome <- lss_chrome_strings("fr")
  filters <- c("Q1 != 2", "Q1 != autre", "Q2[A] = Y", "Q2[B] != Y")
  open <- lapply(seq_along(filters), function(i) {
    list(code = paste0("Q", i + 2L), kind = "text", text = "Pourquoi ?",
         relevance = filters[[i]])
  })
  spec <- lss_spec(title = "Filtres", languages = "fr", groups = list(list(
    title = "G", questions = c(list(
      list(code = "Q1", kind = "single", text = "Un ?",
           options = list(list(code = "1", text = "Oui"),
                          list(code = "2", text = "Non"),
                          list(text = "Autre", other = TRUE))),
      list(code = "Q2", kind = "multiple", text = "Lesquels ?",
           options = list(list(code = "A", text = "Alpha"),
                          list(code = "B", text = "Beta")))), open))))
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  suppressMessages(write_form_docx(spec, path, lang = "fr"))

  cells <- form_cells(path)
  tables <- sort(unique(cells$table_index))
  q_tables <- tables[vapply(tables, function(ti) {
    identical(form_keys(cells, ti)[[1L]], chrome$form_block_question)
  }, logical(1))]
  shown <- vapply(q_tables, function(ti) {
    form_values(cells, ti)[form_keys(cells, ti) == chrome$meta_filter]
  }, character(1))
  expect_identical(unname(shown), c("", "", filters))

  back <- read_form_docx(path)
  expect_identical(canonical_spec(back), canonical_spec(spec))
})

test_that("no cell is ever merged and every table has two grid columns", {
  # Sweeps the whole kind table, or the five chrome languages, through a
  # real Word document. Exhaustive on purpose, and expensive: it runs
  # locally and in CI, where nothing is on a ten-minute budget.
  skip_on_cran()
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  lss_template_docx(path, lang = "fr")

  doc <- form_document_xml(path)
  ns <- xml2::xml_ns(doc)
  tables <- xml2::xml_find_all(doc, "/w:document/w:body/w:tbl", ns)
  expect_gt(length(tables), 1L)
  for (tbl in tables) {
    expect_identical(
      length(xml2::xml_find_all(tbl, ".//w:tblGrid/w:gridCol", ns)), 2L)
    expect_identical(length(xml2::xml_find_all(tbl, ".//w:vMerge", ns)), 0L)
    expect_identical(length(xml2::xml_find_all(tbl, ".//w:hMerge", ns)), 0L)
    expect_identical(length(xml2::xml_find_all(tbl, ".//w:tbl", ns)), 0L)
    spans <- xml2::xml_attr(
      xml2::xml_find_all(tbl, ".//w:gridSpan", ns), "val", ns)
    expect_true(all(is.na(spans) | spans == "1"))
    for (tr in xml2::xml_find_all(tbl, "w:tr", ns)) {
      expect_identical(length(xml2::xml_find_all(tr, "w:tc", ns)), 2L)
    }
  }
})

test_that("the template carries the lssdoc-template-version document property", {
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  lss_template_docx(path, lang = "fr", kinds = "single")

  props <- officer::doc_properties(officer::read_docx(path))
  expect_true("lssdoc-template-version" %in% props$tag)
  expect_identical(props$value[props$tag == "lssdoc-template-version"], "2")
  expect_identical(props$value[props$tag == "lssdoc-template-version"],
                   as.character(LSS_FORM_VERSION))
  expect_identical(props$value[props$tag == "lssdoc-chrome-lang"], "fr")
  # the property must also be readable without officer, the way the reader
  # will do it
  dir <- tempfile()
  dir.create(dir)
  utils::unzip(path, files = "docProps/custom.xml", exdir = dir)
  x <- xml2::read_xml(file.path(dir, "docProps", "custom.xml"))
  node <- xml2::xml_find_first(
    x, "//*[local-name()='property'][@name='lssdoc-template-version']")
  expect_identical(as.integer(trimws(xml2::xml_text(node))), LSS_FORM_VERSION)
})

test_that("the form renders in every chrome language with its own labels", {
  # Sweeps the whole kind table, or the five chrome languages, through a
  # real Word document. Exhaustive on purpose, and expensive: it runs
  # locally and in CI, where nothing is on a ten-minute budget.
  skip_on_cran()
  skip_if_no_docx()
  for (lang in c("en", "fr", "de", "es", "it")) {
    path <- tempfile(fileext = ".docx")
    lss_template_docx(path, lang = lang, kinds = c("single", "array"))
    chrome <- lss_chrome_strings(lang)
    cells <- form_cells(path)
    keys <- unlist(lapply(sort(unique(cells$table_index)), function(ti) {
      form_keys(cells, ti)
    }))
    expect_true(chrome$form_block_survey %in% keys, info = lang)
    expect_true(chrome$form_block_group %in% keys, info = lang)
    expect_true(chrome$form_block_question %in% keys, info = lang)
    expect_true(chrome$form_block_quota %in% keys, info = lang)
    expect_true(chrome$form_rows %in% keys, info = lang)
    unlink(path)
  }
})

test_that("the language suffix appears only when several languages are declared", {
  skip_on_cran()
  skip_if_no_docx()
  chrome <- lss_chrome_strings("fr")
  mono <- tempfile(fileext = ".docx")
  bi <- tempfile(fileext = ".docx")
  on.exit(unlink(c(mono, bi)), add = TRUE)

  one <- lss_spec(
    title = "Titre", languages = "fr",
    groups = list(list(title = "G", questions = list(
      list(code = "q1", kind = "yesno", text = "Oui ou non ?")))))
  two <- lss_spec(
    title = c(fr = "Titre", en = "Title"), languages = c("fr", "en"),
    groups = list(list(title = c(fr = "G", en = "G"), questions = list(
      list(code = "q1", kind = "yesno",
           text = c(fr = "Oui ou non ?", en = "Yes or no?"))))))

  write_form_docx(one, mono, lang = "fr")
  write_form_docx(two, bi, lang = "fr")

  keys_of <- function(path) {
    cells <- form_cells(path)
    unlist(lapply(sort(unique(cells$table_index)),
                  function(ti) form_keys(cells, ti)))
  }
  km <- keys_of(mono)
  expect_true(chrome$form_wording %in% km)
  expect_false(any(grepl("\\[", km)))

  kb <- keys_of(bi)
  # every localizable row is written once per language, primary first, and
  # ALL of them carry the suffix, the primary one included
  expect_true(paste0(chrome$form_wording, " [fr]") %in% kb)
  expect_true(paste0(chrome$form_wording, " [en]") %in% kb)
  expect_false(chrome$form_wording %in% kb)
  expect_false(chrome$form_title %in% kb)
  # non-localizable rows are never suffixed
  expect_true(chrome$meta_type %in% kb)
  expect_true(chrome$cover_languages %in% kb)
  expect_lt(which(kb == paste0(chrome$form_wording, " [fr]")),
            which(kb == paste0(chrome$form_wording, " [en]")))
})

test_that("a line break in a single-line field is refused, naming the field", {
  skip_on_cran()
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)

  bad_option <- lss_spec(
    title = "Titre", languages = "fr",
    groups = list(list(title = "G", questions = list(
      list(code = "q1", kind = "single", text = "Question ?",
           options = list(list(text = "Oui\nvraiment"), list(text = "Non")))))))
  expect_error(write_form_docx(bad_option, path, lang = "fr"),
               class = "lssdoc_bad_form_value")
  expect_error(write_form_docx(bad_option, path, lang = "fr"),
               regexp = "q1")
  expect_error(write_form_docx(bad_option, path, lang = "fr"),
               regexp = "Options")

  bad_title <- lss_spec(
    title = "Deux\nlignes", languages = "fr",
    groups = list(list(title = "G", questions = list(
      list(code = "q1", kind = "yesno", text = "Oui ou non ?")))))
  expect_error(write_form_docx(bad_title, path, lang = "fr"),
               class = "lssdoc_bad_form_value")

  bad_group <- lss_spec(
    title = "Titre", languages = "fr",
    groups = list(list(title = "G\nH", questions = list(
      list(code = "q1", kind = "yesno", text = "Oui ou non ?")))))
  expect_error(write_form_docx(bad_group, path, lang = "fr"),
               class = "lssdoc_bad_form_value")

  # a multi-line question text, by contrast, is legitimate: it is written as
  # several lines of one cell
  ok <- lss_spec(
    title = "Titre", languages = "fr",
    groups = list(list(title = "G", questions = list(
      list(code = "q1", kind = "yesno", text = "Premiere ligne\nSeconde ligne")))))
  expect_invisible(write_form_docx(ok, path, lang = "fr"))
  cells <- form_cells(path)
  txt <- paste(cells$text, collapse = " | ")
  expect_true(grepl("Premiere ligne\nSeconde ligne", txt, fixed = TRUE))
})

test_that("lss_template_docx() writes a template for every kind", {
  # Sweeps the whole kind table, or the five chrome languages, through a
  # real Word document. Exhaustive on purpose, and expensive: it runs
  # locally and in CI, where nothing is on a ten-minute budget.
  skip_on_cran()
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  lss_template_docx(path)
  cells <- form_cells(path)
  chrome <- lss_chrome_strings("fr")
  n_blocks <- length(unique(cells$table_index))
  # 1 survey + 2 groups + one question per kind + 1 quota
  expect_identical(n_blocks, 1L + 2L + nrow(lss_kinds) + 1L)
  # every kind name appears as a Type value
  values <- unlist(lapply(sort(unique(cells$table_index)),
                          function(ti) form_values(cells, ti)))
  expect_true(all(lss_kinds$kind %in% values))
  # the blank template carries its hints, in the KEY cell, after a soft
  # return, so the reader's "first line" rule discards them
  keys_raw <- cells$text[cells$cell_id == 1L]
  expect_true(any(grepl(paste0("^", chrome$item_options, "\n"), keys_raw)))
})

test_that("the title row of a Question block carries the code hint", {
  skip_on_cran()
  skip_if_no_docx()
  kinds <- c("single", "text")
  for (lang in c("en", "fr", "de", "es", "it")) {
    chrome <- lss_chrome_strings(lang)
    path <- tempfile(fileext = ".docx")
    lss_template_docx(path, lang = lang, kinds = kinds)
    cells <- form_cells(path)
    keys_raw <- form_title_keys(cells)
    # in the key cell of the title row, after a soft return, one per question
    expect_identical(
      sum(keys_raw == paste0(chrome$form_block_question, "\n",
                             chrome$form_hint_code)),
      length(kinds), info = lang)
    # and the block reads back exactly as before
    expect_identical(canonical_spec(read_form_docx(path)),
                     canonical_spec(lss_example_spec(kinds = kinds, lang = lang)),
                     info = lang)
    expect_identical(nrow(check_form_docx(path)), 0L, info = lang)
    unlink(path)
  }
  # no hint without hints
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  chrome <- lss_chrome_strings("fr")
  write_form_docx(lss_example_spec(kinds = kinds, lang = "fr"), path,
                  lang = "fr")
  cells <- form_cells(path)
  keys_raw <- form_title_keys(cells)
  expect_false(any(grepl(chrome$form_hint_code, keys_raw, fixed = TRUE)))
  expect_true(chrome$form_block_question %in% keys_raw)
})

test_that("write_form_docx() validates its arguments", {
  skip_if_no_docx()
  spec <- lss_example_spec(kinds = "yesno")
  expect_error(write_form_docx(spec, tempfile(), lang = "ja"),
               class = "lssdoc_bad_chrome_lang")
  expect_error(write_form_docx(spec, 1L), class = "lssdoc_bad_path")
  expect_error(write_form_docx("not a spec", tempfile()),
               class = "lssdoc_bad_spec")
  expect_error(lss_template_docx(tempfile(), kinds = "nosuchkind"),
               class = "lssdoc_bad_spec")
})

test_that("the key column of a Question block is stable", {
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  spec <- one_lang_spec("multiple")
  write_form_docx(spec, path, lang = "fr")
  cells <- form_cells(path)
  chrome <- lss_chrome_strings("fr")
  tables <- sort(unique(cells$table_index))
  ti <- tables[vapply(tables, function(i) {
    identical(form_keys(cells, i)[[1L]], chrome$form_block_question)
  }, logical(1))][[1L]]
  expect_snapshot(cat(form_keys(cells, ti), sep = "\n"))
})

test_that("the other option is written with the reserved word of the form", {
  skip_on_cran()
  skip_if_no_docx()
  chrome <- lss_chrome_strings("fr")
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  # One rule, language-independent: the bare reserved word when the spec gives
  # NO label, `<word> = <label>` as soon as it gives one -- including a label
  # that happens to read "Autre" or "Other", which is content like any other
  # and must survive the round-trip unchanged.
  spec <- lss_spec(
    title = c(fr = "Titre", en = "Title"), languages = c("fr", "en"),
    groups = list(list(title = c(fr = "G", en = "G"), questions = list(
      list(code = "q1", kind = "single",
           text = c(fr = "Oui ou non ?", en = "Yes or no?"),
           options = list(list(text = c(fr = "Oui", en = "Yes")),
                          list(text = c(fr = "Autre", en = "Other"),
                               other = TRUE))),
      list(code = "q2", kind = "single",
           text = c(fr = "Et ensuite ?", en = "And then?"),
           options = list(list(text = c(fr = "Oui", en = "Yes")),
                          list(text = c(fr = "Autre chose", en = "Something else"),
                               other = TRUE)))))))
  write_form_docx(spec, path, lang = "fr")
  cells <- form_cells(path)
  values <- unlist(lapply(sort(unique(cells$table_index)),
                          function(ti) form_values(cells, ti)))
  # a label is never dropped, even when it reads like the reserved word
  expect_true(any(values == paste0("1 = Oui\n", chrome$form_other, " = Autre")))
  expect_true(any(values == paste0("1 = Yes\n", chrome$form_other, " = Other")))
  expect_true(any(values == paste0("1 = Oui\n", chrome$form_other, " = Autre chose")))
  expect_true(any(values == paste0("1 = Yes\n", chrome$form_other,
                                   " = Something else")))
  expect_false(any(grepl(paste0(chrome$form_other, " = $"), values)))

  # No label at all: the bare reserved word, and never an empty right-hand
  # side. `lss_spec()` refuses an option without text, so this case cannot
  # come from a validated spec -- it is the shape the form itself accepts
  # (an author who types just "Autre") and the writer must stay symmetrical
  # with the reader on it.
  bare <- form_option_lines(
    list(list(code = "1", text = list(fr = "Oui")), list(other = TRUE)),
    "fr", chrome, "question q1", chrome$item_options)
  expect_identical(bare, c("1 = Oui", chrome$form_other))
})

test_that("lss_other_keywords() covers the five chrome languages", {
  # read-side vocabulary: the writer always writes the reserved word of the
  # chrome language, `read_form_docx()` accepts any of these
  keywords <- lss_other_keywords()
  for (lang in c("en", "fr", "de", "es", "it")) {
    expect_true(tolower(lss_chrome_strings(lang)$form_other) %in% keywords,
                info = lang)
  }
  expect_true("autre" %in% keywords)
  expect_true("-oth-" %in% keywords)
})

test_that("no key row of a Question block repeats a block-title word", {
  skip_on_cran()
  # A title-row word is how `read_form_docx()` tells one block from the next,
  # so a key row carrying it would read as the start of a new block. Checked
  # on the rows rather than on a rendered file, which covers every kind in
  # all five languages for the price of one render.
  for (lang in c("en", "fr", "de", "es", "it")) {
    chrome <- lss_chrome_strings(lang)
    words <- tolower(unlist(chrome[c(
      "form_block_survey", "form_block_group", "form_block_question",
      "form_block_quota")]))
    spec <- lss_example_spec(lang = if (identical(lang, "fr")) "fr" else "en")
    questions <- unlist(lapply(spec$groups, `[[`, "questions"),
                        recursive = FALSE)
    for (q in questions) {
      rows <- form_rows_for_question(q, lss_kinds, chrome, spec$languages,
                                     hints = TRUE)
      keys <- tolower(vapply(rows, `[[`, character(1), "key"))
      expect_identical(intersect(keys, words), character(0),
                       info = paste(lang, q$kind))
      # and the wording row is there under its own label
      expect_true(tolower(chrome$form_wording) %in% keys,
                  info = paste(lang, q$kind))
    }
  }
})

test_that("the Encrypted row follows Mandatory, on the kinds that have it", {
  # Checked on the rows, as above: every kind in every chrome language
  for (lang in c("en", "fr", "de", "es", "it")) {
    chrome <- lss_chrome_strings(lang)
    for (kind in lss_kinds$kind) {
      rows <- form_rows_for_question(list(code = "Q1", kind = kind),
                                     lss_kinds, chrome, "fr", hints = TRUE)
      keys <- vapply(rows, `[[`, character(1), "key")
      mandatory <- match(chrome$meta_mandatory, keys)
      encrypted <- match(chrome$form_encrypted, keys)
      if (identical(kind, "equation")) {
        # no Mandatory row: LimeSurvey never enforces it on an equation
        expect_true(is.na(mandatory), info = lang)
        expect_identical(keys[[encrypted - 1L]], chrome$meta_type, info = lang)
      } else if (isTRUE(kind_field(kind, "collects_response"))) {
        expect_identical(encrypted, mandatory + 1L, info = paste(lang, kind))
        # the blank template gives it the yes / no hint of Mandatory
        expect_identical(rows[[encrypted]]$hint, chrome$form_yes_no_hint,
                         info = paste(lang, kind))
      } else {
        expect_true(is.na(mandatory) && is.na(encrypted),
                    info = paste(lang, kind))
      }
    }
  }
  # the value is written with the yes / no words of Mandatory
  chrome <- lss_chrome_strings("fr")
  value <- function(flag) {
    rows <- form_rows_for_question(
      list(code = "Q1", kind = "text", encrypted = flag), lss_kinds, chrome,
      "fr")
    keys <- vapply(rows, `[[`, character(1), "key")
    rows[[match(chrome$form_encrypted, keys)]]$lines
  }
  expect_identical(value(TRUE), chrome$mandatory_yes)
  expect_identical(value(FALSE), chrome$mandatory_no)
  expect_identical(value(NULL), chrome$mandatory_no)
})

test_that("an lss object goes through as_lss_spec(), an empty one is refused", {
  skip_if_no_docx()
  # an `lss` is a list too: without the class guard it would be re-validated
  # as a spec and fail with a field-level message. It is CONVERTED
  # instead (as_lss_spec()), so an unusable one fails as an unusable survey.
  fake <- structure(list(languages = "fr", groups = NULL), class = "lss")
  expect_error(write_form_docx(fake, tempfile(fileext = ".docx")),
               class = "lssdoc_bad_lss")
  expect_error(write_form_docx(fake, tempfile(fileext = ".docx")),
               class = "lssdoc_error")
})

test_that("another classed object is still refused as an unsupported input", {
  skip_if_no_docx()
  audit <- structure(list(findings = list()), class = "lss_audit")
  expect_error(write_form_docx(audit, tempfile(fileext = ".docx")),
               class = "lssdoc_unsupported_input")
  expect_error(write_form_docx(audit, tempfile(fileext = ".docx")),
               class = "lssdoc_error")
  expect_error(write_form_docx(audit, tempfile(fileext = ".docx")),
               regexp = "lss_spec")
})

test_that("a tab becomes one space and a carriage return never survives", {
  skip_if_no_docx()
  expect_identical(lss_form_sanitize("a\tb"), "a b")
  expect_identical(lss_form_sanitize("a\rb"), "ab")
  expect_identical(lss_form_sanitize(c("a\t\tb", "c")), c("a  b", "c"))

  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  spec <- lss_spec(
    title = "Titre", languages = "fr",
    groups = list(list(title = "G", questions = list(
      list(code = "q1", kind = "single", text = "Question ?",
           options = list(list(text = "Oui\tvraiment"),
                          list(text = "Non")))))))
  expect_invisible(write_form_docx(spec, path, lang = "fr"))
  cells <- form_cells(path)
  expect_true(any(grepl("1 = Oui vraiment", cells$text, fixed = TRUE)))
  expect_false(any(grepl("\t", cells$text, fixed = TRUE)))
  expect_false(any(grepl("\r", cells$text, fixed = TRUE)))
})

test_that("every table is preceded by two paragraphs and the body ends with sectPr", {
  skip_on_cran()
  skip_if_no_docx()
  # Word merges two tables that touch into one: the pair of empty paragraphs
  # between two blocks is structural, and the reader keys on it.
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  lss_template_docx(path, lang = "fr", kinds = c("single", "array", "text"))

  doc <- form_document_xml(path)
  ns <- xml2::xml_ns(doc)
  body <- xml2::xml_find_first(doc, "/w:document/w:body", ns)
  kids <- xml2::xml_children(body)
  names_kids <- xml2::xml_name(kids)
  tbl <- which(names_kids == "tbl")
  expect_gt(length(tbl), 1L)
  expect_true(all(tbl > 2L))
  expect_identical(unique(names_kids[tbl - 1L]), "p")
  expect_identical(unique(names_kids[tbl - 2L]), "p")
  # the paragraph just before a table is always empty; the one before that is
  # empty too, except ahead of the first block, where it is the document title
  expect_identical(unique(xml2::xml_text(kids[tbl - 1L])), "")
  expect_identical(unique(xml2::xml_text(kids[tbl[-1L] - 2L])), "")
  # nothing between two tables but those two paragraphs
  expect_false(any(diff(tbl) < 3L))
  expect_identical(names_kids[[length(names_kids)]], "sectPr")
})

test_that("lss_template_docx() writes a multilingual blank form", {
  # Two blank templates written and read back: local and CI keep it.
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")

  out <- tempfile(fileext = ".docx")
  lss_template_docx(out, lang = "fr", languages = c("fr", "en"),
                    kinds = c("single", "text"))
  expect_true(file.exists(out))

  back <- read_form_docx(out)
  expect_identical(back$languages, c("fr", "en"))
  # Every text carries both languages: the reader refuses a missing one.
  q <- back$groups[[1]]$questions[[1]]
  expect_setequal(names(q$text), c("fr", "en"))

  # The chrome language stays independent of the content languages.
  en_form <- tempfile(fileext = ".docx")
  lss_template_docx(en_form, lang = "en", languages = c("fr", "en"),
                    kinds = "single")
  expect_identical(read_form_docx(en_form)$languages, c("fr", "en"))
})

# ---- argument gates and the cell writers' empty cases ------------------------

test_that("lss_example_spec validates its kinds and its languages", {
  expect_error(lss_example_spec(kinds = character()), class = "lssdoc_bad_spec")
  expect_error(lss_example_spec(kinds = NA_character_), class = "lssdoc_bad_spec")
  expect_error(lss_example_spec(kinds = "single", languages = character()),
               class = "lssdoc_bad_spec")
  expect_error(lss_example_spec(kinds = "single", languages = NA_character_),
               class = "lssdoc_bad_spec")
})

test_that("an absent cell value becomes an empty cell, not an error", {
  expect_identical(form_single_line(NA_character_, "Question Q1", "Type"), "")
  expect_identical(form_text_lines(NA_character_), "")
  # a value that is not a localized list is its own text, whatever language
  expect_identical(form_lang_text("Oui", "de"), "Oui")
  expect_null(form_lang_text(NULL, "fr"))
})

test_that("write_form_docx accepts a plain list specification", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")

  plain <- unclass(lss_example_spec(kinds = c("single", "text"), lang = "fr"))
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out), add = TRUE)
  write_form_docx(plain, out, lang = "fr")
  expect_true(file.exists(out))
})

# ---- the Settings row --------------------------------------------------------

settings_row <- function(q, languages = "fr", hints = FALSE, lang = "fr") {
  chrome <- lss_chrome_strings(lang)
  rows <- form_rows_for_question(q, lss_kinds, chrome, languages, hints = hints)
  keys <- vapply(rows, `[[`, character(1), "key")
  hit <- match(chrome$form_settings, keys)
  if (is.na(hit)) return(NULL)
  # always the last row of the block
  expect_identical(hit, length(rows))
  rows[[hit]]
}

test_that("the Settings row holds the other attributes, sorted, one per line", {
  q <- list(code = "Q1", kind = "multiple", max_answers = 2L,
            attributes = list(zeta = 1L, hidden = "1", min_answers = "2",
                              prefix = list(fr = "CHF", en = "Fr."),
                              em_validation_q = "Q1 = 2"))
  row <- settings_row(q, c("fr", "en"))
  expect_identical(row$lines, c("em_validation_q = Q1 = 2", "hidden = 1",
                                "prefix[fr] = CHF", "prefix[en] = Fr.",
                                "zeta = 1"))
  expect_true(row$mono)
  expect_null(row$hint)
  # a plain value of a text setting stands for every language
  q$attributes <- list(suffix = "kg")
  expect_identical(settings_row(q, c("fr", "en"))$lines,
                   c("suffix[fr] = kg", "suffix[en] = kg"))
  # min_answers goes to the row only where the kind has no row for it
  text <- list(code = "Q1", kind = "text", attributes = list(min_answers = "2"))
  expect_identical(settings_row(text)$lines, "min_answers = 2")
})

test_that("no Settings row for a question without other attributes", {
  expect_null(settings_row(list(code = "Q1", kind = "text")))
  # its min_answers in its own row, and nothing else
  expect_null(settings_row(list(code = "Q1", kind = "ranking",
                                attributes = list(min_answers = "1"))))
})

test_that("the blank template shows an empty Settings row under its hint", {
  skip_on_cran()
  for (lang in c("en", "fr", "de", "es", "it")) {
    chrome <- lss_chrome_strings(lang)
    for (kind in lss_kinds$kind) {
      row <- settings_row(list(code = "Q1", kind = kind), hints = TRUE,
                          lang = lang)
      expect_identical(row$lines, "", info = paste(lang, kind))
      expect_identical(row$hint, chrome$form_hint_settings,
                       info = paste(lang, kind))
    }
  }
})

test_that("a line break in a setting becomes a space, with a warning", {
  q <- list(code = "Q7", kind = "text",
            attributes = list(em_validation_q = "Q1 > 0\nand Q2 > 0"))
  expect_warning(row <- settings_row(q),
                 class = "lssdoc_form_setting_newline")
  expect_identical(row$lines, "em_validation_q = Q1 > 0 and Q2 > 0")
  cnd <- tryCatch(settings_row(q), warning = function(w) w)
  expect_match(conditionMessage(cnd), "Q7", fixed = TRUE)
  expect_match(conditionMessage(cnd), "em_validation_q", fixed = TRUE)
  # a name the reader could not read back is refused at once
  bad <- list(code = "Q1", kind = "text", attributes = list(`a b` = "1"))
  expect_error(settings_row(bad), class = "lssdoc_bad_form_value")
})

test_that("the Settings row is written in the code font, out of proofing", {
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  spec <- lss_spec(
    title = "Demo",
    groups = list(list(title = "G", questions = list(
      list(code = "q1", kind = "text", text = "Un commentaire ?",
           attributes = list(hidden = "1", maximum_chars = "200"))))))
  write_form_docx(spec, path, lang = "fr")
  cells <- form_cells(path)
  chrome <- lss_chrome_strings("fr")
  tables <- sort(unique(cells$table_index))
  ti <- tables[[length(tables)]]
  keys <- form_keys(cells, ti)
  expect_identical(keys[[length(keys)]], chrome$form_settings)
  values <- form_values(cells, ti)
  expect_identical(values[[length(values)]], "hidden = 1\nmaximum_chars = 200")

  doc <- form_document_xml(path)
  ns <- c(w = "http://schemas.openxmlformats.org/wordprocessingml/2006/main")
  runs <- xml2::xml_find_all(doc, "//w:r[w:t = 'hidden = 1']", ns)
  expect_length(runs, 1L)
  font <- xml2::xml_attr(xml2::xml_find_first(runs, "w:rPr/w:rFonts", ns),
                         "w:ascii", ns)
  expect_identical(font, lss_render_theme()$font_code)
  expect_false(inherits(xml2::xml_find_first(runs, "w:rPr/w:noProof", ns),
                        "xml_missing"))
})

test_that("the blank template's question blocks end with the Settings row", {
  skip_on_cran()
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  lss_template_docx(path, lang = "fr", kinds = c("single", "text"))
  cells <- form_cells(path)
  chrome <- lss_chrome_strings("fr")
  raw <- cells$text[cells$cell_id == 1L]
  expect_identical(
    sum(raw == paste0(chrome$form_settings, "\n", chrome$form_hint_settings)),
    2L)
  expect_identical(nrow(check_form_docx(path)), 0L)
})

# ---- arrays of texts and of numbers, equations --------------------------------

test_that("the new kinds get the rows of their fields", {
  chrome <- lss_chrome_strings("en")
  spec <- kinds_spec()
  for (q in spec$groups[[1L]]$questions) {
    rows <- form_rows_for_question(q, lss_kinds, chrome, spec$languages)
    keys <- vapply(rows, `[[`, character(1), "key")
    settings <- if (length(q$attributes)) chrome$form_settings
    expect_identical(keys, c(expected_keys(q$kind, chrome), settings),
                     info = q$kind)
  }
  # no Mandatory row on an equation
  eq <- spec$groups[[1L]]$questions[[3L]]
  keys <- vapply(form_rows_for_question(eq, lss_kinds, chrome, "fr"),
                 `[[`, character(1), "key")
  expect_false(chrome$meta_mandatory %in% keys)
  expect_true(chrome$form_encrypted %in% keys)
})

test_that("the Type hint names the three types in every chrome language", {
  for (lang in c("en", "fr", "de", "es", "it")) {
    chrome <- lss_chrome_strings(lang)
    for (kind in c("arraytext", "arraynumeric", "equation")) {
      rows <- form_rows_for_question(list(code = "Q1", kind = kind),
                                     lss_kinds, chrome, "fr", hints = TRUE)
      type <- kind_field(kind, "type")
      label <- lss_localized_type_label(list(type = type, type_label = "x"),
                                        list(chrome = chrome))
      expect_false(identical(label, "x"), info = paste(lang, kind))
      expect_identical(rows[[1L]]$hint,
                       paste0(label, " (", chrome$form_hint_type, ")"),
                       info = paste(lang, kind))
    }
  }
})

test_that("the wording of an equation is written in the code font, out of proofing", {
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  spec <- kinds_spec()
  write_form_docx(spec, path, lang = "fr")
  doc <- form_document_xml(path)
  ns <- c(w = "http://schemas.openxmlformats.org/wordprocessingml/2006/main")
  expr <- spec$groups[[1L]]$questions[[3L]]$text[[1L]]
  runs <- xml2::xml_find_all(doc, paste0("//w:r[w:t = '", expr, "']"), ns)
  expect_length(runs, 1L)
  font <- xml2::xml_attr(xml2::xml_find_first(runs, "w:rPr/w:rFonts", ns),
                         "w:ascii", ns)
  expect_identical(font, lss_render_theme()$font_code)
  expect_false(inherits(xml2::xml_find_first(runs, "w:rPr/w:noProof", ns),
                        "xml_missing"))
  # the wording of the other questions stays in the body font
  runs <- xml2::xml_find_all(doc, "//w:r[w:t = 'Jours par semaine']", ns)
  font <- xml2::xml_attr(xml2::xml_find_first(runs, "w:rPr/w:rFonts", ns),
                         "w:ascii", ns)
  expect_false(identical(font, lss_render_theme()$font_code))
})

test_that("the blank template shows the three new kinds", {
  skip_on_cran()
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  kinds <- c("multinumeric", "arraytext", "arraynumeric", "equation")
  lss_template_docx(path, lang = "en", kinds = kinds)
  cells <- form_cells(path)
  values <- unlist(lapply(sort(unique(cells$table_index)),
                          function(ti) form_values(cells, ti)))
  expect_true(all(kinds %in% values))
  # the example equation sums the boxes of the numeric battery
  expect_true(any(grepl("{sum(Q01Multinumeric_1.NAOK", values, fixed = TRUE)))
  expect_identical(nrow(check_form_docx(path)), 0L)
})
