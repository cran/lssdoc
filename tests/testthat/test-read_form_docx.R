# The reader is the other half of the form contract: what `write_form_docx()`
# writes, `read_form_docx()` must read back as the same specification. The
# round trips below are therefore the real test -- everything else is a
# refusal that must stay precise -- and they compare CANONICALIZED specs
# (`canonical_spec()`), not raw objects, because the contract carries a survey,
# not an R field order.
#
# The reader itself needs only xml2 and utils::unzip. officer and flextable
# appear here to GENERATE fixtures (and, once, to build a document the reader
# must refuse), never to read one.

skip_if_no_docx <- function() {
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
}

# Build an arbitrary form document with the writer's own block builder, so a
# fixture can only differ from a real form in the cells this file changes.
form_fixture <- function(path, blocks, version = as.character(LSS_FORM_VERSION),
                         chrome_lang = "fr", stray = NULL) {
  chrome <- lss_chrome_strings(chrome_lang)
  theme <- lss_render_theme()
  theme$content_width_in <- lss_content_width_in("A4-portrait")
  theme$chrome <- chrome
  theme$chrome_lang <- chrome_lang
  doc <- officer::read_docx()
  doc <- officer::body_add_par(doc, "Questionnaire")
  for (i in seq_along(blocks)) {
    b <- blocks[[i]]
    rows <- lapply(b$rows, function(r) form_row(r[[1L]], r[[2L]]))
    doc <- form_add_block(doc, theme, rows, b$title, b$value %||% "")
    if (!is.null(stray) && i == 1L) doc <- officer::body_add_par(doc, stray)
  }
  if (!is.na(version)) {
    doc <- officer::set_doc_properties(
      doc,
      values = list(`lssdoc-template-version` = version,
                    `lssdoc-chrome-lang` = chrome_lang))
  }
  print(doc, target = path)
  path
}

# A minimal valid document: one survey, one group, one single-choice question.
form_blocks <- function(chrome = lss_chrome_strings("fr")) {
  list(
    list(title = chrome$form_block_survey, rows = list(
      list(chrome$form_title, "Questionnaire d'essai"),
      list(chrome$cover_languages, "fr"),
      list(chrome$welcome_text_title, ""),
      list(chrome$end_text_title, ""))),
    list(title = chrome$form_block_group, rows = list(
      list(chrome$form_title, "Profil"),
      list(chrome$description_title, ""))),
    list(title = chrome$form_block_question, value = "Q1", rows = list(
      list(chrome$meta_type, "single"),
      list(chrome$meta_mandatory, "Oui"),
      list(chrome$meta_filter, ""),
      list(chrome$form_wording, "Participez-vous ?"),
      list(chrome$item_help, ""),
      list(chrome$item_options, c("1 = Oui", "2 = Non")),
      list(chrome$form_other_position, "")))
  )
}

# Replace one row of one block of `form_blocks()`.
form_set_row <- function(blocks, block, key, value) {
  rows <- blocks[[block]]$rows
  for (k in seq_along(rows)) {
    if (identical(rows[[k]][[1L]], key)) rows[[k]][[2L]] <- value
  }
  blocks[[block]]$rows <- rows
  blocks
}

form_add_row <- function(blocks, block, key, value) {
  blocks[[block]]$rows <- c(blocks[[block]]$rows, list(list(key, value)))
  blocks
}

# A parsing context for the unit tests that call the internals directly.
form_test_ctx <- function(lang = "fr", where = "Question Q1") {
  ctx <- form_new_ctx("fixture.docx", collect = FALSE)
  ctx$chrome_lang <- lang
  ctx$chrome <- lss_chrome_strings(lang)
  ctx$languages <- "fr"
  ctx$where <- where
  ctx$code <- "Q1"
  ctx
}

form_xml <- function(inner) {
  xml2::read_xml(paste0(
    "<w:document xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">",
    "<w:body>", inner, "</w:body></w:document>"))
}

form_tbl_xml <- function(inner) {
  xml2::read_xml(paste0(
    "<w:tbl xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">",
    inner, "</w:tbl>"))
}


# ---- round trips -------------------------------------------------------------

test_that("a specification of every kind survives the round trip", {
  # Exhaustive by design -- every authorable kind, or every chrome
  # language -- and each pass writes and re-reads a whole Word document.
  # It stays exhaustive locally and in CI; on CRAN the refusals below
  # cover the reader, and the smaller round trips cover the contract.
  skip_on_cran()
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)

  spec <- lss_example_spec(lang = "fr")
  write_form_docx(spec, path, lang = "fr")
  back <- read_form_docx(path)

  # the no-break spaces of the French come back as typed
  expect_s3_class(back, "lss_spec")
  expect_identical(canonical_spec(back), canonical_spec(spec))

  # and the survey they describe is the same file, byte for byte
  a <- tempfile(fileext = ".lss")
  b <- tempfile(fileext = ".lss")
  on.exit(unlink(c(a, b)), add = TRUE)
  write_lss(spec, a, sid = 100001L)
  write_lss(back, b, sid = 100001L)
  expect_identical(readBin(a, "raw", file.size(a)),
                   readBin(b, "raw", file.size(b)))
})

test_that("the round trip holds in each of the five chrome languages", {
  # Exhaustive by design -- every authorable kind, or every chrome
  # language -- and each pass writes and re-reads a whole Word document.
  # It stays exhaustive locally and in CI; on CRAN the refusals below
  # cover the reader, and the smaller round trips cover the contract.
  skip_on_cran()
  skip_if_no_docx()
  kinds <- c("single", "multiple", "array", "ranking", "text", "display")
  for (lang in c("en", "fr", "de", "es", "it")) {
    path <- tempfile(fileext = ".docx")
    spec <- lss_example_spec(kinds = kinds, lang = lang)
    write_form_docx(spec, path, lang = lang)
    back <- read_form_docx(path)
    expect_identical(canonical_spec(back), canonical_spec(spec),
                     info = paste("chrome language", lang))
    unlink(path)
  }
})

test_that("a two-language form reads its suffixed keys back", {
  skip_on_cran()
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)

  spec <- lss_spec(
    title = c(fr = "Enquete bilingue", en = "Bilingual survey"),
    languages = c("fr", "en"),
    welcome = c(fr = "Bienvenue.", en = "Welcome."),
    end_text = c(fr = "Merci.", en = "Thank you."),
    groups = list(list(
      title = c(fr = "Profil", en = "Profile"),
      description = c(fr = "Quelques questions.", en = "A few questions."),
      questions = list(
        list(code = "q1", kind = "single", mandatory = TRUE,
             text = c(fr = "Participez-vous ?", en = "Do you take part?"),
             help = c(fr = "Une seule reponse.", en = "One answer only."),
             other_position = "end",
             options = list(
               list(text = c(fr = "Oui", en = "Yes")),
               list(text = c(fr = "Non", en = "No")),
               list(text = c(fr = "Autre situation", en = "Another situation"),
                    other = TRUE))),
        list(code = "q2", kind = "multiple", relevance = "q1 = 1",
             text = c(fr = "Lesquelles ?", en = "Which ones?"),
             max_answers = 2,
             options = list(
               list(text = c(fr = "La cantine", en = "The canteen")),
               list(text = c(fr = "La creche", en = "Childcare")),
               list(text = c(fr = "Aucune", en = "None"), exclusive = TRUE)))))),
    quotas = list(list(
      question = "q1", code = "2", limit = 0L,
      name = c(fr = "Refus", en = "Declined"),
      message = c(fr = "Merci quand meme.", en = "Thank you anyway.")))
  )

  write_form_docx(spec, path, lang = "fr")
  back <- read_form_docx(path)
  expect_identical(canonical_spec(back), canonical_spec(spec))
  expect_identical(back$languages, c("fr", "en"))
})

test_that("the blank template reads back as the example specification", {
  # Exhaustive by design -- every authorable kind, or every chrome
  # language -- and each pass writes and re-reads a whole Word document.
  # It stays exhaustive locally and in CI; on CRAN the refusals below
  # cover the reader, and the smaller round trips cover the contract.
  skip_on_cran()
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  kinds <- c("single", "dropdown", "multiple", "array", "array5", "ranking",
             "multitext", "text", "date", "display")
  lss_template_docx(path, lang = "fr", kinds = kinds)

  back <- read_form_docx(path)
  expect_identical(canonical_spec(back),
                   canonical_spec(lss_example_spec(kinds = kinds, lang = "fr")))
})

test_that("a fixture built row by row reads back", {
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  form_fixture(path, form_blocks())

  spec <- read_form_docx(path)
  expect_s3_class(spec, "lss_spec")
  expect_identical(spec$languages, "fr")
  q <- spec$groups[[1L]]$questions[[1L]]
  expect_identical(q$code, "Q1")
  expect_identical(q$kind, "single")
  expect_true(q$mandatory)
  expect_identical(vapply(q$options, function(o) o$code, character(1)),
                   c("1", "2"))
})

test_that("a key in the former spelling of the French pack still reads", {
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  # The keys as the pack wrote them before its typography: "Texte d'accueil"
  # with a straight apostrophe, "Position de" with plain spaces inside its
  # guillemets. Quotes and spaces are folded away: a form filled then reads.
  chrome <- lss_chrome_strings("fr")
  old_welcome <- "Texte d'accueil"
  old_position <- "Position de \u00AB Autre \u00BB"
  expect_identical(form_norm(old_welcome), form_norm(chrome$welcome_text_title))
  expect_identical(form_norm(old_position),
                   form_norm(chrome$form_other_position))
  blocks <- form_set_row(form_blocks(chrome), 3L, chrome$item_options,
                         c("1 = Oui", "2 = Non", "Autre"))
  blocks[[1L]]$rows[[3L]] <- list(old_welcome, "Bonjour.")
  blocks[[3L]]$rows[[7L]] <- list(old_position, "Fin")
  form_fixture(path, blocks)
  spec <- read_form_docx(path)
  expect_identical(spec$welcome$fr, "Bonjour.")
  expect_identical(spec$groups[[1L]]$questions[[1L]]$other_position, "end")
})


# ---- the file and its marker -------------------------------------------------

test_that("a file that is not a .docx is refused", {
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  writeLines("this is not a zip archive", path)
  expect_error(read_form_docx(path), class = "lssdoc_bad_form_file")
  expect_error(read_form_docx(tempfile(fileext = ".docx")),
               class = "lssdoc_bad_form_file")
  expect_error(read_form_docx(42), class = "lssdoc_bad_form_file")
})

test_that("a document without the version property is refused by cause", {
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  form_fixture(path, form_blocks(), version = NA_character_)

  expect_error(read_form_docx(path), class = "lssdoc_bad_form_marker")
  expect_error(read_form_docx(path), regexp = "lssdoc-template-version")
  # the message names the three known causes
  msg <- tryCatch(read_form_docx(path), error = conditionMessage)
  expect_match(msg, "Document Inspector|pasted|not generated by lssdoc")
})

test_that("a document of another contract version is refused", {
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  form_fixture(path, form_blocks(), version = "99")
  expect_error(read_form_docx(path), class = "lssdoc_bad_form_marker")
  expect_error(read_form_docx(path), regexp = "99")
  expect_error(read_form_docx(path), regexp = "update lssdoc to read it")
})

# The custom properties part of a form, carrying one template version.
custom_part <- function(version) {
  xml2::read_xml(paste0(
    "<Properties xmlns=\"http://schemas.openxmlformats.org/officeDocument/",
    "2006/custom-properties\" xmlns:vt=\"http://schemas.openxmlformats.org/",
    "officeDocument/2006/docPropsVTypes\"><property ",
    "fmtid=\"{D5CDD505-2E9C-101B-9397-08002B2CF9AE}\" pid=\"2\" ",
    "name=\"lssdoc-template-version\"><vt:lpwstr>", version,
    "</vt:lpwstr></property></Properties>"))
}

test_that("every version from 1 to the current one is read", {
  for (v in seq_len(LSS_FORM_VERSION)) {
    expect_identical(form_marker("form.docx", list(custom = custom_part(v))),
                     v)
  }
})

test_that("a later version says to update lssdoc, any other to regenerate", {
  header <- paste0("this version of lssdoc reads versions 1 to ",
                   LSS_FORM_VERSION, ")")
  why <- function(version) {
    err <- expect_error(
      form_marker("form.docx", list(custom = custom_part(version))),
      class = "lssdoc_bad_form_marker")
    expect_s3_class(err, "lssdoc_bad_form")
    msg <- conditionMessage(err)
    expect_match(msg, paste0("version \"", version, "\" is not supported"),
                 fixed = TRUE, info = version)
    expect_match(msg, header, fixed = TRUE, info = version)
    msg
  }
  later <- why(as.character(LSS_FORM_VERSION + 1L))
  expect_match(later, "written by a later version of lssdoc: update lssdoc",
               fixed = TRUE)
  expect_false(grepl("Regenerate", later, fixed = TRUE))
  for (version in c("0", "-1", "deux", "2.5", "1e0")) {
    msg <- why(version)
    expect_match(msg, "Regenerate the form", fixed = TRUE, info = version)
    expect_false(grepl("update lssdoc", msg, fixed = TRUE), info = version)
  }
})

test_that("form_marker() reads the property from a path alone", {
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  form_fixture(path, form_blocks())
  expect_identical(form_marker(path), as.integer(LSS_FORM_VERSION))
})


# ---- structural refusals ------------------------------------------------------

test_that("tracked changes and content controls are refused", {
  ctx <- form_test_ctx()
  ins <- form_xml("<w:p><w:ins><w:r><w:t>added</w:t></w:r></w:ins></w:p>")
  expect_error(form_refuse_document_features(ins, ctx),
               class = "lssdoc_bad_form_layout")
  expect_error(form_refuse_document_features(ins, ctx), regexp = "tracked changes")

  del <- form_xml("<w:p><w:del><w:r><w:delText>gone</w:delText></w:r></w:del></w:p>")
  expect_error(form_refuse_document_features(del, ctx),
               class = "lssdoc_bad_form_layout")

  sdt <- form_xml("<w:sdt><w:sdtContent><w:p><w:r><w:t>x</w:t></w:r></w:p></w:sdtContent></w:sdt>")
  expect_error(form_refuse_document_features(sdt, ctx),
               class = "lssdoc_bad_form_layout")
  expect_error(form_refuse_document_features(sdt, ctx), regexp = "content control")

  clean <- form_xml("<w:p><w:r><w:t>plain</w:t></w:r></w:p>")
  expect_null(form_refuse_document_features(clean, ctx))
})

test_that("a nested table and a merged cell are refused, with the row named", {
  ctx <- form_test_ctx()
  cell <- function(inner) paste0("<w:tc>", inner, "</w:tc>")
  para <- function(text) paste0("<w:p><w:r><w:t>", text, "</w:t></w:r></w:p>")
  grid2 <- "<w:tblGrid><w:gridCol/><w:gridCol/></w:tblGrid>"

  nested <- form_tbl_xml(paste0(
    grid2, "<w:tr>", cell(para("Type")),
    cell(paste0("<w:tbl>", grid2, "<w:tr>", cell(para("x")), cell(para("y")),
                "</w:tr></w:tbl>")),
    "</w:tr>"))
  expect_error(form_table_rows(nested, 3L, ctx), class = "lssdoc_bad_form_layout")
  expect_error(form_table_rows(nested, 3L, ctx), regexp = "nested table")

  merged <- form_tbl_xml(paste0(
    grid2, "<w:tr>", cell(para("Type")), cell(para("single")), "</w:tr>",
    "<w:tr>",
    "<w:tc><w:tcPr><w:gridSpan w:val=\"2\"/></w:tcPr>", para("both"), "</w:tc>",
    "</w:tr>"))
  expect_error(form_table_rows(merged, 2L, ctx), class = "lssdoc_bad_form_layout")
  expect_error(form_table_rows(merged, 2L, ctx), regexp = "row 2")

  vmerge <- form_tbl_xml(paste0(
    grid2, "<w:tr>",
    "<w:tc><w:tcPr><w:vMerge w:val=\"restart\"/></w:tcPr>", para("Type"), "</w:tc>",
    cell(para("single")), "</w:tr>"))
  expect_error(form_table_rows(vmerge, 1L, ctx), class = "lssdoc_bad_form_layout")

  three <- form_tbl_xml(paste0(
    "<w:tblGrid><w:gridCol/><w:gridCol/><w:gridCol/></w:tblGrid>",
    "<w:tr>", cell(para("a")), cell(para("b")), cell(para("c")), "</w:tr>"))
  expect_error(form_table_rows(three, 1L, ctx), class = "lssdoc_bad_form_layout")
  expect_error(form_table_rows(three, 1L, ctx), regexp = "3 columns")

  ragged <- form_tbl_xml(paste0(
    grid2, "<w:tr>", cell(para("only one")), "</w:tr>"))
  expect_error(form_table_rows(ragged, 1L, ctx), class = "lssdoc_bad_form_layout")
})

test_that("a merged cell written by flextable is refused end to end", {
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  chrome <- lss_chrome_strings("fr")

  df <- data.frame(key = c(chrome$form_block_survey, chrome$form_title),
                   value = c("", "Titre"), stringsAsFactors = FALSE)
  ft <- flextable::delete_part(flextable::flextable(df), part = "header")
  ft <- flextable::merge_at(ft, i = 2L, j = 1:2, part = "body")
  doc <- officer::read_docx()
  doc <- flextable::body_add_flextable(doc, ft)
  doc <- officer::set_doc_properties(
    doc, values = list(`lssdoc-template-version` = as.character(LSS_FORM_VERSION)))
  print(doc, target = path)

  expect_error(read_form_docx(path), class = "lssdoc_bad_form_layout")
})

test_that("a three-column block written by flextable is refused end to end", {
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  chrome <- lss_chrome_strings("fr")

  df <- data.frame(key = c(chrome$form_block_survey, chrome$form_title),
                   value = c("", "Titre"), extra = c("", "de trop"),
                   stringsAsFactors = FALSE)
  ft <- flextable::delete_part(flextable::flextable(df), part = "header")
  doc <- officer::read_docx()
  doc <- flextable::body_add_flextable(doc, ft)
  doc <- officer::set_doc_properties(
    doc, values = list(`lssdoc-template-version` = as.character(LSS_FORM_VERSION)))
  print(doc, target = path)

  expect_error(read_form_docx(path), class = "lssdoc_bad_form_layout")
  expect_error(read_form_docx(path), regexp = "column")
})

test_that("Word's automatic list numbering is detected and refused", {
  ctx <- form_test_ctx()
  numbered <- xml2::read_xml(paste0(
    "<w:tc xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">",
    "<w:p><w:pPr><w:numPr><w:ilvl w:val=\"0\"/><w:numId w:val=\"3\"/></w:numPr>",
    "</w:pPr><w:r><w:t>Oui</w:t></w:r></w:p>",
    "<w:p><w:r><w:t>Non</w:t></w:r></w:p></w:tc>"))
  cell <- form_cell_lines(numbered)
  expect_true(cell$numbered)
  expect_identical(cell$lines, c("Oui", "Non"))

  # numId 0 is Word's "no list", and must not trip the refusal
  plain <- xml2::read_xml(paste0(
    "<w:tc xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">",
    "<w:p><w:pPr><w:numPr><w:numId w:val=\"0\"/></w:numPr></w:pPr>",
    "<w:r><w:t>Oui</w:t></w:r></w:p></w:tc>"))
  expect_false(form_cell_lines(plain)$numbered)

  block <- list(kind = "question", rows = list(list(
    table = 3L, row = 6L, key_lines = "Options",
    value_lines = c("Oui", "Non"), numbered = TRUE)))
  expect_error(form_block_entries(block, ctx), class = "lssdoc_bad_form_layout")
  expect_error(form_block_entries(block, ctx), regexp = "automatic list")
})

test_that("a paragraph is cut on soft returns and keeps its runs together", {
  p <- xml2::read_xml(paste0(
    "<w:p xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">",
    "<w:r><w:t xml:space=\"preserve\">1 = Pre</w:t></w:r>",
    "<w:r><w:t>mier</w:t></w:r>",
    "<w:r><w:br/></w:r>",
    "<w:r><w:t>2 = Second</w:t></w:r>",
    "<w:r><w:br w:type=\"page\"/></w:r>",
    "</w:p>"))
  expect_identical(form_para_lines(p), c("1 = Premier", "2 = Second"))
})


# ---- block and key errors -----------------------------------------------------

test_that("a table that does not open a block is refused", {
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  chrome <- lss_chrome_strings("fr")
  blocks <- form_blocks(chrome)
  blocks[[1L]]$title <- "Bloc inconnu"
  form_fixture(path, blocks)
  expect_error(read_form_docx(path), class = "lssdoc_bad_form_block")
})

test_that("an unknown field is refused and the accepted labels are listed", {
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  blocks <- form_add_row(form_blocks(), 3L, "Couleur", "bleue")
  form_fixture(path, blocks)
  expect_error(read_form_docx(path), class = "lssdoc_bad_form_key")
  expect_error(read_form_docx(path), regexp = "Couleur")
})

test_that("the same field twice in one block is refused", {
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  chrome <- lss_chrome_strings("fr")
  blocks <- form_add_row(form_blocks(chrome), 3L, chrome$meta_type, "multiple")
  form_fixture(path, blocks)
  expect_error(read_form_docx(path), class = "lssdoc_bad_form_key")
  expect_error(read_form_docx(path), regexp = "twice")
})

test_that("a value without a label is refused", {
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  blocks <- form_add_row(form_blocks(), 3L, "", "une note egaree")
  form_fixture(path, blocks)
  expect_error(read_form_docx(path), class = "lssdoc_bad_form_key")
})

test_that("a language suffix that is not declared is refused", {
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  chrome <- lss_chrome_strings("fr")
  blocks <- form_set_row(form_blocks(chrome), 3L, chrome$form_wording, "")
  blocks <- form_add_row(blocks, 3L, paste0(chrome$form_wording, " [xx]"),
                         "Participez-vous ?")
  form_fixture(path, blocks)
  expect_error(read_form_docx(path), class = "lssdoc_bad_form_key")
  expect_error(read_form_docx(path), regexp = "xx")
})

test_that("a language suffix on a field that takes none is refused", {
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  chrome <- lss_chrome_strings("fr")
  blocks <- form_set_row(form_blocks(chrome), 3L, chrome$meta_type, "")
  blocks <- form_add_row(blocks, 3L, paste0(chrome$meta_type, " [fr]"), "single")
  form_fixture(path, blocks)
  expect_error(read_form_docx(path), class = "lssdoc_bad_form_key")
  expect_error(read_form_docx(path), regexp = "no language suffix")
})

test_that("a question before any group block is refused", {
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  blocks <- form_blocks()
  form_fixture(path, blocks[c(1L, 3L)])
  expect_error(read_form_docx(path), class = "lssdoc_bad_form_block")
  expect_error(read_form_docx(path), regexp = "before any")
})

test_that("a group with no question is refused", {
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  blocks <- form_blocks()
  form_fixture(path, blocks[c(1L, 2L)])
  expect_error(read_form_docx(path), class = "lssdoc_bad_form_block")
  expect_error(read_form_docx(path), regexp = "no question")
})

test_that("a duplicate question code is refused", {
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  blocks <- form_blocks()
  blocks <- c(blocks, list(blocks[[3L]]))
  form_fixture(path, blocks)
  expect_error(read_form_docx(path), class = "lssdoc_bad_form_value")
  expect_error(read_form_docx(path), regexp = "duplicate")
  # and the author is told where the first occurrence is: survey, group,
  # question make the first Q1 block table 3
  expect_error(read_form_docx(path), regexp = "already used by table 3")
})

test_that("a question block with no code, or a bad one, is refused", {
  # A battery: one whole Word document written and parsed per case.
  # Exhaustive locally and in CI; the single-document refusals around
  # it keep the reader covered on CRAN.
  skip_on_cran()
  skip_if_no_docx()
  blocks <- form_blocks()

  no_code <- tempfile(fileext = ".docx")
  on.exit(unlink(no_code), add = TRUE)
  b1 <- blocks
  b1[[3L]]$value <- ""
  form_fixture(no_code, b1)
  expect_error(read_form_docx(no_code), class = "lssdoc_bad_form_block")

  bad_code <- tempfile(fileext = ".docx")
  on.exit(unlink(bad_code), add = TRUE)
  b2 <- blocks
  b2[[3L]]$value <- "1 mauvais"
  form_fixture(bad_code, b2)
  expect_error(read_form_docx(bad_code), class = "lssdoc_bad_form_value")
})

test_that("text next to a block title that is not a question is refused", {
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  blocks <- form_blocks()
  blocks[[2L]]$value <- "un commentaire"
  form_fixture(path, blocks)
  expect_error(read_form_docx(path), class = "lssdoc_bad_form_block")
})


# ---- value errors -------------------------------------------------------------

test_that("a required field left empty is refused", {
  # A battery: one whole Word document written and parsed per case.
  # Exhaustive locally and in CI; the single-document refusals around
  # it keep the reader covered on CRAN.
  skip_on_cran()
  skip_if_no_docx()
  chrome <- lss_chrome_strings("fr")

  no_wording <- tempfile(fileext = ".docx")
  on.exit(unlink(no_wording), add = TRUE)
  form_fixture(no_wording, form_set_row(form_blocks(chrome), 3L,
                                        chrome$form_wording, ""))
  expect_error(read_form_docx(no_wording), class = "lssdoc_bad_form_value")

  no_langs <- tempfile(fileext = ".docx")
  on.exit(unlink(no_langs), add = TRUE)
  form_fixture(no_langs, form_set_row(form_blocks(chrome), 1L,
                                      chrome$cover_languages, ""))
  expect_error(read_form_docx(no_langs), class = "lssdoc_bad_form_value")

  no_options <- tempfile(fileext = ".docx")
  on.exit(unlink(no_options), add = TRUE)
  form_fixture(no_options, form_set_row(form_blocks(chrome), 3L,
                                        chrome$item_options, ""))
  expect_error(read_form_docx(no_options), class = "lssdoc_bad_form_value")

  too_few <- tempfile(fileext = ".docx")
  on.exit(unlink(too_few), add = TRUE)
  form_fixture(too_few, form_set_row(form_blocks(chrome), 3L,
                                     chrome$item_options, "1 = Oui"))
  expect_error(read_form_docx(too_few), class = "lssdoc_bad_form_value")
  expect_error(read_form_docx(too_few), regexp = "at least 2")
})

test_that("an unknown or ambiguous type is refused", {
  # A battery: one whole Word document written and parsed per case.
  # Exhaustive locally and in CI; the single-document refusals around
  # it keep the reader covered on CRAN.
  skip_on_cran()
  skip_if_no_docx()
  chrome <- lss_chrome_strings("fr")

  unknown <- tempfile(fileext = ".docx")
  on.exit(unlink(unknown), add = TRUE)
  form_fixture(unknown, form_set_row(form_blocks(chrome), 3L, chrome$meta_type,
                                     "questionnaire"))
  expect_error(read_form_docx(unknown), class = "lssdoc_bad_form_value")
  expect_error(read_form_docx(unknown), regexp = "unknown type")

  ambiguous <- tempfile(fileext = ".docx")
  on.exit(unlink(ambiguous), add = TRUE)
  form_fixture(ambiguous, form_set_row(form_blocks(chrome), 3L, chrome$meta_type,
                                       chrome$type_single_choice))
  expect_error(read_form_docx(ambiguous), class = "lssdoc_bad_form_value")
  expect_error(read_form_docx(ambiguous), regexp = "ambiguous")

  # a label that names exactly one kind is accepted
  ctx <- form_test_ctx()
  expect_identical(form_parse_kind("Classement", ctx, "Type"), "ranking")
  expect_identical(form_parse_kind("Ranking", ctx, "Type"), "ranking")
  expect_identical(form_parse_kind("Array, 5-point scale", ctx, "Type"), "array5")
})

test_that("a malformed option line is refused, line by line", {
  # One whole Word document per malformed line, eight of them: the
  # battery is worth its seconds locally and in CI, not on CRAN.
  skip_on_cran()
  skip_if_no_docx()
  chrome <- lss_chrome_strings("fr")

  # Wider than any code LimeSurvey stores anywhere: the reader itself refuses
  # it, since past that width the left side of `=` cannot be a code at all.
  long_code <- tempfile(fileext = ".docx")
  on.exit(unlink(long_code), add = TRUE)
  form_fixture(long_code, form_set_row(form_blocks(chrome), 3L, chrome$item_options,
                                       c("abcdefghijklmnopqrstu = Oui", "2 = Non")))
  expect_error(read_form_docx(long_code), class = "lssdoc_bad_form_value")
  expect_error(read_form_docx(long_code), regexp = "invalid code")

  # Between the two widths: a single choice stores its options as ANSWERS, in
  # five characters, so the specification refuses it at assembly -- with the
  # storage named, not the field.
  answer_code <- tempfile(fileext = ".docx")
  on.exit(unlink(answer_code), add = TRUE)
  form_fixture(answer_code, form_set_row(form_blocks(chrome), 3L, chrome$item_options,
                                         c("abcdef = Oui", "2 = Non")))
  expect_error(read_form_docx(answer_code), class = "lssdoc_bad_form_spec")
  expect_error(read_form_docx(answer_code), regexp = "stores this list as answers")

  # The same code on a multiple choice, whose options are stored as
  # SUBQUESTIONS (20 characters), is a valid code and reads back verbatim.
  sq_code <- tempfile(fileext = ".docx")
  on.exit(unlink(sq_code), add = TRUE)
  blocks <- form_set_row(form_blocks(chrome), 3L, chrome$meta_type, "multiple")
  blocks <- form_set_row(blocks, 3L, chrome$item_options,
                         c("STRESS = Stress", "2 = Non"))
  form_fixture(sq_code, blocks)
  spec <- read_form_docx(sq_code)
  expect_identical(spec$groups[[1L]]$questions[[1L]]$options[[1L]]$code, "STRESS")

  empty_label <- tempfile(fileext = ".docx")
  on.exit(unlink(empty_label), add = TRUE)
  form_fixture(empty_label, form_set_row(form_blocks(chrome), 3L,
                                         chrome$item_options, c("1 =", "2 = Non")))
  expect_error(read_form_docx(empty_label), class = "lssdoc_bad_form_value")

  duplicate <- tempfile(fileext = ".docx")
  on.exit(unlink(duplicate), add = TRUE)
  form_fixture(duplicate, form_set_row(form_blocks(chrome), 3L, chrome$item_options,
                                       c("1 = Oui", "1 = Non")))
  expect_error(read_form_docx(duplicate), class = "lssdoc_bad_form_value")
  expect_error(read_form_docx(duplicate), regexp = "twice")

  two_others <- tempfile(fileext = ".docx")
  on.exit(unlink(two_others), add = TRUE)
  form_fixture(two_others, form_set_row(form_blocks(chrome), 3L, chrome$item_options,
                                        c("1 = Oui", "Autre", "Autre = Encore")))
  expect_error(read_form_docx(two_others), class = "lssdoc_bad_form_value")
})

test_that("a field that does not apply to the kind is refused when filled", {
  # A battery: one whole Word document written and parsed per case.
  # Exhaustive locally and in CI; the single-document refusals around
  # it keep the reader covered on CRAN.
  skip_on_cran()
  skip_if_no_docx()
  chrome <- lss_chrome_strings("fr")
  blocks <- form_set_row(form_blocks(chrome), 3L, chrome$meta_type, "text")
  blocks <- form_set_row(blocks, 3L, chrome$item_options, "1 = Oui")

  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  form_fixture(path, blocks)
  expect_error(read_form_docx(path), class = "lssdoc_bad_form_key")
  expect_error(read_form_docx(path), regexp = "does not apply")

  # blank, the very same row is ignored: an author may change the type
  # without deleting the rows the old type used
  ok <- tempfile(fileext = ".docx")
  on.exit(unlink(ok), add = TRUE)
  blank <- form_set_row(form_blocks(chrome), 3L, chrome$meta_type, "text")
  blank <- form_set_row(blank, 3L, chrome$item_options, "")
  form_fixture(ok, blank)
  spec <- read_form_docx(ok)
  expect_identical(spec$groups[[1L]]$questions[[1L]]$kind, "text")
})

test_that("the position of Other, the caps and the quota fields are validated", {
  ctx <- form_test_ctx()
  expect_identical(form_parse_other_position("Fin", ctx, "Position")$position, "end")
  expect_identical(form_parse_other_position("D\u00E9but", ctx, "Position")$position,
                   "beginning")
  after <- form_parse_other_position("Apr\u00E8s A3", ctx, "Position")
  expect_identical(after$position, "specific")
  expect_identical(after$code, "A3")
  # an author on a keyboard without accents types "Apres A3": the
  # accent-insensitive fallback must still hand back the code AS TYPED --
  # `A3`, never `a3`, since LimeSurvey answer codes are case-sensitive
  unaccented <- form_parse_other_position("Apres A3", ctx, "Position")
  expect_identical(unaccented$position, "specific")
  expect_identical(unaccented$code, "A3")
  expect_identical(form_parse_other_position("APRES A3", ctx, "Position")$code, "A3")
  es <- form_test_ctx(lang = "es")
  expect_identical(form_parse_other_position("Despues de A3", es, "Position")$code,
                   "A3")
  expect_identical(form_parse_other_position("specific:2", ctx, "Position")$code, "2")
  expect_error(form_parse_other_position("au milieu", ctx, "Position"),
               class = "lssdoc_bad_form_value")

  expect_identical(form_parse_integer("3", ctx, "Max"), 3L)
  expect_error(form_parse_integer("trois", ctx, "Max"),
               class = "lssdoc_bad_form_value")
  expect_error(form_parse_integer("0", ctx, "Max"), class = "lssdoc_bad_form_value")
  expect_identical(form_parse_integer("0", ctx, "Limite", min = 0L), 0L)

  expect_identical(form_parse_quota_action("terminer le questionnaire", ctx, "Action"),
                   "terminate")
  expect_identical(form_parse_quota_action("1", ctx, "Action"), "terminate")
  expect_error(form_parse_quota_action("laisser le r\u00E9pondant modifier", ctx,
                                       "Action"),
               class = "lssdoc_bad_form_value")
  expect_error(form_parse_quota_action("rien", ctx, "Action"),
               class = "lssdoc_bad_form_value")

  expect_identical(form_parse_condition("Q1 = 2", ctx, "Condition"),
                   list(question = "Q1", code = "2"))
  expect_error(form_parse_condition("Q1 in [1, 2]", ctx, "Condition"),
               class = "lssdoc_bad_form_value")
  expect_error(form_parse_condition("Q1 = autre", ctx, "Condition"),
               class = "lssdoc_bad_form_value")
})

test_that("LimeSurvey's caption of the default position reads as none", {
  ctx <- form_test_ctx()
  # the caption of any of the five packs, whatever the language of the form
  for (lang in FORM_CHROME_LANGS) {
    caption <- lss_chrome_strings(lang)$form_other_position_default
    expect_null(form_parse_other_position(caption, ctx, "Position")$position,
                info = lang)
  }
  # LimeSurvey's own caption of the value, as its 7.14.0 .mo files give it,
  # in a French form and in a Spanish one
  expect_identical(unname(FORM_LS_OTHER_DEFAULT), c(
    "Before 'No Answer'", "Avant 'Sans R\u00E9ponse'", "Vor 'Keine Antwort'",
    "Antes de \"No hay respuesta\"", "Prima di 'Nessuna risposta'"))
  es <- form_test_ctx(lang = "es")
  for (lang in names(FORM_LS_OTHER_DEFAULT)) {
    caption <- FORM_LS_OTHER_DEFAULT[[lang]]
    expect_null(form_parse_other_position(caption, ctx, "Position")$position,
                info = lang)
    expect_null(form_parse_other_position(caption, es, "Position")$position,
                info = lang)
  }
  # Word's curly quotes and capitals change nothing, and LimeSurvey's value
  # word is read too
  curly <- paste0("avant ", intToUtf8(0x2018), "SANS R", intToUtf8(0xC9),
                  "PONSE", intToUtf8(0x2019))
  expect_null(form_parse_other_position(curly, ctx, "Position")$position)
  expect_null(form_parse_other_position("Default", ctx, "Position")$position)
  # an unknown position lists the caption among the accepted ones
  err <- expect_error(form_parse_other_position("au milieu", ctx, "Position"),
                      class = "lssdoc_bad_form_value")
  expect_match(gsub("\\s+", " ", conditionMessage(err)), "Sans r\u00E9ponse",
               fixed = TRUE)
})

test_that("what lss_spec() refuses comes back as a form error", {
  skip_on_cran()
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  chrome <- lss_chrome_strings("fr")
  blocks <- form_set_row(form_blocks(chrome), 3L, chrome$meta_type, "multiple")
  blocks <- form_set_row(blocks, 3L, chrome$item_options,
                         c("1 = La cantine", "2 = La creche"))
  blocks <- form_add_row(blocks, 3L, chrome$form_max_answers, "5")
  form_fixture(path, blocks)

  expect_error(read_form_docx(path), class = "lssdoc_bad_form_spec")
  expect_error(read_form_docx(path), class = "lssdoc_bad_form")
  expect_error(read_form_docx(path), class = "lssdoc_bad_spec")
  expect_error(read_form_docx(path), regexp = "Q1")

  # the block AND the form label of the offending field are named
  out <- check_form_docx(path)
  expect_true(any(out$class == "lssdoc_bad_form_spec"))
  expect_identical(out$code[out$class == "lssdoc_bad_form_spec"], "Q1")
  expect_identical(out$field[out$class == "lssdoc_bad_form_spec"],
                   chrome$form_max_answers)
})

test_that("a spec error names the question it is about, not a shorter code", {
  skip_on_cran()
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  chrome <- lss_chrome_strings("fr")

  # Q1 is valid; Q10 is not. Matching the code against the message by
  # substring made `Q1` -- scanned first -- steal the error about `Q10`.
  blocks <- form_blocks(chrome)
  q10 <- blocks[[3L]]
  q10$value <- "Q10"
  q10$rows <- list(
    list(chrome$meta_type, "multiple"),
    list(chrome$form_wording, "Pourquoi ?"),
    list(chrome$item_options, c("1 = La cantine", "2 = La creche")),
    list(chrome$form_max_answers, "5"))
  form_fixture(path, c(blocks, list(q10)))

  expect_error(read_form_docx(path), class = "lssdoc_bad_form_spec")
  expect_error(read_form_docx(path), regexp = "Q10")

  out <- check_form_docx(path)
  spec_rows <- out[out$class == "lssdoc_bad_form_spec", , drop = FALSE]
  expect_identical(nrow(spec_rows), 1L)
  expect_identical(spec_rows$code, "Q10")
  expect_identical(spec_rows$field, chrome$form_max_answers)
  expect_match(spec_rows$block, "Q10")
})


# ---- stray text and the dry run ------------------------------------------------

test_that("text outside the blocks warns without blocking the read", {
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  form_fixture(path, form_blocks(), stray = "Note pour plus tard")

  expect_warning(spec <- read_form_docx(path), class = "lssdoc_form_stray_text")
  expect_s3_class(spec, "lss_spec")
})

test_that("check_form_docx() collects every problem and prints them", {
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  chrome <- lss_chrome_strings("fr")

  blocks <- form_blocks(chrome)
  blocks <- form_add_row(blocks, 3L, "Couleur", "bleue")
  second <- blocks[[3L]]
  second$value <- "Q2"
  second$rows <- list(
    list(chrome$meta_type, "wobble"),
    list(chrome$form_wording, ""))
  blocks <- c(blocks, list(second))
  form_fixture(path, blocks, stray = "Une note egaree")

  out <- check_form_docx(path)
  expect_s3_class(out, "lss_form_check")
  expect_s3_class(out, "data.frame")
  expect_identical(names(out),
                   c("severity", "class", "block", "code", "field", "message"))
  expect_gte(nrow(out), 3L)
  expect_true(any(out$class == "lssdoc_bad_form_key"))
  expect_true(any(out$class == "lssdoc_bad_form_value"))
  expect_true(any(out$severity == "warning"))
  # the question code is carried by the rows of the block it came from
  expect_true(any(out$code == "Q2", na.rm = TRUE))
  # cli writes its own output to the message stream, as print.lss_audit() does
  printed <- paste(utils::capture.output(print(out), type = "message"),
                   collapse = "\n")
  expect_match(printed, "form check")
  expect_match(printed, "problem")
  expect_match(printed, "unknown field")
  capped <- paste(utils::capture.output(print(out, n = 1L), type = "message"),
                  collapse = "\n")
  expect_match(capped, "more problem")
})

test_that("check_form_docx() reports a clean document as clean", {
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  form_fixture(path, form_blocks())
  out <- check_form_docx(path)
  expect_identical(nrow(out), 0L)
  printed <- paste(utils::capture.output(print(out), type = "message"),
                   collapse = "\n")
  expect_match(printed, "No problems")
})

test_that("check_form_docx() reports a fatal problem alone", {
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  form_fixture(path, form_blocks(), version = NA_character_)
  out <- check_form_docx(path)
  expect_identical(nrow(out), 1L)
  expect_identical(out$class, "lssdoc_bad_form_marker")
})

test_that("a table that does not open a block is refused, wherever it sits", {
  skip_on_cran()
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  chrome <- lss_chrome_strings("fr")

  # a block closes at every table boundary: a table whose first row carries an
  # ordinary key (a deleted title row, a block Word split in two, an unrelated
  # table pasted in) must be refused, NOT appended to the block above -- where
  # its rows would come back as duplicate fields of the wrong question
  blocks <- form_blocks(chrome)
  stray <- list(title = chrome$meta_type, value = "single",
                rows = list(list(chrome$meta_mandatory, "Non")))
  q2 <- blocks[[3L]]
  q2$value <- "Q2"
  q2$rows <- list(list(chrome$meta_type, "wobble"),
                  list(chrome$form_wording, "Et ensuite ?"))
  form_fixture(path, c(blocks, list(stray), list(q2)))

  expect_error(read_form_docx(path), class = "lssdoc_bad_form_block")
  expect_error(read_form_docx(path), regexp = "does not start with a block title row")

  # and in check mode the stray table is one problem among the others, not a
  # wall the scan stops at: the bad Type of the block AFTER it is reported too
  out <- check_form_docx(path)
  expect_true(any(out$class == "lssdoc_bad_form_block"))
  expect_true(any(out$class == "lssdoc_bad_form_value"))
  expect_true(any(out$code == "Q2", na.rm = TRUE))
  expect_match(paste(out$message, collapse = "\n"), "wobble")
  # the orphan table is reported once, not once per row it holds
  expect_identical(sum(grepl("does not start with a block title row", out$message)),
                   1L)
})

test_that("a bad row does not discard the blocks of a pasted table", {
  ctx <- form_new_ctx("fixture.docx", collect = TRUE)
  ctx$chrome <- lss_chrome_strings("fr")
  chrome <- ctx$chrome
  cell <- function(inner) paste0("<w:tc>", inner, "</w:tc>")
  para <- function(text) paste0("<w:p><w:r><w:t>", text, "</w:t></w:r></w:p>")
  grid2 <- "<w:tblGrid><w:gridCol/><w:gridCol/></w:tblGrid>"
  tbl <- form_tbl_xml(paste0(
    grid2,
    "<w:tr>", cell(para(chrome$form_block_question)), cell(para("Q1")), "</w:tr>",
    "<w:tr><w:tc><w:tcPr><w:gridSpan w:val=\"2\"/></w:tcPr>", para("fusionnee"),
    "</w:tc></w:tr>",
    "<w:tr>", cell(para(chrome$meta_type)), cell(para("single")), "</w:tr>"))

  # collect mode keeps the readable rows and records the one bad row
  rows <- form_table_rows(tbl, 2L, ctx)
  expect_length(rows, 2L)
  expect_identical(rows[[2L]]$key_lines, chrome$meta_type)
  expect_length(ctx$problems, 1L)
  expect_identical(ctx$problems[[1L]]$class, "lssdoc_bad_form_layout")

  # strict mode still stops at the first offending row
  strict <- form_test_ctx()
  expect_error(form_table_rows(tbl, 2L, strict), class = "lssdoc_bad_form_layout")
})

test_that("a first group that fails to parse does not orphan its questions", {
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  chrome <- lss_chrome_strings("fr")

  blocks <- form_set_row(form_blocks(chrome), 2L, chrome$form_title, "")
  blocks <- form_set_row(blocks, 3L, chrome$item_options, "1 = Oui")
  form_fixture(path, blocks)

  out <- check_form_docx(path)
  # the empty group title is reported once
  expect_true(any(out$class == "lssdoc_bad_form_value"))
  # and the question is NOT accused of appearing before any group block: a
  # group block WAS seen, it simply did not parse
  expect_false(any(grepl("before any", out$message)))
  # its own problem is reported instead
  expect_match(paste(out$message, collapse = "\n"), "at least 2")
  expect_true(any(out$code == "Q1", na.rm = TRUE))
})


# ---- Word hazards --------------------------------------------------------------

test_that("Word's capitalization does not change what a cell means", {
  ctx <- form_test_ctx()
  expect_identical(form_canon_filter("Count(Q4) >= 2"), "count(Q4) >= 2")
  expect_identical(form_canon_filter("count (Q4)>=2"), "count(Q4)>=2")
  expect_identical(form_canon_filter("Q2 In [1, Autre]"), "Q2 in [1, autre]")
  expect_identical(form_canon_filter("Q2 in [1, Sonstiges]"), "Q2 in [1, autre]")
  expect_identical(form_canon_filter("Q01Single = 1"), "Q01Single = 1")
  expect_identical(form_canon_filter("count(Q4) \u2265 2"), "count(Q4) >= 2")

  # the other keyword is canonicalized in the `code = value` form too: the
  # English template's own hint documents `Q1 = other`, so an author following
  # it must not be refused. Every other value token stays as typed.
  expect_identical(form_canon_filter("Q1 = Other"), "Q1 = autre")
  expect_identical(form_canon_filter("Q1 = Sonstiges"), "Q1 = autre")
  expect_identical(form_canon_filter("Q1 = Otro"), "Q1 = autre")
  expect_identical(form_canon_filter("Q1 = Altro"), "Q1 = autre")
  expect_identical(form_canon_filter("Q1 = Autre"), "Q1 = autre")
  expect_identical(form_canon_filter("Q1 = 1"), "Q1 = 1")
  expect_identical(form_canon_filter("Q1 = A3"), "Q1 = A3")
  expect_identical(form_canon_filter("Q1=Other"), "Q1 = autre")

  expect_identical(form_parse_kind("Single", ctx, "Type"), "single")
  expect_identical(form_parse_kind("ARRAY5", ctx, "Type"), "array5")
  for (yes in c("Oui", "oui", "OUI", "Yes", "Ja", "S\u00ED", "S\u00EC", "y",
                "TRUE", "1")) {
    expect_true(form_parse_mandatory(yes, ctx, "Obligatoire"), info = yes)
  }
  for (no in c("Non", "non", "No", "Nein", "n", "false", "0", "")) {
    expect_false(form_parse_mandatory(no, ctx, "Obligatoire"), info = no)
  }
  expect_error(form_parse_mandatory("soft", ctx, "Obligatoire"),
               class = "lssdoc_bad_form_value")
  expect_error(form_parse_mandatory("peut-\u00EAtre", ctx, "Obligatoire"),
               class = "lssdoc_bad_form_value")
})

test_that("Word's typography does not change what a cell means", {
  ctx <- form_test_ctx()
  # non-breaking spaces and a fullwidth equals sign around the separator
  nbsp <- form_clean_line("1\u00A0=\u00A0Libell\u00E9")
  expect_identical(nbsp, "1 = Libell\u00E9")
  expect_identical(form_parse_item(nbsp, 1L, ctx, "Options"),
                   list(code = "1", text = "Libell\u00E9", other = FALSE))
  full <- form_clean_line("2\uFF1DDeux")
  expect_identical(form_parse_item(full, 2L, ctx, "Options"),
                   list(code = "2", text = "Deux", other = FALSE))

  # a key wrapped in guillemets, and one with a trailing colon
  map <- form_label_map("question", "fr")
  expect_identical(map[[form_norm("\u00AB Libell\u00E9 \u00BB")]], "wording")
  expect_identical(map[[form_norm("Type :")]], "type")
  expect_identical(map[[form_norm("R\u00E9ponses max.")]], "max_answers")
  expect_identical(map[[form_norm("reponses max")]], "max_answers")

  # curly quotes inside a LABEL are content and survive untouched
  label <- "L\u2019ambiance d\u2019\u00E9quipe"
  expect_identical(form_parse_item(form_clean_line(label), 1L, ctx, "Options"),
                   list(code = NA_character_, text = label, other = FALSE))

  # letter codes keep their case
  expect_identical(form_parse_item("A = Alpha", 1L, ctx, "Options"),
                   list(code = "A", text = "Alpha", other = FALSE))
  expect_identical(form_parse_item("Y = Yes", 1L, ctx, "Options")$code, "Y")

  # the reserved word, alone or with a label, in any language
  expect_true(form_parse_item("Autre", 3L, ctx, "Options")$other)
  expect_identical(form_parse_item("Autre", 3L, ctx, "Options")$text, "Autre")
  other <- form_parse_item("Other = Please specify", 3L, ctx, "Options")
  expect_true(other$other)
  expect_identical(other$text, "Please specify")
  expect_true(form_parse_item("Sonstiges", 3L, ctx, "Options")$other)
  # a label that merely contains the word is an ordinary option
  expect_false(form_parse_item("Autre raison", 3L, ctx, "Options")$other)
})

test_that("a filter with != or a box reads as the spec writes it", {
  # the other keyword of any language, after != as after =
  expect_identical(form_canon_filter("Q1 != Autre"), "Q1 != autre")
  expect_identical(form_canon_filter("Q1!=Other"), "Q1 != autre")
  expect_identical(form_canon_filter("Q1 != Sonstiges"), "Q1 != autre")
  expect_identical(form_canon_filter("Q1 != A3"), "Q1 != A3")
  # the sign typed as one character, a non-breaking space before the !
  expect_identical(form_canon_filter("Q1 \u2260 2"), "Q1 != 2")
  expect_identical(form_canon_filter("Q1\u00A0!= 2"), "Q1 != 2")
  # a box keeps its codes and its value as typed
  expect_identical(form_canon_filter("Q2[1] = Y"), "Q2[1] = Y")
  expect_identical(form_canon_filter("Q2[A1] != Y"), "Q2[A1] != Y")
  expect_identical(form_canon_filter("Q2[1] \u2260 Y"), "Q2[1] != Y")
})

test_that("a filter typed with != or a box in a form reaches the spec", {
  skip_on_cran()
  skip_if_no_docx()
  chrome <- lss_chrome_strings("fr")
  blocks <- form_set_row(form_blocks(chrome), 3L, chrome$item_options,
                         c("1 = Oui", "2 = Non", "Autre"))
  question <- function(code, type, filter, options = NULL) {
    b <- blocks[[3L]]
    b$value <- code
    b$rows <- c(list(list(chrome$meta_type, type),
                     list(chrome$meta_filter, filter),
                     list(chrome$form_wording, "Pourquoi ?")),
                if (!is.null(options)) list(list(chrome$item_options, options)))
    b
  }
  blocks <- c(blocks, list(
    question("Q2", "multiple", "", c("1 = La cantine", "2 = La creche")),
    question("Q3", "text", "Q1\u00A0!= Autre"),
    question("Q4", "text", "Q2[1] \u2260 Y"),
    question("Q5", "text", "Q2[2] = Y")))
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  form_fixture(path, blocks)

  qs <- read_form_docx(path)$groups[[1L]]$questions
  expect_identical(vapply(qs[3:5], `[[`, character(1), "relevance"),
                   c("Q1 != autre", "Q2[1] != Y", "Q2[2] = Y"))
  expect_null(qs[[2L]]$relevance)
})

test_that("a curly-quoted label round-trips through a real document", {
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  # curly quotes, guillemets and an em dash are CONTENT and come back untouched
  label <- "L\u2019ambiance d\u2019\u00E9quipe \u2014 \u00AB vraiment \u00BB"
  # a no-break space is content too: the French typography of the author
  nbsp_label <- "Autre\u00A0: pr\u00E9cisez"
  spec <- lss_spec(
    title = "Typographie",
    groups = list(list(title = "G", questions = list(
      list(code = "q1", kind = "single", text = "Qu\u2019en pensez-vous ?",
           options = list(list(text = label), list(text = nbsp_label)))))))
  write_form_docx(spec, path, lang = "fr")
  back <- read_form_docx(path)
  options <- back$groups[[1L]]$questions[[1L]]$options
  expect_identical(options[[1L]]$text$fr, label)
  expect_identical(options[[2L]]$text$fr, nbsp_label)
  expect_false(options[[2L]]$other)
})

test_that("a value cell keeps its no-break spaces, a structural value not", {
  ctx <- form_test_ctx()
  nb <- "\u00A0"
  nn <- "\u202F"
  # both ends trimmed, a no-break space counting as white space there; the
  # other spaces Word inserts read as plain ones
  expect_identical(
    form_clean_line(paste0(nb, nn, " a", nb, "b", nn, "c ", nn),
                    keep_nbsp = TRUE),
    paste0("a", nb, "b", nn, "c"))
  expect_identical(form_clean_line(paste0(nb, " ", nn), keep_nbsp = TRUE), "")
  expect_identical(form_clean_line("a\u2009b", keep_nbsp = TRUE), "a b")
  expect_identical(form_clean_line(paste0("a", nb, "b", nn, "c")), "a b c")
  # `=` with no-break spaces around it: the code reads, the label keeps the
  # ones inside it
  line <- form_clean_line(paste0("1", nb, "=", nn, "Oui", nb, "!", nb),
                          keep_nbsp = TRUE)
  expect_identical(form_parse_item(line, 1L, ctx, "Options"),
                   list(code = "1", text = paste0("Oui", nb, "!"),
                        other = FALSE))
  other <- form_parse_item(paste0("Autre", nn, "=", nb, "Pr\u00E9cisez", nb,
                                  ":"), 3L, ctx, "Options")
  expect_true(other$other)
  expect_identical(other$text, paste0("Pr\u00E9cisez", nb, ":"))
  # a bare label keeps them as typed
  label <- paste0("\u00AB", nb, "Plut\u00F4t", nb, "\u00BB")
  expect_identical(form_parse_item(label, 2L, ctx, "Options"),
                   list(code = NA_character_, text = label, other = FALSE))
  # a no-break space on the left of `=` makes a label, as a plain one does
  verb <- paste0("Le", nb, "salaire = au march\u00E9")
  expect_identical(form_parse_item(verb, 1L, ctx, "Options")$text, verb)
  # the list of languages reads them as separators
  ctx$languages <- NULL
  raw <- list(list(field = "languages", lines = paste0("fr,", nb, "en", nn)))
  expect_identical(form_set_languages(raw, ctx), c("fr", "en"))
})

test_that("a French form keeps the no-break spaces of its texts", {
  skip_on_cran()
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  # Word's French typography: a no-break space before `?` and `:` and inside
  # guillemets, the plain one (U+00A0) and the narrow one (U+202F)
  for (sp in c("\u00A0", "\u202F")) {
    q <- function(x) paste0("\u00AB", sp, x, sp, "\u00BB")
    wording <- paste0("Que pensez-vous de ", q("l\u2019horaire"), sp, "?")
    spec <- lss_spec(
      title = paste0("Enqu\u00EAte", sp, ": le travail"),
      welcome = paste0("Bienvenue dans ", q("Travail"), sp, "!"),
      end_text = paste0("Merci", sp, "!"),
      groups = list(list(
        title = paste0("Profil", sp, ": vous"),
        description = paste0("Questions sur ", q("vous"), "."),
        questions = list(list(
          code = "q1", kind = "single", mandatory = TRUE, text = wording,
          help = paste0("Une seule r\u00E9ponse", sp, ": la plus juste."),
          options = list(
            list(code = "1", text = paste0("Bien", sp, "!")),
            list(code = "2", text = q("Moyen")),
            list(code = "3", text = paste0("Mal", sp, ": trop tard"))))))))
    write_form_docx(spec, path, lang = "fr")
    back <- read_form_docx(path)
    info <- sprintf("U+%04X", utf8ToInt(sp))
    expect_identical(canonical_spec(back), canonical_spec(spec), info = info)
    item <- back$groups[[1L]]$questions[[1L]]
    expect_identical(item$text$fr, wording, info = info)
    expect_identical(item$options[[2L]]$text$fr, q("Moyen"), info = info)
    unlink(path)
  }
  # two specifications that differ by a no-break space in a text differ
  plain <- spec
  plain$title <- list(fr = "Enqu\u00EAte : le travail")
  expect_false(identical(canonical_spec(plain), canonical_spec(spec)))
})

test_that("a no-break space changes no key, code, filter or closed word", {
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  chrome <- lss_chrome_strings("fr")
  nb <- "\u00A0"
  nn <- "\u202F"
  blocks <- form_blocks(chrome)
  # a key with a no-break space before its colon; a language, a code, a
  # kind and a yes/no wrapped in them
  blocks[[1L]]$rows[[2L]] <- list(paste0(chrome$cover_languages, nb, ":"),
                                  paste0(nn, "fr", nb))
  blocks[[3L]]$value <- paste0(nb, "Q1", nn)
  blocks <- form_set_row(blocks, 3L, chrome$meta_type,
                         paste0(nn, "Single", nb))
  blocks <- form_set_row(blocks, 3L, chrome$meta_mandatory, paste0(nb, "Oui"))
  blocks <- form_set_row(blocks, 3L, chrome$form_wording,
                         paste0(nb, "Participez-vous", nb, "?", nn))
  # a help that holds only no-break spaces is empty
  blocks <- form_set_row(blocks, 3L, chrome$item_help, paste0(nb, nn))
  blocks <- form_set_row(blocks, 3L, chrome$item_options,
                         c(paste0("1", nb, "=", nb, "Oui"),
                           paste0(nn, "2", nn, "=", nn, "Non", nb, "!")))
  # a filter typed with no-break spaces around its `=`
  blocks[[4L]] <- list(
    title = chrome$form_block_question, value = "Q2", rows = list(
      list(chrome$meta_type, "text"),
      list(chrome$meta_filter, paste0("Q1", nb, "=", nn, "1", nb)),
      list(chrome$form_wording, "Pourquoi ?")))
  form_fixture(path, blocks)
  spec <- read_form_docx(path)
  expect_identical(spec$languages, "fr")
  q1 <- spec$groups[[1L]]$questions[[1L]]
  q2 <- spec$groups[[1L]]$questions[[2L]]
  expect_identical(q1$code, "Q1")
  expect_identical(q1$kind, "single")
  expect_true(q1$mandatory)
  expect_identical(q1$text$fr, paste0("Participez-vous", nb, "?"))
  expect_null(q1$help)
  expect_identical(vapply(q1$options, function(o) o$code, ""), c("1", "2"))
  expect_identical(q1$options[[1L]]$text$fr, "Oui")
  expect_identical(q1$options[[2L]]$text$fr, paste0("Non", nb, "!"))
  expect_identical(q2$code, "Q2")
  expect_identical(q2$relevance, "Q1 = 1")
})


# ---- the Encrypted row -------------------------------------------------------

# Three questions: two that store their answers encrypted or not, and a text
# display, which has no Encrypted row.
encrypted_spec <- function() {
  lss_spec(title = "Chiffrement", languages = "fr", groups = list(list(
    title = "G", questions = list(
      list(code = "q1", kind = "multiple", text = "Lesquels ?",
           encrypted = TRUE, options = list("Un", "Deux")),
      list(code = "q2", kind = "yesno", text = "Oui ?", encrypted = FALSE),
      list(code = "q3", kind = "display", text = "Merci.")))))
}

flags_of <- function(spec) {
  vapply(spec$groups[[1L]]$questions, `[[`, logical(1), "encrypted")
}

test_that("the storage flag goes through the form and back", {
  skip_on_cran()
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  spec <- encrypted_spec()
  suppressMessages(write_form_docx(spec, path, lang = "fr"))
  back <- read_form_docx(path)
  expect_identical(flags_of(back), c(TRUE, FALSE, FALSE))
  expect_identical(canonical_spec(back), canonical_spec(spec))
  expect_identical(nrow(check_form_docx(path)), 0L)
})

test_that("the Encrypted row reads in the five chrome languages", {
  # the label and the yes / no words of every chrome language, whatever the
  # language of the document
  ctx <- form_test_ctx()
  for (lang in FORM_CHROME_LANGS) {
    chrome <- lss_chrome_strings(lang)
    label <- chrome$form_encrypted
    expect_identical(form_label_map("question", "fr")[[form_norm(label)]],
                     "encrypted", info = lang)
    expect_true(form_parse_mandatory(chrome$mandatory_yes, ctx, label,
                                     soft = FALSE), info = lang)
    expect_false(form_parse_mandatory(chrome$mandatory_no, ctx, label,
                                      soft = FALSE), info = lang)
  }
  # and what an author types instead, as on the Mandatory row
  for (yes in c("TRUE", "true", "1", "y", "x")) {
    expect_true(form_parse_mandatory(yes, ctx, "Chiffr\u00E9", soft = FALSE),
                info = yes)
  }
  for (no in c("FALSE", "false", "0", "n", "")) {
    expect_false(form_parse_mandatory(no, ctx, "Chiffr\u00E9", soft = FALSE),
                 info = no)
  }
  # LimeSurvey's third state belongs to Mandatory: here it is no value
  err <- expect_error(
    form_parse_mandatory("soft", ctx, "Chiffr\u00E9", soft = FALSE),
    class = "lssdoc_bad_form_value")
  expect_match(conditionMessage(err), "found \"soft\"", fixed = TRUE)
  expect_false(grepl("soft mandatory", conditionMessage(err), fixed = TRUE))
})

test_that("a whole form in each chrome language keeps the storage flag", {
  # Five Word documents written and read: local and CI keep it, the CRAN
  # budget does not; the test above covers the words on CRAN.
  skip_on_cran()
  skip_if_no_docx()
  spec <- encrypted_spec()
  for (lang in FORM_CHROME_LANGS) {
    path <- tempfile(fileext = ".docx")
    suppressMessages(write_form_docx(spec, path, lang = lang))
    expect_identical(flags_of(read_form_docx(path)), c(TRUE, FALSE, FALSE),
                     info = lang)
    unlink(path)
  }
})

test_that("a form written before the Encrypted row reads as not encrypted", {
  skip_on_cran()
  skip_if_no_docx()
  chrome <- lss_chrome_strings("fr")
  # `form_blocks()` has the rows of a form written before the Encrypted row,
  # and lssdoc 0.3.0 wrote such a form as version 1
  blocks <- form_blocks(chrome)
  keys <- vapply(blocks[[3L]]$rows, `[[`, character(1), 1L)
  expect_false(chrome$form_encrypted %in% keys)
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  form_fixture(path, blocks, version = "1")
  expect_identical(form_marker(path), 1L)
  expect_no_warning(spec <- read_form_docx(path))
  expect_identical(flags_of(spec), FALSE)
  expect_identical(nrow(check_form_docx(path)), 0L)

  # with the row, a version-1 form reads too, and says what it holds
  with_row <- tempfile(fileext = ".docx")
  on.exit(unlink(with_row), add = TRUE)
  form_fixture(with_row,
               form_add_row(blocks, 3L, chrome$form_encrypted, "Oui"),
               version = "1")
  expect_identical(flags_of(read_form_docx(with_row)), TRUE)
  expect_identical(nrow(check_form_docx(with_row)), 0L)
})

test_that("a bad Encrypted value is reported as a bad Mandatory value is", {
  skip_on_cran()
  skip_if_no_docx()
  chrome <- lss_chrome_strings("fr")
  check_one <- function(blocks) {
    path <- tempfile(fileext = ".docx")
    on.exit(unlink(path), add = TRUE)
    form_fixture(path, blocks)
    err <- tryCatch(read_form_docx(path), lssdoc_bad_form = function(e) e)
    list(check = check_form_docx(path), error = err)
  }
  encrypted <- check_one(form_add_row(form_blocks(chrome), 3L,
                                      chrome$form_encrypted, "peut-\u00EAtre"))
  mandatory <- check_one(form_set_row(form_blocks(chrome), 3L,
                                      chrome$meta_mandatory, "peut-\u00EAtre"))
  for (res in list(encrypted, mandatory)) {
    expect_identical(nrow(res$check), 1L)
    expect_s3_class(res$error, "lssdoc_bad_form_value")
  }
  same <- c("severity", "class", "block", "code")
  expect_identical(as.data.frame(encrypted$check)[same],
                   as.data.frame(mandatory$check)[same])
  expect_identical(encrypted$check$code, "Q1")
  expect_identical(encrypted$check$field, chrome$form_encrypted)
  expect_identical(mandatory$check$field, chrome$meta_mandatory)
  expect_match(encrypted$check$message, "peut-\u00EAtre", fixed = TRUE)
  expect_identical(encrypted$error$form_field, chrome$form_encrypted)
})


# ---- the dictionaries cannot drift ---------------------------------------------

test_that("no two fields of a block share a normalized label", {
  for (block in names(form_field_defs)) {
    for (lang in FORM_CHROME_LANGS) {
      chrome <- lss_chrome_strings(lang)
      labels <- vapply(form_field_defs[[block]],
                       function(d) form_norm(chrome[[d$key]]), character(1))
      expect_false(anyDuplicated(labels) > 0L,
                   info = paste(block, lang, paste(labels, collapse = " / ")))
      expect_true(all(nzchar(labels)), info = paste(block, lang))
    }
  }
})

test_that("every block word names one block kind, in five languages", {
  for (lang in FORM_CHROME_LANGS) {
    chrome <- lss_chrome_strings(lang)
    for (kind in c("survey", "group", "question", "quota")) {
      word <- chrome[[paste0("form_block_", kind)]]
      expect_identical(form_block_kind(word), kind,
                       info = paste(lang, kind, word))
    }
  }
  expect_true(is.na(form_block_kind("Couleur")))
})

test_that("the reader's question fields are exactly the writer's rows", {
  chrome <- lss_chrome_strings("fr")
  for (kind in lss_kinds$kind) {
    q <- list(code = "Q1", kind = kind)
    # with the hints of the blank template, which write the Settings row of a
    # question that has none
    rows <- form_rows_for_question(q, lss_kinds, chrome, "fr", hints = TRUE)
    written <- vapply(rows, function(r) r$key, character(1))
    fields <- form_kind_fields(kind)
    labels <- vapply(fields, function(f) chrome[[form_field_defs$question[[f]]$key]],
                     character(1))
    expect_setequal(written, unname(labels))
  }
})

test_that("canonical_spec() normalizes counts, defaults and field order", {
  spec <- lss_spec(
    title = "Demo",
    groups = list(list(title = "G", questions = list(
      list(code = "q1", kind = "multiple", text = "Deux\nlignes",
           max_answers = "2", attributes = list(min_answers = "1"),
           options = list(list(text = "Un"), list(text = "Deux"),
                          list(text = "Trois"),
                          list(text = "Autre", other = TRUE)))))),
    quotas = NULL)
  canon <- canonical_spec(spec)
  q <- canon$groups[[1L]]$questions[[1L]]
  expect_identical(q$max_answers, 2L)
  expect_identical(q$attributes$min_answers, 1L)
  expect_identical(q$text$fr, "Deux\nlignes")
  # the position of the other option is written as a value by the form, so the
  # canonical form fills the default in
  expect_identical(q$other_position, "end")
  expect_identical(names(q)[1:6],
                   c("code", "kind", "text", "mandatory", "encrypted",
                     "options"))
  expect_null(q$relevance)

  # the lines of a multi-line text are joined the same way whether they arrive
  # as a vector (welcome text, several paragraphs) or already joined
  vector_form <- canonical_spec(list(
    languages = "fr", title = "Demo", welcome = c("Un.", "Deux."),
    groups = list(list(title = "G", questions = list(
      list(code = "q1", kind = "text", text = c("Deux", "lignes")))))))
  expect_identical(vector_form$welcome$fr, "Un.\nDeux.")
  expect_identical(vector_form$groups[[1L]]$questions[[1L]]$text$fr,
                   "Deux\nlignes")
})

test_that("canonical_spec() keeps an unset position of a single choice unset", {
  canon <- function(kind, pos = NULL) {
    q <- list(code = "q1", kind = kind, text = "Choix ?",
              options = list(list(text = "Un"), list(text = "Deux"),
                             list(text = "Autre", other = TRUE)))
    q$other_position <- pos
    spec <- lss_spec(title = "Demo",
                     groups = list(list(title = "G", questions = list(q))))
    canonical_spec(spec)$groups[[1L]]$questions[[1L]]
  }
  # LimeSurvey puts "Other" before "No answer" there, which "end" does not
  expect_null(canon("single")$other_position)
  expect_null(canon("dropdown")$other_position)
  expect_identical(canon("single", "end")$other_position, "end")
  expect_false(identical(canon("single"), canon("single", "end")))
  # on a multiple choice no position is "end", as LimeSurvey has it
  expect_identical(canon("multiple")$other_position, "end")
  expect_identical(canon("multiple"), canon("multiple", "end"))
})

# ---- the reader's remaining refusals -----------------------------------------
#
# The reader has one branch per way a form can be wrong, and a branch that
# never runs is a message nobody has ever read. What follows walks the ones
# the round trips above cannot reach: the internals are called directly where
# a whole Word document would only be a slower way to build the same input,
# and a document is written where the branch is about the document itself.

# One key/value row, as `form_table_row()` hands it over.
form_raw_row <- function(key, value, row = 1L, numbered = FALSE) {
  list(table = 1L, row = row, key_lines = key, value_lines = value,
       numbered = numbered)
}

# One resolved entry, as `form_block_entries()` hands it to the builders.
form_entry <- function(field, lines, lang = NA_character_, row = 1L) {
  list(field = field, lang = lang, lines = lines, row = row, numbered = FALSE)
}

# Raw XML for a two-column table, cell by cell.
form_cell_xml <- function(text) {
  paste0("<w:tc><w:p><w:r><w:t>", text, "</w:t></w:r></w:p></w:tc>")
}
form_row_xml <- function(key, value) {
  paste0("<w:tr>", form_cell_xml(key), form_cell_xml(value), "</w:tr>")
}
form_table_xml <- function(...) {
  paste0("<w:tbl><w:tblGrid><w:gridCol/><w:gridCol/></w:tblGrid>",
         paste0(c(...), collapse = ""), "</w:tbl>")
}

# ---- cell text ---------------------------------------------------------------

test_that("a language token that is not a code is passed through untouched", {
  expect_identical(form_lang_code("123"), "123")
  expect_identical(form_lang_code("DE-informal"), "de-informal")
})

test_that("Word's break and symbol elements are read as what they show", {
  doc <- form_xml(paste0(
    "<w:p><w:r><w:t>a</w:t><w:tab/><w:t>b</w:t><w:cr/>",
    "<w:sym w:char=\"00E9\"/><w:sym/><w:noBreakHyphen/><w:softHyphen/>",
    "<w:t>c</w:t></w:r></w:p>"))
  p <- xml2::xml_find_first(doc, "//w:p", FORM_NS)
  expect_identical(form_para_lines(p), c("a b", "é-c"))

  # a paragraph with no text element at all is one empty line
  empty <- xml2::xml_find_first(form_xml("<w:p/>"), "//w:p", FORM_NS)
  expect_identical(form_para_lines(empty), "")
})

# ---- the dictionaries --------------------------------------------------------

test_that("a word that names no block and a field that has no label say so", {
  expect_identical(form_block_lang("ceci n'est pas un bloc"), NA_character_)
  expect_identical(form_label_of("question", "not_a_field",
                                 lss_chrome_strings("fr")),
                   "not_a_field")
})

# ---- rows and values ---------------------------------------------------------

test_that("a row with nothing in either cell is not a row at all", {
  ctx <- form_test_ctx()
  expect_null(form_resolve_key(form_raw_row("", ""), "question", ctx))
})

test_that("the reserved other word still needs a label after the equals sign", {
  ctx <- form_test_ctx()
  expect_error(form_parse_items("Autre =", ctx, "options", "Options"),
               class = "lssdoc_bad_form_value")
})

test_that("an array row or column cannot be the native other option", {
  ctx <- form_test_ctx()
  expect_error(form_parse_items(c("R1 = Ligne", "Autre"), ctx, "rows", "Lignes"),
               class = "lssdoc_bad_form_value")
  expect_error(form_parse_items("Autre", ctx, "columns", "Colonnes"),
               class = "lssdoc_bad_form_value")
})

test_that("the declared languages are read as language codes, once each", {
  ctx <- form_test_ctx(where = "Survey block")
  expect_error(form_set_languages(list(form_entry("languages", "fr, 123")), ctx),
               class = "lssdoc_bad_form_value")
  expect_error(form_set_languages(list(form_entry("languages", "fr, fr")), ctx),
               class = "lssdoc_bad_form_value")
  expect_identical(form_set_languages(list(form_entry("languages", "fr, de-informal")),
                                      ctx),
                   c("fr", "de-informal"))
})

test_that("a block read before the survey one still has a language to read in", {
  chrome <- lss_chrome_strings("fr")
  ctx <- form_new_ctx("fixture.docx", collect = FALSE)
  ctx$chrome_lang <- "fr"
  ctx$chrome <- chrome
  expect_null(ctx$languages)
  block <- list(kind = "group",
                rows = list(form_raw_row(chrome$form_title, c("A", "B"))))
  # the group title takes one line, and this cell holds two
  expect_error(form_block_entries(block, ctx), class = "lssdoc_bad_form_value")
  expect_identical(ctx$languages, lss_spec_defaults$language)
})

# ---- one field across several languages --------------------------------------

test_that("a text given in one language only is refused, naming the other", {
  ctx <- form_test_ctx()
  ctx$languages <- c("fr", "de")
  entries <- list(form_entry("wording", "Question ?", "fr"))
  expect_error(form_localized(entries, "wording", ctx, "Libellé"),
               class = "lssdoc_bad_form_key")
  # absent everywhere and not required: nothing, not a refusal
  expect_null(form_localized(list(), "help", ctx, "Aide"))
})

test_that("an item list lines up with the primary language, item by item", {
  ctx <- form_test_ctx()
  ctx$languages <- c("fr", "de")
  label <- "Options"
  items <- function(fr = NULL, de = NULL) {
    out <- list()
    if (!is.null(fr)) out <- c(out, list(form_entry("options", fr, "fr")))
    if (!is.null(de)) out <- c(out, list(form_entry("options", de, "de")))
    out
  }

  # absent everywhere and not required
  expect_null(form_localized_items(list(), "options", ctx, label))

  # given in the translation only: the primary language defines the list
  expect_error(form_localized_items(items(de = c("1 = Ja", "2 = Nein")),
                                    "options", ctx, label),
               class = "lssdoc_bad_form_key")

  # given in the primary language only
  expect_error(form_localized_items(items(fr = c("1 = Oui", "2 = Non")),
                                    "options", ctx, label),
               class = "lssdoc_bad_form_key")

  # a translation with one item too few
  expect_error(form_localized_items(items(c("1 = Oui", "2 = Non"), "1 = Ja"),
                                    "options", ctx, label),
               class = "lssdoc_bad_form_value")

  # the other option in another position
  expect_error(form_localized_items(items(c("1 = Oui", "Autre"),
                                          c("Autre", "1 = Ja")),
                                    "options", ctx, label),
               class = "lssdoc_bad_form_value")

  # a code that is not the one the primary language gave
  expect_error(form_localized_items(items(c("1 = Oui", "2 = Non"),
                                          c("1 = Ja", "9 = Nein")),
                                    "options", ctx, label),
               class = "lssdoc_bad_form_value")

  # and the shape that does line up
  ok <- form_localized_items(items(c("1 = Oui", "2 = Non"),
                                   c("1 = Ja", "Nein")), "options", ctx, label)
  expect_length(ok, 2L)
  expect_identical(ok[[2L]]$text, list(fr = "Non", de = "Nein"))
})

# ---- one block into one piece of the spec ------------------------------------

test_that("a question with no type is refused before anything else is read", {
  ctx <- form_test_ctx()
  expect_error(form_build_question(list(), "Q1", ctx),
               class = "lssdoc_bad_form_value")
})

test_that("the position of the other option is checked against the options", {
  ctx <- form_test_ctx()
  base <- list(form_entry("type", "single"),
               form_entry("wording", "Question ?", "fr"))

  no_other <- c(base, list(form_entry("options", c("1 = Oui", "2 = Non"), "fr"),
                           form_entry("other_position", "Fin")))
  expect_error(form_build_question(no_other, "Q1", ctx),
               class = "lssdoc_bad_form_value")

  unknown_code <- c(base, list(
    form_entry("options", c("1 = Oui", "2 = Non", "Autre"), "fr"),
    form_entry("other_position", "Après 9")))
  expect_error(form_build_question(unknown_code, "Q1", ctx),
               class = "lssdoc_bad_form_value")
})

test_that("an exclusive line names an option code, and skips the other one", {
  ctx <- form_test_ctx()
  options <- list(list(code = "1", text = list(fr = "Oui")),
                  list(other = TRUE, text = list(fr = "Autre")))
  expect_error(
    form_apply_exclusive(list(form_entry("exclusive", "9")), options, ctx),
    class = "lssdoc_bad_form_value")
  marked <- form_apply_exclusive(list(form_entry("exclusive", "1")), options, ctx)
  expect_true(isTRUE(marked[[1L]]$exclusive))
  expect_false(isTRUE(marked[[2L]]$exclusive))
})

test_that("a quota needs a condition, and defaults to no limit", {
  ctx <- form_test_ctx(where = "Quota 1")
  expect_error(form_build_quota(list(form_entry("name", "Genre", "fr")), ctx),
               class = "lssdoc_bad_form_value")

  quota <- form_build_quota(
    list(form_entry("condition", "Q1 = 2"),
         form_entry("message", "Merci", "fr")), ctx)
  expect_identical(quota$limit, 0L)
  expect_identical(quota$question, "Q1")
})

# ---- the body scan -----------------------------------------------------------

test_that("a document with no body, and one with no table, are refused", {
  ctx <- form_test_ctx()
  ctx$path <- "fixture.docx"
  headless <- xml2::read_xml(paste0(
    "<w:document xmlns:w=\"",
    "http://schemas.openxmlformats.org/wordprocessingml/2006/main\"/>"))
  expect_error(form_scan_body(headless, ctx), class = "lssdoc_bad_form_file")
  expect_error(form_scan_body(form_xml("<w:p/>"), ctx),
               class = "lssdoc_bad_form_block")
})

test_that("two block titles in one table open two blocks", {
  # Word merges two tables pasted one under the other: the second title row
  # has to close the first block rather than be read as one of its fields.
  chrome <- lss_chrome_strings("fr")
  ctx <- form_test_ctx()
  ctx$path <- "fixture.docx"
  doc <- form_xml(form_table_xml(
    form_row_xml(chrome$form_block_group, ""),
    form_row_xml(chrome$form_title, "Profil"),
    form_row_xml(chrome$form_block_question, "Q1"),
    form_row_xml(chrome$meta_type, "text")))
  blocks <- form_scan_body(doc, ctx)
  expect_identical(vapply(blocks, `[[`, character(1), "kind"),
                   c("group", "question"))
})

# ---- the assembly ------------------------------------------------------------

test_that("a spec refusal that carries no code is matched on its message", {
  # `spec_abort()` names the question; a refusal raised anywhere else in
  # `lss_spec()` does not, and the anchored fallback is what names it then.
  ctx <- form_test_ctx()
  groups <- list(list(title = list(fr = "G"),
                      questions = list(list(code = "Q10", kind = "text",
                                            text = list(fr = "Question ?")))))
  testthat::local_mocked_bindings(
    lss_spec = function(...) {
      lssdoc_abort("Something about Q10 does not work.", class = "lssdoc_bad_spec")
    })
  err <- expect_error(
    form_assemble(list(title = list(fr = "T")), groups, list(), ctx),
    class = "lssdoc_bad_form_spec")
  expect_identical(err$form_code, "Q10")
})

# ---- the canonical form ------------------------------------------------------

test_that("canonical_spec drops empty texts and keeps extra attributes", {
  spec <- list(
    languages = c("fr", "en"),
    title = list(fr = "T", en = "T"),
    groups = list(list(
      title = list(fr = "G"),                       # no text for [en]
      questions = list(list(
        code = "Q1", kind = "multiple",
        text = list(fr = "Question ?", en = ""),    # empty for [en]
        help = list(fr = ""),                       # empty everywhere
        attributes = list(zzz = 2L, aaa = 1L, min_answers = 1L))))))
  out <- canonical_spec(spec)
  q <- out$groups[[1L]]$questions[[1L]]

  expect_identical(names(out$groups[[1L]]$title), "fr")
  expect_identical(names(q$text), "fr")
  expect_null(q$help)
  expect_null(q$options)       # a kind that carries options, with none given
  expect_null(q$max_answers)   # and no cap
  # the cap's own attribute first, then everything else in name order
  expect_identical(names(q$attributes), c("min_answers", "aaa", "zzz"))
  expect_identical(q$attributes$zzz, "2")
})

# ---- documents the reader has to refuse as documents --------------------------

test_that("an archive that is not a Word document is refused as a file", {
  skip_on_cran()
  skip_if_not_installed("zip")

  # a zip with no word/document.xml at all
  dir <- tempfile("lssdoc-nodoc")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  writeLines("not a form", file.path(dir, "note.txt"))
  no_part <- tempfile(fileext = ".docx")
  on.exit(unlink(no_part), add = TRUE)
  zip::zip(no_part, "note.txt", root = dir)
  expect_error(read_form_docx(no_part), class = "lssdoc_bad_form_file")

  # and one whose word/document.xml is not XML
  dir2 <- tempfile("lssdoc-badxml")
  dir.create(file.path(dir2, "word"), recursive = TRUE)
  on.exit(unlink(dir2, recursive = TRUE), add = TRUE)
  writeLines("this is not xml <<<", file.path(dir2, "word", "document.xml"))
  bad_xml <- tempfile(fileext = ".docx")
  on.exit(unlink(bad_xml), add = TRUE)
  zip::zip(bad_xml, "word/document.xml", root = dir2)
  expect_error(read_form_docx(bad_xml), class = "lssdoc_bad_form_file")
})

# A form whose properties carry the contract version but not the chrome
# language: the reader then takes the language from the first block word.
form_fixture_no_lang <- function(path, blocks, chrome_lang = "fr") {
  chrome <- lss_chrome_strings(chrome_lang)
  theme <- lss_render_theme()
  theme$content_width_in <- lss_content_width_in("A4-portrait")
  theme$chrome <- chrome
  theme$chrome_lang <- chrome_lang
  doc <- officer::read_docx()
  doc <- officer::body_add_par(doc, "Questionnaire")
  for (b in blocks) {
    rows <- lapply(b$rows, function(r) form_row(r[[1L]], r[[2L]]))
    doc <- form_add_block(doc, theme, rows, b$title, b$value %||% "")
  }
  doc <- officer::set_doc_properties(
    doc,
    values = list(`lssdoc-template-version` = as.character(LSS_FORM_VERSION)))
  print(doc, target = path)
  path
}

test_that("without the language property the first block word gives the chrome", {
  skip_on_cran()
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  form_fixture_no_lang(path, form_blocks(lss_chrome_strings("de")),
                       chrome_lang = "de")
  spec <- read_form_docx(path)
  expect_s3_class(spec, "lss_spec")
  expect_identical(spec$languages, "fr")
})

# ---- collect mode: the block-level problems, in one pass ----------------------

test_that("check_form_docx reads every block past a block-level problem", {
  # Three documents, because the problems contradict one another: a form with
  # no survey block cannot also have two. Each is read in collect mode, where
  # a refusal records the problem and the read goes on to the next block --
  # the path a strict read never takes.
  skip_on_cran()
  skip_if_no_docx()
  chrome <- lss_chrome_strings("fr")
  base <- form_blocks(chrome)
  survey <- base[[1L]]
  group <- base[[2L]]
  question <- base[[3L]]
  no_code <- utils::modifyList(question, list(value = ""))

  # (1) no survey block at all: the group is read, and the missing block is
  # the last thing said
  a <- tempfile(fileext = ".docx")
  on.exit(unlink(a), add = TRUE)
  form_fixture(a, list(group, question))
  out_a <- check_form_docx(a)
  expect_true(any(out_a$class == "lssdoc_bad_form_block"))
  expect_true(any(grepl("appears before", out_a$message, fixed = TRUE)))
  expect_true(any(grepl("has no", out_a$message, fixed = TRUE)))

  # (2) a survey block that is not the first table
  b <- tempfile(fileext = ".docx")
  on.exit(unlink(b), add = TRUE)
  form_fixture(b, list(group, question, survey))
  out_b <- check_form_docx(b)
  expect_true(any(grepl("must be the first table", out_b$message, fixed = TRUE)))

  # (3) a question before any group, a duplicate code, a question with no code
  # and a second survey block
  c_path <- tempfile(fileext = ".docx")
  on.exit(unlink(c_path), add = TRUE)
  form_fixture(c_path, list(survey, question, group, question, question,
                            no_code, survey))
  out_c <- check_form_docx(c_path)
  expect_true(any(grepl("before any", out_c$message, fixed = TRUE)))
  expect_true(any(grepl("duplicate question code", out_c$message, fixed = TRUE)))
  expect_true(any(grepl("second", out_c$message, fixed = TRUE)))
  expect_s3_class(out_c, "lss_form_check")
})

# ---- the Settings row: the attributes no other row holds ----------------------

# The attributes of every question of a spec, keyed by question code, without
# min_answers where the kind gives it a row of its own (that row writes an
# empty value as no value, see canonical_spec()). A plain value of an
# attribute LimeSurvey stores per language -- as_lss_spec() gives one that
# is empty in every language as a single "" -- is spread over the languages,
# as write_lss() writes it and the form reads it back.
settings_of <- function(spec) {
  langs <- spec$languages
  qs <- unlist(lapply(spec$groups, `[[`, "questions"), recursive = FALSE)
  out <- lapply(qs, function(q) {
    a <- q$attributes %||% list()
    if ("min_answers" %in% form_kind_fields(q$kind)) {
      a <- a[setdiff(names(a), "min_answers")]
    }
    for (nm in intersect(names(a), lss_i18n_attributes)) {
      if (is.null(names(a[[nm]]))) {
        a[[nm]] <- stats::setNames(as.list(rep(a[[nm]][[1L]], length(langs))),
                                   langs)
      }
    }
    if (!length(a)) return(list())
    a[order(names(a), method = "radix")]
  })
  names(out) <- vapply(qs, `[[`, character(1), "code")
  out
}

settings_ctx <- function(languages = "fr") {
  ctx <- form_test_ctx()
  ctx$languages <- languages
  ctx
}

test_that("a survey read from a .lss keeps every setting through the form", {
  skip_on_cran()
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  lss <- read_lss(system.file("extdata", "demo_survey.lss", package = "lssdoc"))
  spec <- suppressWarnings(as_lss_spec(lss, strict = FALSE))
  expect_identical(spec$languages, c("fr", "en", "de", "es"))
  expect_no_warning(write_form_docx(spec, path))
  back <- read_form_docx(path)

  # every attribute of every question, as as_lss_spec() gave it: a string, or
  # a list named by language for one LimeSurvey stores per language
  before <- settings_of(spec)
  after <- settings_of(back)
  expect_gt(sum(lengths(before)), 100L)
  expect_identical(after, before)
  expect_identical(after$age$suffix,
                   list(fr = "ans", en = "years", de = "Jahre",
                        es = "a\u00F1os"))

  # then the whole survey; the welcome and end texts aside, whose empty
  # paragraphs the form does not keep (a separate matter: the reader drops
  # every empty line of a cell)
  a <- canonical_spec(spec)
  b <- canonical_spec(back)
  keep <- setdiff(names(a), c("welcome", "end_text"))
  expect_identical(b[keep], a[keep])
})

test_that("a one-language survey keeps its settings through the form", {
  skip_if_no_docx()
  lss_path <- tempfile(fileext = ".lss")
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(c(lss_path, path)), add = TRUE)
  written <- lss_spec(
    title = "Enqu\u00EAte", languages = "fr",
    groups = list(list(title = "G", questions = list(
      list(code = "age", kind = "numeric", text = "Votre \u00E2ge ?",
           attributes = list(suffix = "ans", hidden = "1",
                             em_validation_q = "age >= 18 && age < 120",
                             em_validation_q_tip = "Entre 18 et 119 ans.")),
      list(code = "aides", kind = "multiple", text = "Quelles aides ?",
           max_answers = 2,
           attributes = list(min_answers = "1", display_columns = "2",
                             array_filter = ""),
           options = list(list(text = "Un"), list(text = "Deux"),
                          list(text = "Trois")))))))
  suppressMessages(write_lss(written, lss_path))
  spec <- suppressWarnings(as_lss_spec(read_lss(lss_path), strict = FALSE))
  write_form_docx(spec, path, lang = "fr")
  back <- read_form_docx(path)

  expect_identical(settings_of(back), settings_of(spec))
  expect_identical(settings_of(back)$age$suffix, list(fr = "ans"))
  expect_identical(back$groups[[1L]]$questions[[2L]]$attributes$min_answers, 1L)
  expect_identical(canonical_spec(back), canonical_spec(spec))
})

test_that("write_lss() writes the settings read back from a form", {
  skip_on_cran()
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  a <- tempfile(fileext = ".lss")
  b <- tempfile(fileext = ".lss")
  on.exit(unlink(c(path, a, b)), add = TRUE)
  lss <- read_lss(system.file("extdata", "demo_survey.lss", package = "lssdoc"))
  spec <- suppressWarnings(as_lss_spec(lss, strict = FALSE))
  write_form_docx(spec, path)
  back <- read_form_docx(path)
  suppressMessages(write_lss(spec, a, sid = 100001L))
  suppressMessages(write_lss(back, b, sid = 100001L))
  rows <- function(file) {
    at <- as.data.frame(read_lss(file)$question_attributes)
    # an empty min_answers on a kind with the row reads back as none
    at <- at[!(at$attribute == "min_answers" & !nzchar(at$value)), , drop = FALSE]
    # and the unset position of Other on a multiple choice reads back as
    # "end", the position LimeSurvey gives it (canonical_spec())
    at <- at[!(at$attribute == "other_position" & at$value == "end"), ,
             drop = FALSE]
    at <- at[c("qid", "attribute", "value", "language")]
    at <- at[do.call(order, unname(as.list(at))), , drop = FALSE]
    row.names(at) <- NULL
    at
  }
  ra <- rows(a)
  rb <- rows(b)
  expect_gt(nrow(rb), 200L)
  expect_identical(rb, ra)
  expect_true(any(rb$attribute == "hidden"))
  expect_identical(sort(rb$language[rb$attribute == "suffix" &
                                      rb$value == "Jahre"]), "de")
})

test_that("the Settings row reads name = value and name[lang] = value", {
  ctx <- settings_ctx(c("fr", "en"))
  out <- form_parse_settings(
    c("Hidden = 1", "prefix[fr] = CHF", "prefix [En]=Fr.",
      "em_validation_q = Q1 == 2 && Q2 = 3", "cssclass ="),
    ctx)
  expect_identical(out, list(
    hidden = "1", prefix = list(fr = "CHF", en = "Fr."),
    em_validation_q = "Q1 == 2 && Q2 = 3", cssclass = ""))
  # without a suffix, a text setting is the primary language's
  one <- form_parse_settings("suffix = ans", settings_ctx("fr"))
  expect_identical(one, list(suffix = list(fr = "ans")))
  # min_answers is a setting like another on a kind without its row
  expect_identical(form_parse_settings("min_answers = 2", ctx),
                   list(min_answers = "2"))
})

test_that("a malformed Settings line is refused, naming the row", {
  chrome <- lss_chrome_strings("fr")
  refuse <- function(lines, languages = c("fr", "en"), held = FALSE, regexp) {
    cnd <- expect_error(
      form_parse_settings(lines, settings_ctx(languages), held = held),
      class = "lssdoc_bad_form_value", regexp = regexp)
    expect_identical(cnd$form_field, chrome$form_settings)
    expect_identical(cnd$form_code, "Q1")
    invisible(cnd)
  }
  refuse("hidden", regexp = "name = value")
  refuse("my setting = 1", regexp = "not a setting name")
  refuse("1abc = x", regexp = "not a setting name")
  refuse("prefix[de] = x", regexp = "not declared")
  refuse("hidden[fr] = 1", regexp = "no language suffix")
  refuse(c("hidden = 1", "hidden = 0"), regexp = "given twice")
  refuse(c("prefix = a", "prefix[fr] = b"), regexp = "given twice")
  refuse("prefix[fr] = CHF", regexp = "no value for language")
  refuse("min_answers = 2", held = TRUE, regexp = "row of its own")
})

test_that("a refused Settings line takes its place in the check report", {
  skip_on_cran()
  skip_if_no_docx()
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  chrome <- lss_chrome_strings("fr")
  blocks <- form_add_row(form_blocks(chrome), 3L, chrome$form_settings,
                         c("hidden = 1", "hidden[fr] = 0"))
  form_fixture(path, blocks)
  out <- check_form_docx(path)
  expect_identical(nrow(out), 1L)
  expect_identical(out$class, "lssdoc_bad_form_value")
  expect_identical(out$code, "Q1")
  expect_identical(out$field, chrome$form_settings)
  expect_match(out$block, "Q1", fixed = TRUE)
  expect_match(out$message, "line 2", fixed = TRUE)

  # a good row reads into the attributes, on any kind
  good <- form_add_row(form_blocks(chrome), 3L, chrome$form_settings,
                       c("hidden = 1", "random_order = 1"))
  form_fixture(path, good)
  q <- read_form_docx(path)$groups[[1L]]$questions[[1L]]
  expect_identical(q$attributes, list(hidden = "1", random_order = "1"))
})

# ---- arrays of texts and of numbers, equations --------------------------------

test_that("arrays of texts and numbers and an equation survive the form", {
  skip_on_cran()
  skip_if_no_docx()
  for (languages in list("fr", c("fr", "en"))) {
    path <- tempfile(fileext = ".docx")
    spec <- kinds_spec(languages)
    # from a file, as an author meets them
    conv <- as_lss_spec(kinds_lss(languages))
    write_form_docx(conv, path, lang = "fr")
    back <- read_form_docx(path)
    expect_identical(canonical_spec(back), canonical_spec(spec),
                     info = languages)
    unlink(path)
  }
})

test_that("an equation takes no Mandatory row", {
  expect_false("mandatory" %in% form_kind_fields("equation"))
  expect_true("encrypted" %in% form_kind_fields("equation"))
  expect_true(all(c("rows", "columns") %in% form_kind_fields("arraytext")))
  expect_false("options" %in% form_kind_fields("arraynumeric"))
})

test_that("the quotes Word curls in an equation are read back straight", {
  skip_if_no_docx()
  lq <- "\u201C"
  rq <- "\u201D"
  typed <- paste0("Total ", lq, "brut", rq, " : {if(Q1.NAOK == ", lq, "A",
                  rq, ", \u2018x\u2019, \u00AB\u00A0y\u00A0\u00BB)}")
  spec <- lss_spec(
    title = "T",
    groups = list(list(title = "G", questions = list(
      list(code = "Q1", kind = "shorttext", text = paste0(lq, "Nom", rq)),
      list(code = "Q2", kind = "equation", text = typed,
           attributes = list(equation = paste0("{Q1.NAOK == ", lq, "A", rq,
                                               "}")))))))
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  write_form_docx(spec, path, lang = "fr")
  back <- read_form_docx(path)
  qs <- back$groups[[1L]]$questions
  # inside the braces only: the text around them is the author's
  expect_identical(
    qs[[2L]]$text[[1L]],
    paste0("Total ", lq, "brut", rq, " : {if(Q1.NAOK == \"A\", 'x', \"y\")}"))
  expect_identical(qs[[2L]]$attributes$equation, "{Q1.NAOK == \"A\"}")
  # and in the equation only
  expect_identical(qs[[1L]]$text[[1L]], paste0(lq, "Nom", rq))
})

test_that("form_straighten_braces() leaves strings and plain text alone", {
  expect_identical(form_straighten_braces("\u201Ca\u201D"), "\u201Ca\u201D")
  expect_identical(form_straighten_braces("{\u2018a\u2019}"), "{'a'}")
  # a brace inside a straight-quoted string closes nothing
  expect_identical(form_straighten_braces("{f(\"}\", \u201Cb\u201D)} \u201Cc\u201D"),
                   "{f(\"}\", \"b\")} \u201Cc\u201D")
  expect_identical(form_straighten_braces(NA_character_), NA_character_)
})

test_that("an equation may leave its Wording empty when Settings gives it", {
  skip_on_cran()
  skip_if_no_docx()
  spec <- lss_spec(title = "T", groups = list(list(title = "G", questions = list(
    list(code = "Q1", kind = "equation", text = "",
         attributes = list(equation = "{1 + 1}"))))))
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  write_form_docx(spec, path, lang = "fr")
  back <- read_form_docx(path)
  expect_identical(canonical_spec(back), canonical_spec(spec))
  # with neither, the Wording is refused
  chrome <- lss_chrome_strings("fr")
  blocks <- form_blocks(chrome)
  blocks[[3L]]$rows <- list(
    list(chrome$meta_type, "equation"),
    list(chrome$meta_filter, ""),
    list(chrome$form_wording, ""),
    list(chrome$item_help, ""),
    list(chrome$form_settings, "hidden = 1"))
  bad <- tempfile(fileext = ".docx")
  on.exit(unlink(bad), add = TRUE)
  form_fixture(bad, blocks)
  err <- expect_error(read_form_docx(bad), class = "lssdoc_bad_form_value")
  expect_match(conditionMessage(err), "needs its expression", fixed = TRUE)
})
