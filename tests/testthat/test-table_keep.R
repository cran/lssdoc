# The table layout keeps some rows with the row under them, so that a page
# break does not separate them (w:keepNext on the paragraphs of the cells of
# the row). The table reads as blocks, the row of a question or of a
# subquestion and the rows under it: the rows of a group stay with the first
# row of its first question, the first row of a block stays with the second,
# the last row of a block does not open a page alone, and the row of a
# comment stays with the row above it.

tk_rows <- function() {
  q <- function(kind, qid) list(kind = kind, q = list(qid = qid))
  # The row of a comment: a question row with a Field label of its own.
  comment <- function(qid) {
    list(kind = "leaf", q = list(qid = qid), field = "Comment")
  }
  list(
    list(kind = "welcome"),
    list(kind = "group"), list(kind = "group_filter"),
    list(kind = "group_random"), list(kind = "group_description"),
    q("leaf", "1"), list(kind = "value"), list(kind = "value"),
    list(kind = "value"),
    q("leaf", "2"),
    q("leaf", "3"), list(kind = "attr"),
    q("subq", "4"), q("subq", "4"), q("subq", "4"), list(kind = "value"),
    list(kind = "value"), list(kind = "order_note"),
    q("leaf", "5"), q("other", "5"),
    list(kind = "group"),
    q("leaf", "6"), list(kind = "mc_option"), comment("6"),
    list(kind = "mc_option"), comment("6"), q("other", "6"), comment("6"),
    list(kind = "endtext")
  )
}

test_that("lss_table_keep_rows() says which rows stay with the next one", {
  keep <- lss_table_keep_rows(tk_rows())
  expect_identical(keep, c(
    FALSE,                          # welcome
    TRUE, TRUE, TRUE, TRUE,         # the rows of the group
    TRUE, FALSE, TRUE, FALSE,       # question 1: its row, then its last two
    FALSE,                          # question 2: one row
    TRUE, FALSE,                    # question 3: two rows
    FALSE, FALSE,                   # question 4, an array: a row alone
    TRUE, FALSE, TRUE, FALSE,       # its last row, with values and a note
    TRUE, FALSE,                    # question 5: its row and its "Other"
    TRUE,                           # the next group
    # Question 6, a multiple choice with comments: its row with its first
    # option, each option and its "Other" with their comment. No comment is
    # kept with the option under it.
    TRUE, TRUE, FALSE, TRUE, FALSE, TRUE, FALSE,
    FALSE                           # end text
  ))
  expect_identical(lss_table_keep_rows(list()), logical(0))
  # The last row of the table is never kept with a row that does not exist.
  expect_identical(lss_table_keep_rows(list(list(kind = "group"))), FALSE)
})

test_that("lss_table_keep_rows() keeps the row of a scale with its values", {
  q <- function(kind, qid) list(kind = kind, q = list(qid = qid))
  sh <- list(kind = "scale_header")
  v <- list(kind = "value")
  rows <- list(
    q("leaf", "1"), sh, v, v, v, sh, v, v, v, v,
    q("leaf", "2"), v, sh, v, v
  )
  expect_identical(lss_table_keep_rows(rows), c(
    TRUE,                               # the row of question 1, with scale 1
    TRUE, FALSE, FALSE,                 # scale 1 with its first value
    FALSE,                              # its last value, under the next scale
    TRUE, FALSE, FALSE,                 # scale 2 with its first value
    TRUE, FALSE,                        # its last value does not open a page
    TRUE, FALSE,                        # question 2 with its first row
    TRUE, TRUE, FALSE                   # its scale, with its two values
  ))
  # The row of a scale that ends the table is not kept.
  expect_identical(lss_table_keep_rows(list(q("leaf", "1"), sh)),
                   c(TRUE, FALSE))
})

test_that("table: the paragraphs of a kept row carry w:keepNext", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  lss <- small_lss()
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out), add = TRUE)
  suppressMessages(suppressWarnings(render_documentation(
    lss, out, languages = c("fr", "de"), template = "table",
    chrome_lang = "en", show_audit = FALSE
  )))
  doc <- parity_read_docx(out)
  tbls <- xml2::xml_find_all(
    doc$xml, "//w:tbl[w:tblGrid[count(w:gridCol) = 9]]", parity_w
  )
  expect_length(tbls, 1L)
  trs <- xml2::xml_find_all(tbls[[1]], "w:tr", parity_w)
  field <- vapply(trs, function(tr) {
    parity_node_text(xml2::xml_find_first(tr, "w:tc", parity_w))
  }, "")
  # Each row: is every paragraph of its cells kept with the next, or none?
  kept <- vapply(trs, function(tr) {
    n <- length(xml2::xml_find_all(tr, ".//w:p", parity_w))
    k <- length(xml2::xml_find_all(tr, ".//w:p/w:pPr/w:keepNext", parity_w))
    if (k == 0L) "none" else if (k == n) "all" else "some"
  }, "")
  expect_false("some" %in% kept)
  body <- seq_along(trs)[-1L]
  # The header row is left as flextable writes it.
  expect_identical(kept[[1]], "none")
  groups <- body[field[body] == "Group"]
  expect_length(groups, 2L)
  expect_true(all(kept[groups] == "all"))
  # The row under each banner (its description) is kept too. The first
  # question of the first group has rows of values: its row is kept with
  # them. The question of the second group is one row, followed by the end
  # text: nothing keeps it.
  first_q <- vapply(groups, function(g) {
    body[body > g & field[body] == "Question"][1]
  }, 0L)
  expect_true(all(kept[(groups + 1L)] == "all"))
  expect_identical(kept[first_q], c("all", "none"))
  # The welcome text and the end text stand alone; the last row is not kept.
  expect_identical(kept[field == "Welcome text"], "none")
  expect_identical(kept[field == "End text"], "none")
  expect_identical(kept[[length(kept)]], "none")
})

# small_lss() with the text of its first question made long: 4000
# characters, far more than ten lines in a language column of either layout.
tk_long_lss <- function(langs = c("fr", "de")) {
  lss <- small_lss(langs)
  ql <- lss$question_l10ns
  first <- ql$qid == ql$qid[1]
  ql$question[first] <- paste(rep("Une phrase longue de la question.", 120L),
                              collapse = " ")
  lss$question_l10ns <- ql
  lss
}

test_that("table: a short row is kept on one page, a long one is not", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  doc <- parity_render(tk_long_lss(), "table", languages = c("fr", "de"))
  tbls <- xml2::xml_find_all(
    doc$xml, "//w:tbl[w:tblGrid[count(w:gridCol) = 9]]", parity_w
  )
  expect_length(tbls, 1L)
  trs <- xml2::xml_find_all(tbls[[1]], "w:tr", parity_w)
  text <- vapply(trs, parity_node_text, "")
  whole <- vapply(trs, function(tr) {
    !inherits(xml2::xml_find_first(tr, "w:trPr/w:cantSplit", parity_w),
              "xml_missing")
  }, NA)
  long <- grepl("Une phrase longue", text, fixed = TRUE)
  expect_identical(sum(long), 1L)
  expect_false(whole[long])
  # Every other row of the table is short.
  expect_true(all(whole[!long]))
  # The mark of the table is gone.
  expect_length(xml2::xml_find_all(doc$xml, "//w:tblCaption", parity_w), 0L)
})

test_that("lss_row_lines() estimates the lines of the tallest cell", {
  skip_if_not_installed("xml2")
  w <- parity_w[["w"]]
  row <- function(cells) {
    xml2::read_xml(sprintf(
      "<w:tbl xmlns:w=\"%s\"><w:tr>%s</w:tr></w:tbl>", w,
      paste(cells, collapse = "")
    ))
  }
  cell <- function(text, sz = 20, span = 1L) {
    paste0(
      "<w:tc>",
      if (span > 1L) sprintf("<w:tcPr><w:gridSpan w:val=\"%d\"/></w:tcPr>", span),
      "<w:p><w:r><w:rPr><w:sz w:val=\"", sz, "\"/></w:rPr><w:t>", text,
      "</w:t></w:r></w:p></w:tc>"
    )
  }
  # Two columns of 2 in (2880 twips, 144 pt); 10 pt text at 6 pt a
  # character: 24 characters a line, 230 characters on 10 lines.
  grid <- c(2880, 2880)
  tr <- function(x) xml2::xml_find_first(x, "w:tr", parity_w)
  expect_identical(lss_row_lines(tr(row(c(cell(""), cell("x")))), grid,
                                 parity_w), 1)
  expect_identical(
    lss_row_lines(tr(row(c(cell(strrep("a", 230)), cell("x")))), grid,
                  parity_w),
    10
  )
  # A cell across both columns is twice as wide.
  expect_identical(
    lss_row_lines(tr(row(cell(strrep("a", 230), span = 2L))), grid, parity_w),
    5
  )
  # A line break opens a line.
  br <- "<w:tc><w:p><w:r><w:t>a</w:t><w:br/><w:t>b</w:t></w:r></w:p></w:tc>"
  expect_identical(lss_row_lines(tr(row(c(br, cell("x")))), grid, parity_w),
                   2)
})

test_that("table: the row of a scale is kept with its first value", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  # The single choice of small_lss() made a dual-scale array without
  # subquestions: its values print under a row per scale.
  lss <- small_lss(c("fr", "de"))
  qid <- lss$questions$qid[lss$questions$type == "L"][1]
  a <- lss$answers
  extra <- a[a$qid == qid, , drop = FALSE]
  extra$scale_id <- "1"
  extra$aid <- paste0("9", extra$aid)
  al <- lss$answer_l10ns
  ex <- al[al$aid %in% sub("^9", "", extra$aid), , drop = FALSE]
  ex$aid <- paste0("9", ex$aid)
  if ("id" %in% names(ex)) ex$id <- paste0("9", ex$id)
  lss$answers <- rbind(a, extra)
  lss$answer_l10ns <- rbind(al, ex)
  lss$questions$type[lss$questions$qid == qid] <- "1"
  doc <- parity_render(lss, "table", languages = c("fr", "de"))
  tbls <- xml2::xml_find_all(
    doc$xml, "//w:tbl[w:tblGrid[count(w:gridCol) = 9]]", parity_w
  )
  trs <- xml2::xml_find_all(tbls[[1]], "w:tr", parity_w)
  value <- vapply(parity_table_rows(tbls[[1]]), function(r) r[[7]], "")
  kept <- vapply(trs, function(tr) {
    n <- length(xml2::xml_find_all(tr, ".//w:p", parity_w))
    k <- length(xml2::xml_find_all(tr, ".//w:p/w:pPr/w:keepNext", parity_w))
    if (k == 0L) "none" else if (k == n) "all" else "some"
  }, "")
  scales <- which(startsWith(value, "Value (scale"))
  expect_length(scales, 2L)
  expect_identical(kept[scales], c("all", "all"))
  # Under each, its first value.
  expect_identical(value[scales + 1L], c("1", "1"))
  # Short, the rows of the scales are kept on one page too.
  whole <- vapply(trs[scales], function(tr) {
    !inherits(xml2::xml_find_first(tr, "w:trPr/w:cantSplit", parity_w),
              "xml_missing")
  }, NA)
  expect_true(all(whole))
})
