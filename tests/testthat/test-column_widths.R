# Three columns follow what they print: the Variable and the Filter columns
# of the table layout, the Label column of the cards. A column keeps its
# usual width, or gets wider when the widest word it prints in the document
# needs it, so that a name, a code or a word of a label does not break inside
# the word. The extra width comes from the language columns and is capped:
# the columns that grow take together at most 15% of the room the language
# columns have before the growth. The needs are measured as
# lss_filter_label_width() measures them, so these tests compare the widths
# of the document with that function and hold with any font.

# small_lss() with short codes and no condition: no name, no word of a
# condition and no code needs more than the usual widths.
cw_lss <- function() {
  lss <- small_lss()
  lss$questions$title <- paste0("Q", seq_len(nrow(lss$questions)))
  lss$questions$relevance <- "1"
  lss$subquestions$title <- as.character(seq_len(nrow(lss$subquestions)))
  lss
}

# The grid of the widest table of a document (the dense table of the table
# layout), in inches.
cw_table_grid <- function(doc) {
  grids <- lapply(xml2::xml_find_all(doc$xml, "//w:tbl/w:tblGrid", parity_w),
                  function(g) {
    as.numeric(xml2::xml_attr(xml2::xml_find_all(g, "w:gridCol", parity_w),
                              "w")) / 1440
  })
  grids[[which.max(lengths(grids))]]
}

# The grids of the item tables of the cards: the tables whose first header
# cell is the chrome word "Language" of `chrome`, in inches.
cw_card_grids <- function(doc, chrome = "en") {
  word <- lss_chrome_strings(chrome)$item_language
  tbls <- xml2::xml_find_all(doc$xml, "//w:tbl", parity_w)
  head_text <- vapply(tbls, function(t) {
    parity_node_text(xml2::xml_find_first(t, "w:tr/w:tc", parity_w))
  }, "")
  lapply(tbls[head_text == word], function(t) {
    as.numeric(xml2::xml_attr(
      xml2::xml_find_all(t, "w:tblGrid/w:gridCol", parity_w), "w"
    )) / 1440
  })
}

cw_render <- function(lss, template, ..., languages = c("fr", "de"),
                      chrome_lang = "en") {
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out), add = TRUE)
  suppressMessages(suppressWarnings(render_documentation(
    lss, out, languages = languages, template = template,
    chrome_lang = chrome_lang, show_audit = FALSE, ...
  )))
  parity_read_docx(out)
}

# The room the language columns of the table had before the Variable and
# the Filter columns grew: what they have now plus what the two columns took
# (the Filter column starts at 0.58 in here: no condition prints a level
# label). Read on the grid, so that it holds with the measure of any font.
cw_room <- function(g) sum(g[-(1:7)]) + (g[[3]] - 1.30) + (g[[6]] - 0.58)

# Is Calibri, the body font, measured on this machine?
cw_has_calibri <- function() {
  requireNamespace("gdtools", quietly = TRUE) &&
    isTRUE(gdtools::font_family_exists("Calibri"))
}

# What a word needs, as the columns measure it (body font, padding of the
# cell, 1 pt, rounded up to 0.01 in).
cw_need <- function(word, size, padding, bold = FALSE) {
  lss_filter_label_width(word, lss_render_theme()$font_body, size, padding,
                         bold = bold)
}

# ---- the rule ----------------------------------------------------------------

test_that("lss_grow_columns() serves the columns in order, within the cap", {
  w <- c(a = 1.30, b = 0.58)
  # Nothing needs more: the widths stay.
  expect_identical(lss_grow_columns(w, c(1.00, 0.40), 5), w)
  # Each column takes what it needs while the budget lasts (0.75 here).
  expect_equal(lss_grow_columns(w, c(1.50, 0.70), 5), c(a = 1.50, b = 0.70))
  # The first column is served first, the second takes what is left.
  expect_equal(lss_grow_columns(w, c(1.80, 1.00), 5), c(a = 1.80, b = 0.83))
  expect_equal(lss_grow_columns(w, c(3.00, 1.00), 5), c(a = 2.05, b = 0.58))
  # No room, no growth.
  expect_identical(lss_grow_columns(w, c(3.00, 1.00), -1), w)
  expect_equal(lss_grow_columns(c(x = 1), 9, 2, share = 0.5), c(x = 2))
})

# ---- Variable column of the table ------------------------------------------

test_that("table: the Variable column keeps 1.30 in when every name fits", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  g <- cw_table_grid(cw_render(cw_lss(), "table"))
  expect_length(g, 9L)
  expect_equal(g[[3]], 1.30, tolerance = 1e-3)
  expect_equal(g[[6]], 0.58, tolerance = 1e-3)
})

test_that("table: the Variable column grows for a long name", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  lss <- cw_lss()
  name <- "satisfactionwithpublicservices"
  lss$questions$title[3] <- name
  doc <- cw_render(lss, "table")
  g <- cw_table_grid(doc)
  expect_true(name %in% parity_table_grid(doc, c("fr", "de"))[, "Variable"])
  # Two languages: the names are in bold at theme$size_meta, 3 pt of padding
  # on each side.
  need <- cw_need(name, lss_render_theme()$size_meta, 6, bold = TRUE)
  expect_gt(need, 1.30)
  # With Calibri the name fits within the cap. With a wider font the cap
  # can stop the column first.
  expect_equal(g[[3]], min(need, 1.30 + 0.15 * cw_room(g)), tolerance = 1e-3)
  # The extra width comes from the language columns, shared between them.
  expect_equal(sum(g), lss_content_width_in("A4-landscape"), tolerance = 1e-2)
  expect_equal(g[[8]], g[[9]], tolerance = 1e-3)
})

test_that("table: the Variable column stops at the cap", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  lss <- cw_lss()
  lss$questions$title[3] <- strrep("abcdefghij", 8)
  g <- cw_table_grid(cw_render(lss, "table"))
  lang <- sum(g[8:9])
  grown <- g[[3]] - 1.30
  expect_gt(grown, 0)
  # The room of the language columns before the growth is what they have
  # now plus what the Variable column took; they keep 85% of it.
  # The grid holds whole twips (1/1440 in): two of them are allowed.
  room <- lang + grown
  expect_lt(abs(grown - 0.15 * room), 2 / 1440)
  expect_equal(lang, 0.85 * room, tolerance = 1e-3)
  # With Calibri the meta columns are at their minimum (4.47 in): on A4
  # landscape the budget is 0.7875 in.
  if (cw_has_calibri()) {
    room_a4 <- lss_content_width_in("A4-landscape") - 4.47
    expect_equal(g[[3]], 1.30 + 0.15 * room_a4, tolerance = 1e-3)
  }
  # In portrait the budget is smaller.
  gp <- cw_table_grid(cw_render(lss, "table", page_format = "A4-portrait"))
  expect_lt(abs((gp[[3]] - 1.30) - 0.15 * cw_room(gp)), 2 / 1440)
  expect_lt(gp[[3]], g[[3]])
})

# ---- Filter column of the table ---------------------------------------------

test_that("table: the Filter column grows for a long word of a condition", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  lss <- cw_lss()
  word <- "satisfactionwith"
  lss$questions$relevance[3] <- sprintf("((%s.NAOK == 1))", word)
  doc <- cw_render(lss, "table")
  filter <- parity_table_grid(doc, c("fr", "de"))[, "Filter"]
  expect_true(any(grepl(word, filter, fixed = TRUE)))
  g <- cw_table_grid(doc)
  # The plain text of a condition is regular, at theme$size_meta.
  need <- cw_need(word, lss_render_theme()$size_meta, 6)
  expect_gt(need, 0.58)
  expect_equal(g[[6]], need, tolerance = 1e-3)
  expect_equal(g[[3]], 1.30, tolerance = 1e-3)
  expect_equal(sum(g), lss_content_width_in("A4-landscape"), tolerance = 1e-2)
})

test_that("table: the Filter column takes what the Variable column leaves", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  word <- strrep("abcdefghij", 8)
  lss <- cw_lss()
  lss$questions$relevance[3] <- sprintf("((%s.NAOK == 1))", word)
  # Alone, the Filter column takes the whole budget.
  g <- cw_table_grid(cw_render(lss, "table"))
  budget <- 0.15 * cw_room(g)
  expect_equal(g[[3]], 1.30, tolerance = 1e-3)
  expect_equal(g[[6]], 0.58 + budget, tolerance = 1e-3)
  # A long name takes its part first; the Filter column gets the rest.
  name <- "satisfactionwithpublicservices"
  lss$questions$title[3] <- name
  g2 <- cw_table_grid(cw_render(lss, "table"))
  grown <- g2[[3]] - 1.30
  expect_gt(grown, 0)
  expect_equal(g2[[6]], 0.58 + budget - grown, tolerance = 1e-3)
  if (cw_has_calibri()) {
    # With Calibri the name needs less than the budget: the Filter column
    # gets the rest.
    expect_gt(g2[[6]], 0.58)
  }
  # A name that takes the whole budget leaves the Filter column as it was.
  lss$questions$title[2] <- strrep("abcdefghij", 8)
  g3 <- cw_table_grid(cw_render(lss, "table"))
  expect_equal(g3[[3]], 1.30 + budget, tolerance = 1e-3)
  expect_equal(g3[[6]], 0.58, tolerance = 1e-3)
})

# ---- Label column of the cards ----------------------------------------------

test_that("cards: the Label column keeps 1.0 in at the default theme", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  # Measured with Calibri every word fits in 1.0 in; the estimate of a
  # machine without the measure may need a little more.
  for (chrome in c("en", "fr", "de")) {
    grids <- cw_card_grids(cw_render(cw_lss(), "cards", chrome_lang = chrome),
                           chrome)
    expect_gt(length(grids), 0L)
    first <- vapply(grids, function(g) g[[1]], 0)
    expect_lt(diff(range(first)), 1e-3)
    if (cw_has_calibri()) {
      expect_equal(first[[1]], 1.0, tolerance = 1e-3, info = chrome)
    } else {
      expect_gte(first[[1]], 1.0 - 1e-3)
    }
  }
})

test_that("cards: one wider Label column for a larger base_size", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  grids <- cw_card_grids(cw_render(cw_lss(), "cards", chrome_lang = "fr",
                                   base_size = 12), "fr")
  first <- vapply(grids, function(g) g[[1]], 0)
  # One width for every card of the document.
  expect_lt(diff(range(first)), 1e-3)
  # The labels are bold at theme$size_question, 4 pt of padding on each side.
  need <- cw_need("Commentaire", 12, 8, bold = TRUE)
  expect_gt(need, 1.0)
  expect_gte(first[[1]], need - 1e-3)
  # The language columns share the rest of the content width.
  g <- grids[[1]]
  expect_equal(sum(g), lss_content_width_in("A4-portrait"), tolerance = 1e-2)
  expect_equal(g[[2]], g[[3]], tolerance = 1e-3)
})

test_that("cards: the Label column grows for a long code, up to the cap", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  lss <- cw_lss()
  code <- "satisfactionwith"
  lss$subquestions$title[1] <- code
  grids <- cw_card_grids(cw_render(lss, "cards"))
  first <- vapply(grids, function(g) g[[1]], 0)
  # The codes are regular, at theme$size_question.
  need <- cw_need(code, lss_render_theme()$size_question, 8)
  expect_gt(need, 1.0)
  expect_equal(first, rep(need, length(first)), tolerance = 1e-3)
  # A code too long for the budget: the column stops at the cap and the
  # language columns keep 85% of their room.
  lss$subquestions$title[1] <- strrep("abcdefghij", 8)
  g <- cw_card_grids(cw_render(lss, "cards"))[[1]]
  room <- lss_content_width_in("A4-portrait") - 1.0
  expect_equal(g[[1]], 1.0 + 0.15 * room, tolerance = 1e-3)
  expect_equal(sum(g[-1]), 0.85 * room, tolerance = 1e-3)
})

test_that("cards: lss_cards_label_width() counts labels, names and codes", {
  th <- lss_render_theme()
  th$chrome <- lss_chrome_strings("en")
  th$content_width_in <- 6.30
  model <- lss_model(cw_lss())
  langs <- model$languages
  w <- function(theme = th, model_ = model, attrs = "prefix") {
    lss_cards_label_width(model_, theme, langs, attrs, measure = FALSE)
  }
  # The estimate (0.56 em per character) may need a little more than the
  # measure, never less than 1.0 in.
  base <- w()
  expect_gte(base, 1.0)
  # A name of show_attrs printed as its own label counts, in bold.
  m2 <- model
  q <- m2$groups[[1]]$questions[[1]]
  q$attributes <- data.frame(attribute = "averylongattribute",
                             value = "x", language = "",
                             stringsAsFactors = FALSE)
  m2$groups[[1]]$questions[[1]] <- q
  need <- lss_filter_label_width("averylongattribute", th$font_body,
                                 th$size_question, 8, measure = FALSE,
                                 bold = TRUE)
  expect_gt(need, base)
  expect_equal(w(model_ = m2, attrs = "averylongattribute"), need)
  # Without the name in show_attrs, the row is not printed and not counted.
  expect_identical(w(model_ = m2, attrs = "prefix"), base)
  # A row label of the pack counts; a string the cards print under the meta
  # band does not.
  long <- strrep("m", 40)
  th2 <- th
  th2$chrome$item_hidden <- long
  expect_identical(w(theme = th2), base)
  th2$chrome$item_encrypted <- long
  expect_identical(w(theme = th2), base)
  th2$chrome$item_comment <- long
  expect_gt(w(theme = th2), base)
  # The estimate is used without the measure: a larger size needs more.
  big <- lss_render_theme(14L)
  big$chrome <- th$chrome
  big$content_width_in <- 6.30
  expect_gt(w(theme = big), base)
})
