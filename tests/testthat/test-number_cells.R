# What a cell of an array of numbers (type ":") takes, by LimeSurvey's rule
# (RenderArrayMultiFlexNumbers.php): one reader, lss_number_cell(), gives
# the kind of cell and its numbers; the readable questionnaire, the cards
# and the table print what it gives.

test_that("lss_number_cell() follows LimeSurvey's rule on the bounds", {
  # Both bounds empty, the maximum alone, the minimum alone.
  expect_identical(lss_number_cell(nc_q()), nc_list(1, 10))
  expect_identical(lss_number_cell(nc_q(multiflexible_max = "5")),
                   nc_list(1, 5))
  expect_identical(lss_number_cell(nc_q(multiflexible_min = "3")),
                   nc_list(3, 13))
  # Both, the minimum below the maximum.
  expect_identical(
    lss_number_cell(nc_q(multiflexible_min = "0", multiflexible_max = "20")),
    nc_list(0, 20)
  )
  expect_identical(
    lss_number_cell(nc_q(multiflexible_min = "-5", multiflexible_max = "5")),
    nc_list(-5, 5)
  )
  # Both, the minimum not below the maximum: 1 to 10.
  expect_identical(
    lss_number_cell(nc_q(multiflexible_min = "10", multiflexible_max = "5")),
    nc_list(1, 10)
  )
  expect_identical(
    lss_number_cell(nc_q(multiflexible_min = "5", multiflexible_max = "5")),
    nc_list(1, 10)
  )
  # The bounds are trimmed; a bound of blanks is empty.
  expect_identical(
    lss_number_cell(nc_q(multiflexible_min = " 2 ", multiflexible_max = "8\n")),
    nc_list(2, 8)
  )
  expect_identical(
    lss_number_cell(nc_q(multiflexible_min = "  ", multiflexible_max = "4")),
    nc_list(1, 4)
  )
  # A bound that is not a number counts as not set.
  expect_identical(
    lss_number_cell(nc_q(multiflexible_min = "x", multiflexible_max = "5")),
    nc_list(1, 5)
  )
})

test_that("lss_number_cell() reads the step: 1 when empty, 0 or negative", {
  # 1 to 10 in steps of 5 offers 1 and 6.
  expect_identical(lss_number_cell(nc_q(multiflexible_step = "5")),
                   nc_list(1, 6, 5))
  expect_identical(lss_number_cell(nc_q(multiflexible_step = " 0.5 ")),
                   nc_list(1, 10, 0.5))
  expect_identical(lss_number_cell(nc_q(multiflexible_step = "")),
                   nc_list(1, 10))
  expect_identical(lss_number_cell(nc_q(multiflexible_step = "0")),
                   nc_list(1, 10))
  expect_identical(lss_number_cell(nc_q(multiflexible_step = "-2")),
                   nc_list(1, 10))
  expect_identical(lss_number_cell(nc_q(multiflexible_step = "two")),
                   nc_list(1, 10))
})

test_that("lss_number_cell(): the lowest and the highest value offered", {
  q <- function(...) {
    nc_q(multiflexible_min = "1", multiflexible_max = "10",
         multiflexible_step = "4", ...)
  }
  # The far end is not offered: 1, 5, 9; with reverse 10, 6, 2.
  expect_identical(lss_number_cell(q()), nc_list(1, 9, 4))
  expect_identical(lss_number_cell(q(reverse = "1")), nc_list(2, 10, 4))
  expect_identical(lss_number_cell(q(reverse = " 1 ")), nc_list(2, 10, 4))
  expect_identical(lss_number_cell(q(reverse = "0")), nc_list(1, 9, 4))
  expect_identical(lss_number_cell(q(reverse = "")), nc_list(1, 9, 4))
  # A step that divides the range: reverse changes nothing.
  a <- c(multiflexible_min = "0", multiflexible_max = "20",
         multiflexible_step = "5")
  expect_identical(lss_number_cell(nc_q(a, reverse = "1")),
                   lss_number_cell(nc_q(a)))
  expect_identical(lss_number_cell(nc_q(a, reverse = "1")), nc_list(0, 20, 5))
  # The noise of doubles: 0 to 1 in steps of 0.1 ends at 1, 0 to 0.3 in
  # steps of 0.1 at 0.3.
  cell <- lss_number_cell(nc_q(multiflexible_min = "0", multiflexible_max = "1",
                               multiflexible_step = "0.1"))
  expect_equal(cell, nc_list(0, 1, 0.1))
  cell <- lss_number_cell(nc_q(multiflexible_min = "0",
                               multiflexible_max = "0.3",
                               multiflexible_step = "0.1"))
  expect_equal(cell, nc_list(0, 0.3, 0.1))
  # A step larger than the range: one value, the minimum, or the maximum
  # with reverse.
  b <- c(multiflexible_min = "0", multiflexible_max = "5",
         multiflexible_step = "10")
  expect_identical(lss_number_cell(nc_q(b)), nc_list(0, 0, 10))
  expect_identical(lss_number_cell(nc_q(b, reverse = "1")), nc_list(5, 5, 10))
})

test_that("lss_number_cell(): a checkbox, then text inputs, else a list", {
  none <- list(min = NA_real_, max = NA_real_, step = NA_real_)
  # The checkbox wins over the text inputs and the bounds.
  expect_identical(
    lss_number_cell(nc_q(multiflexible_checkbox = "1", input_boxes = "1",
                         multiflexible_max = "5")),
    c(list(kind = "checkbox"), none)
  )
  expect_identical(
    lss_number_cell(nc_q(multiflexible_checkbox = "0", input_boxes = "1",
                         multiflexible_max = "5")),
    c(list(kind = "number"), none)
  )
  expect_identical(
    lss_number_cell(nc_q(input_boxes = "0", multiflexible_max = "4")),
    nc_list(1, 4)
  )
  expect_identical(lss_number_cell(nc_q(multiflexible_checkbox = "")),
                   nc_list(1, 10))
  # Another type: no cell of numbers.
  expect_null(lss_number_cell(nc_q(type = ";")))
  expect_null(lss_number_cell(nc_q(type = "N")))
  # The first value the question stores, or the reader given.
  q <- nc_q()
  q$attributes <- data.frame(
    qid = "0", attribute = c("multiflexible_max", "multiflexible_max"),
    value = c("", "7"), language = c("", "fr"), stringsAsFactors = FALSE
  )
  expect_identical(lss_number_cell(q), nc_list(1, 7))
  get <- function(name) if (identical(name, "multiflexible_max")) "3" else NA
  expect_identical(lss_number_cell(q, get), nc_list(1, 3))
})

test_that("lss_number_token(): the range, else the values offered", {
  tok <- function(...) lss_number_token(lss_number_cell(nc_q(...)))
  # Step 1 from 0 or more: the range.
  expect_identical(tok(), "1-10")
  expect_identical(tok(multiflexible_min = "0", multiflexible_max = "10"),
                   "0-10")
  expect_identical(tok(multiflexible_min = "0.5", multiflexible_max = "3.5"),
                   "0.5-3.5")
  # Else the values: four or fewer, all of them.
  expect_identical(tok(multiflexible_min = "1", multiflexible_max = "10",
                       multiflexible_step = "4"), "1, 5, 9")
  expect_identical(tok(multiflexible_min = "1", multiflexible_max = "10",
                       multiflexible_step = "4", reverse = "1"), "2, 6, 10")
  expect_identical(tok(multiflexible_min = "2", multiflexible_max = "8",
                       multiflexible_step = "2"), "2, 4, 6, 8")
  expect_identical(tok(multiflexible_min = "-1", multiflexible_max = "1"),
                   "-1, 0, 1")
  expect_identical(tok(multiflexible_min = "0", multiflexible_max = "5",
                       multiflexible_step = "10"), "0")
  # One value with a step of 1: the value, not a range.
  expect_identical(tok(multiflexible_min = "0", multiflexible_max = "0.5"),
                   "0")
  # More: the first two, an ellipsis, the last.
  expect_identical(tok(multiflexible_min = "0", multiflexible_max = "20",
                       multiflexible_step = "5"), "0, 5, \u2026, 20")
  expect_identical(tok(multiflexible_min = "-3", multiflexible_max = "3"),
                   "-3, -2, \u2026, 3")
  expect_identical(tok(multiflexible_min = "0", multiflexible_max = "1",
                       multiflexible_step = "0.1"), "0, 0.1, \u2026, 1")
  expect_identical(tok(multiflexible_min = "0", multiflexible_max = "1",
                       multiflexible_step = "0.25"), "0, 0.25, \u2026, 1")
  # A checkbox, a number field.
  expect_identical(tok(multiflexible_checkbox = "1"), "1/blank")
  expect_identical(tok(input_boxes = "1"), "[num]")
})

test_that("the readable questionnaire prints the values offered", {
  skip_on_cran()
  skip_if_not_installed("officer")
  for (cs in nc_cases()) {
    q <- nc_question(cs$code)
    for (lg in c("en", "fr")) {
      ctx <- lss_q_context(nc_lss(), lg, chrome_lang = lg, measure = FALSE)
      expect_identical(lss_q_cell_text(ctx, q), cs[[paste0("q_", lg)]],
                       info = paste(cs$code, lg))
    }
  }
})

test_that("the readable questionnaire prints each case after its columns", {
  skip_on_cran()
  skip_if_not_installed("officer")
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out), add = TRUE)
  suppressMessages(render_questionnaire(nc_lss(), out, language = "en"))
  s <- officer::docx_summary(officer::read_docx(out))
  text <- s$text[!is.na(s$text)]
  got <- sub("^For each row and each column: ", "",
             grep("^For each row and each column: ", text, value = TRUE))
  expect_identical(got, vapply(nc_cases(), `[[`, "", "q_en"))
})

test_that("cards: the Value row of a cell says what the cell takes", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  cards <- parity_render(nc_lss(), "cards", key = "number_cells")
  for (cs in nc_cases()) {
    var <- paste0(cs$code, "[R_C]")
    rows <- parity_card_rows(cards, var)
    v <- Filter(function(r) identical(r[1], "Value"), rows)
    expect_length(v, 1L)
    expect_identical(v[[1]], c("Value", cs$cards, cs$cards), info = cs$code)
    # The Value row is the last row of the card: no row per value.
    expect_identical(rows[[length(rows)]][1], "Value", info = cs$code)
    # The bounds of a number field in the Validation row; no such row for
    # a list or a checkbox.
    r <- Filter(function(r) identical(r[1], "Validation"), rows)
    if (is.null(cs$rules)) {
      expect_length(r, 0L)
    } else {
      expect_length(r, 1L)
      expect_identical(r[[1]], c("Validation", cs$rules, cs$rules),
                       info = cs$code)
    }
    # The Type of the meta band follows the kind of cell.
    band <- Filter(function(t) any(vapply(t, function(x) var %in% x,
                                          logical(1))), cards$tables)[[1]]
    expect_identical(band[[2]][3], cs$type, info = cs$code)
  }
})

test_that("table: the Value cell of a cell holds the token of the cell", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  doc <- parity_render(nc_lss(), "table", key = "number_cells")
  grid <- parity_table_grid(doc)
  for (cs in nc_cases()) {
    b <- parity_grid_block(grid, paste0(cs$code, "[R_C]"))
    expect_identical(unname(b[1, "Value"]), cs$table, info = cs$code)
    expect_identical(unname(b[1, "Type"]), cs$type, info = cs$code)
    # The bounds of a number field: the Validation row under the cell.
    want <- c("Question", if (!is.null(cs$rules)) "Validation",
              if (identical(cs$code, "shuffled")) "Order")
    expect_identical(unname(b[, "Field"]), want, info = cs$code)
    if (!is.null(cs$rules)) {
      expect_identical(unname(b[2, c("en", "fr")]), rep(cs$rules, 2L),
                       info = cs$code)
    }
  }
  # The order of the subquestions keeps its row after the cell.
  b <- parity_grid_block(grid, "shuffled[R_C]")
  expect_identical(unname(b[2, "en"]), "Subquestions shown in random order")
})

test_that("the bounds of a number field print only with the validation family", {
  th <- lss_render_theme()
  th$chrome <- lss_chrome_strings("en")
  langs <- c("en", "fr")
  names_of <- function(q, show) {
    vapply(lss_attr_items(q, langs, th, show), function(i) i$attribute, "")
  }
  both <- c(multiflexible_min = "0", multiflexible_max = "20")
  num <- nc_q(input_boxes = "1", both)
  expect_identical(names_of(num, "validation"),
                   c("multiflexible_min", "multiflexible_max"))
  expect_identical(names_of(nc_q(input_boxes = "1", multiflexible_min = "3"),
                            "validation"), "multiflexible_min")
  expect_identical(names_of(nc_q(input_boxes = "1", multiflexible_max = "5"),
                            "validation"), "multiflexible_max")
  # After the bounds of a numerical input.
  expect_identical(
    names_of(nc_q(input_boxes = "1", both, max_num_value_n = "9",
                  min_num_value_n = "1", num_value_int_only = "1"),
             "validation"),
    c("min_num_value_n", "max_num_value_n", "multiflexible_min",
      "multiflexible_max", "num_value_int_only")
  )
  # A list, a checkbox, another type: no rule.
  expect_length(names_of(nc_q(both), "validation"), 0L)
  expect_length(names_of(nc_q(multiflexible_checkbox = "1", input_boxes = "1",
                              both), "validation"), 0L)
  expect_length(names_of(nc_q(both, type = "N"), "validation"), 0L)
  expect_length(names_of(nc_q(both, input_boxes = "1", type = ";"),
                         "validation"), 0L)
  # Without the validation family: no line; named by itself: its line.
  expect_length(names_of(num, c("prefix", "suffix", "time_limit")), 0L)
  expect_identical(names_of(num, "multiflexible_max"), "multiflexible_max")
  expect_length(names_of(nc_q(both), "multiflexible_max"), 0L)
  # The rules row: one line per bound, as stored.
  r <- lss_attr_rows(num, langs, th, "validation")
  expect_length(r, 1L)
  expect_identical(r[[1]]$kind, "rules")
  expect_identical(r[[1]]$texts$en, "Minimum value: 0\nMaximum value: 20")
  # The labels in the five chrome languages: those of the bounds of a
  # numerical input.
  for (lg in c("en", "fr", "de", "es", "it")) {
    pack <- lss_chrome_strings(lg)
    expect_identical(pack$attr_multiflexible_min, pack$attr_min_num_value_n,
                     info = lg)
    expect_identical(pack$attr_multiflexible_max, pack$attr_max_num_value_n,
                     info = lg)
    th$chrome <- pack
    labels <- vapply(lss_attr_items(num, langs, th, "validation"),
                     function(i) i$label, "")
    expect_identical(labels, c(pack$attr_min_num_value_n,
                               pack$attr_max_num_value_n), info = lg)
  }
  expect_identical(lss_attr_known()$multiflexible_min$kind, "value")
  expect_identical(lss_attr_known()$multiflexible_max$family, "validation")
})

test_that("the descriptor, the token and the Type in the five chrome languages", {
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  want <- list(
    en = c("Number from 0 to 20, in steps of 5", "Number from 1 to 10",
           "Checkbox: 1 = checked, blank = not checked"),
    fr = c("Nombre de 0 \u00E0 20, par pas de 5", "Nombre de 1 \u00E0 10",
           "Case \u00E0 cocher\u00A0: 1 = coch\u00E9e, vide = non coch\u00E9e"),
    de = c("Zahl von 0 bis 20, in Schritten von 5", "Zahl von 1 bis 10",
           "Kontrollk\u00E4stchen: 1 = markiert, leer = nicht markiert"),
    es = c("N\u00FAmero de 0 a 20, en pasos de 5", "N\u00FAmero de 1 a 10",
           "Casilla de verificaci\u00F3n: 1 = marcada, vac\u00EDo = no marcada"),
    it = c("Numero da 0 a 20, a passi di 5", "Numero da 1 a 10",
           "Casella di controllo: 1 = selezionata, vuoto = non selezionata")
  )
  steps <- nc_q(multiflexible_min = "0", multiflexible_max = "20",
                multiflexible_step = "5")
  plain <- nc_q()
  box <- nc_q(multiflexible_checkbox = "1")
  field <- nc_q(input_boxes = "1")
  langs <- c("en", "fr")
  props <- officer::fp_text()
  for (lg in names(want)) {
    th <- lss_render_theme()
    th$chrome <- lss_chrome_strings(lg)
    w <- want[[lg]]
    for (k in 1:3) {
      row <- lss_value_implicit_row(list(steps, plain, box)[[k]], langs, th)
      expect_identical(row$texts, list(en = w[k], fr = w[k]),
                       info = paste(lg, k))
      expect_true(isTRUE(row$section_header) && isTRUE(row$span_note))
    }
    row <- lss_value_implicit_row(field, langs, th)
    expect_identical(row$texts$en, th$chrome$value_numeric_input)
    # The tokens of the table hold no word: the same in every language.
    for (x in list(list(steps, "0, 5, \u2026, 20"), list(plain, "1-10"),
                   list(box, "1/blank"), list(field, "[num]"))) {
      p <- lss_table_value_paragraph(list(q = x[[1]]), th, props, props)
      expect_identical(p[[1]]$txt, x[[2]], info = lg)
    }
    # The Type: a list is a single choice, a number field a number, a
    # checkbox a multiple choice.
    expect_identical(lss_localized_type_label(steps, th),
                     th$chrome$type_single_choice)
    expect_identical(lss_localized_type_label(field, th),
                     th$chrome$type_number)
    expect_identical(lss_localized_type_label(box, th),
                     th$chrome$type_multiple_choice)
  }
  # The Word form reads the label of a question without attributes: a
  # single choice.
  th <- lss_render_theme()
  th$chrome <- lss_chrome_strings("en")
  expect_identical(
    lss_localized_type_label(list(type = ":", type_label = "x"), th),
    "Single choice"
  )
  expect_null(lss_chrome_strings("en")$value_number_step_token_fmt)
})

test_that("lss_number_text() writes a number as LimeSurvey stores it", {
  expect_identical(lss_number_text(0.5), "0.5")
  expect_identical(lss_number_text(1e6), "1000000")
  expect_identical(lss_number_text(-5), "-5")
  expect_identical(lss_number_text(2.25), "2.25")
  expect_identical(lss_number_text(0.1 * 3), "0.3")
})
