# The question type J (Map), a type of its own since LimeSurvey 7.12.0: one
# text column, which begins with latitude;longitude (four more parts,
# ;city;state;country;postal, follow with Google Maps). Every renderer
# documents it as a question with one column: its type label, its value
# descriptor in the cards, the token [lat;lng] in the table (six parts with
# Google Maps), its answer line in the readable questionnaire. A short text
# with the map option, the form of the question in a file written before
# LimeSurvey 7.12.0, is read as a map question, as the import of LimeSurvey
# 7.14.0 does. The writer has no
# kind for it. Also the names of the fallback table of themes.

mt_theme <- function(lang = "en") {
  th <- lss_render_theme()
  th$chrome <- lss_chrome_strings(lang)
  th
}
MT_LANGS <- c("en", "fr", "de", "es", "it")

# The demo with emailcontact (a short text) as a map question, and three
# other questions. form = "J": the question has type J on the theme map;
# form = "S": it stays a short text on the theme shortfreetext with the two
# attribute rows real exports carry, location_mapservice at 100 and
# display_rows empty.
mt_lss <- function(form = "J") {
  key <- paste0("map_", form)
  hit <- lss_fixture_cache[[key]]
  if (!is.null(hit)) return(hit)
  lss <- demo_lss()
  q <- lss$questions$title == "emailcontact"
  if (identical(form, "J")) {
    lss$questions$type[q] <- "J"
    lss$questions$question_theme_name[q] <- "map"
  } else {
    lss$questions$question_theme_name[q] <- "shortfreetext"
    lss$question_attributes <- mt_add_attrs(
      lss$question_attributes, lss$questions$qid[q],
      c(location_mapservice = "100", display_rows = "")
    )
  }
  lss$questions <- lss$questions[lss$questions$title %in% c(
    "respondentrole", "occupation", "surveyinterest", "emailcontact"
  ), , drop = FALSE]
  lss_fixture_cache[[key]] <- lss
  lss
}
# Rows of question_attributes for `qid`, one per element of `attrs`
# (attribute = value), without a language.
mt_add_attrs <- function(qa, qid, attrs) {
  new <- qa[rep(1L, length(attrs)), , drop = FALSE]
  new$qid <- qid
  new$attribute <- names(attrs)
  new$value <- unname(attrs)
  if ("language" %in% names(new)) new$language <- ""
  rbind(qa, new)
}

# A small object for lss_map_as_question_type(): question 1 is a short text
# on `theme` with the attribute rows `attrs`.
mt_obj <- function(type = "S", theme = "shortfreetext",
                   attrs = c(location_mapservice = "100")) {
  qs <- data.frame(qid = c("1", "2"), type = c(type, "T"),
                   title = c("loc", "txt"),
                   question_theme_name = c(theme, "longfreetext"),
                   stringsAsFactors = FALSE)
  qa <- data.frame(qid = rep("1", length(attrs)), attribute = names(attrs),
                   value = unname(attrs), language = "",
                   stringsAsFactors = FALSE)
  structure(list(questions = qs, question_attributes = qa), class = "lss")
}
mt_type <- function(lss) lss_map_as_question_type(lss)$questions$type[1]

# ---- the type table and the labels ----------------------------------------

test_that("J is a question with one text column", {
  info <- lss_type_info("J")
  expect_identical(info$label, "Map")
  expect_identical(info$family, "text")
  expect_false(info$has_answers)
  expect_false(info$has_subquestions)
  expect_false(info$has_scales)
  expect_false(info$display_only)
  expect_identical(lss_type_label("J"), "Map")
  expect_identical(lss_question_label("J", "map"), "Map")
  expect_identical(lss_methodological_label("J", "map"), "Map")
})

test_that("a type still unknown keeps its Unknown type label", {
  expect_identical(lss_question_label("Z", "custom_theme"),
                   "Unknown type (Z / custom_theme)")
  expect_identical(lss_methodological_label("Z", "custom_theme"),
                   "Unknown type (Z / custom_theme)")
  expect_identical(lss_type_label("Z"), "Unknown type (Z)")
  q <- list(type = "Z", type_label = "Unknown type (Z / custom_theme)")
  expect_identical(lss_localized_type_label(q, mt_theme("fr")),
                   "Unknown type (Z / custom_theme)")
})

test_that("the three strings of the Map type in the five languages", {
  expected <- list(
    en = c("Map", "Position chosen on a map (latitude;longitude)",
           "position on a map"),
    fr = c("Carte", "Position choisie sur une carte (latitude;longitude)",
           "position sur une carte"),
    de = c("Karte",
           "Auf einer Karte gew\u00E4hlte Position (Breitengrad;L\u00E4ngengrad)",
           "Position auf einer Karte"),
    es = c("Mapa", "Posici\u00F3n elegida en un mapa (latitud;longitud)",
           "posici\u00F3n en un mapa"),
    it = c("Mappa", "Posizione scelta su una mappa (latitudine;longitudine)",
           "posizione su una mappa")
  )
  for (lg in MT_LANGS) {
    ch <- lss_chrome_strings(lg)
    expect_identical(c(ch$type_map, ch$value_map, ch$q_open_map),
                     expected[[lg]], info = lg)
    # The type label of the documents, in the chrome language.
    expect_identical(
      lss_localized_type_label(list(type = "J", type_label = "Map"),
                               mt_theme(lg)),
      expected[[lg]][1], info = lg
    )
  }
})

test_that("cards: the Value row of a Map question", {
  row <- lss_value_implicit_row(list(type = "J"), c("en", "fr"), mt_theme())
  expect_identical(row$label, "Value")
  expect_identical(row$texts,
                   list(en = "Position chosen on a map (latitude;longitude)",
                        fr = "Position chosen on a map (latitude;longitude)"))
  expect_true(isTRUE(row$span_note))
  row <- lss_value_implicit_row(list(type = "J"), "en", mt_theme("de"))
  expect_identical(
    row$texts$en,
    "Auf einer Karte gew\u00E4hlte Position (Breitengrad;L\u00E4ngengrad)"
  )
})

test_that("the parts of a map answer follow the map service", {
  q <- function(attrs) {
    list(type = "J", attributes = data.frame(
      attribute = names(attrs), value = unname(attrs), language = "",
      stringsAsFactors = FALSE
    ))
  }
  value <- function(attrs, lang = "en") {
    lss_value_implicit_row(q(attrs), "en", mt_theme(lang))$texts$en
  }
  # OpenStreetMap, the default.
  expect_identical(value(c(location_mapservice = "100")),
                   "Position chosen on a map (latitude;longitude)")
  expect_identical(lss_map_value(list(type = "J"), lss_chrome_strings("en")),
                   "Position chosen on a map (latitude;longitude)")
  # Google Maps without a part asked for.
  expect_identical(
    value(c(location_mapservice = "1", location_city = "0")),
    "Position chosen on a Google map (latitude;longitude;;;;)"
  )
  # Google Maps with the city and the country.
  both <- c(location_mapservice = "1", location_city = "1",
            location_country = "1")
  expect_identical(
    value(both),
    "Position chosen on a Google map (latitude;longitude;city;;country;)"
  )
  expect_identical(
    value(both, "fr"),
    "Position choisie sur une carte Google (latitude;longitude;ville;;pays;)"
  )
})

test_that("table: the token of a map answer follows the map service", {
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  q <- function(attrs) {
    list(type = "J", attributes = data.frame(
      attribute = names(attrs), value = unname(attrs), language = "",
      stringsAsFactors = FALSE
    ))
  }
  token <- function(attrs) {
    p <- lss_table_value_paragraph(list(kind = "question", q = q(attrs)),
                                   mt_theme(), officer::fp_text(),
                                   officer::fp_text())
    paste(p[[1]]$txt, collapse = "")
  }
  # OpenStreetMap.
  expect_identical(token(c(location_mapservice = "100")), "[lat;lng]")
  expect_identical(lss_map_token(list(type = "J")), "[lat;lng]")
  # Google Maps without a part, with the city and the country, with all.
  expect_identical(token(c(location_mapservice = "1")), "[lat;lng;;;;]")
  expect_identical(
    token(c(location_mapservice = "1", location_city = "1",
            location_country = "1")),
    "[lat;lng;city;;country;]"
  )
  expect_identical(
    token(c(location_mapservice = "1", location_city = "1",
            location_state = "1", location_country = "1",
            location_postal = "1")),
    "[lat;lng;city;state;country;postal]"
  )
})

test_that("the two layouts name the same parts of a map answer", {
  ch <- lss_chrome_strings("en")
  names4 <- c(city = "location_city", state = "location_state",
              country = "location_country", postal = "location_postal")
  for (k in 0:15) {
    on <- bitwAnd(k, c(1L, 2L, 4L, 8L)) > 0L
    attrs <- c(location_mapservice = "1",
               stats::setNames(ifelse(on, "1", "0"), names4))
    q <- list(type = "J", attributes = data.frame(
      attribute = names(attrs), value = unname(attrs), language = "",
      stringsAsFactors = FALSE
    ))
    card <- sub("^Position chosen on a Google map \\((.*)\\)$", "\\1",
                lss_map_value(q, ch))
    card <- sub("postal code", "postal",
                sub("^latitude;longitude", "lat;lng", card))
    expect_identical(sprintf("[%s]", card), lss_map_token(q), info = k)
  }
})

test_that("questionnaire: the answer line of a Map question", {
  expect_identical(lss_q_open_key("J"), "q_open_map")
  expect_identical(lss_q_open_key("S"), "q_open_short_text")
  expect_identical(lss_q_open_key("Z"), "q_open_free")
})

# ---- the theme names --------------------------------------------------------

test_that("the fallback table uses the theme names of LimeSurvey 7.14.0", {
  th <- lss_core_themes()
  expect_identical(unname(th[c("file_upload", "arrays/multiflexi",
                               "arrays/texts", "map", "5pointchoice")]),
                   c("File upload", "Array (numbers)", "Array (texts)", "Map",
                     "5 point choice"))
  expect_false(any(c("upload_files", "arrays/array_numbers",
                     "arrays/array_texts", "fivepointchoice") %in% names(th)))
  # The fallback reads them for a code it does not know.
  expect_identical(lss_question_label(rep("Z", 5L),
                                      c("file_upload", "arrays/multiflexi",
                                        "arrays/texts", "map", "5pointchoice")),
                   c("File upload", "Array (numbers)", "Array (texts)", "Map",
                     "5 point choice"))
  expect_identical(lss_question_label("Z", "upload_files"),
                   "Unknown type (Z / upload_files)")
})

test_that("every theme the writer writes is in the fallback table, with its type label", {
  th <- lss_core_themes()
  for (i in seq_len(nrow(lss_kinds))) {
    theme <- lss_kinds$theme[[i]]
    expect_true(theme %in% names(th), info = theme)
    expect_identical(unname(th[theme]), lss_type_label(lss_kinds$type[[i]]),
                     info = theme)
  }
})

# ---- a short text with the map option ---------------------------------------

test_that("the value of location_mapservice decides", {
  expect_identical(mt_type(mt_obj(attrs = c(location_mapservice = "1"))), "J")
  expect_identical(mt_type(mt_obj(attrs = c(location_mapservice = "100"))), "J")
  expect_identical(mt_type(mt_obj(attrs = c(location_mapservice = "0"))), "S")
  expect_identical(mt_type(mt_obj(attrs = c(other_attr = "100"))), "S")
  out <- lss_map_as_question_type(mt_obj())
  expect_identical(out$questions$question_theme_name, c("map", "longfreetext"))
  # The attributes stay, and the long text keeps its type.
  expect_identical(out$question_attributes, mt_obj()$question_attributes)
  expect_identical(out$questions$type[2], "T")
})

test_that("display_rows with a value keeps the short text", {
  keep <- c(location_mapservice = "100", display_rows = "3")
  expect_identical(mt_type(mt_obj(attrs = keep)), "S")
  empty <- c(location_mapservice = "100", display_rows = "")
  expect_identical(mt_type(mt_obj(attrs = empty)), "J")
  blank <- c(location_mapservice = "100", display_rows = "  ")
  expect_identical(mt_type(mt_obj(attrs = blank)), "J")
  na <- mt_obj(attrs = c(location_mapservice = "100", display_rows = "x"))
  na$question_attributes$value[2] <- NA_character_
  expect_identical(mt_type(na), "J")
})

test_that("the theme decides", {
  for (theme in c("", "core", "shortfreetext", "browserdetect", NA)) {
    expect_identical(mt_type(mt_obj(theme = theme)), "J", info = theme)
  }
  expect_identical(mt_type(mt_obj(theme = "my_short_text")), "S")
  # A table without the column: the type changes, no column is added.
  obj <- mt_obj()
  obj$questions$question_theme_name <- NULL
  out <- lss_map_as_question_type(obj)
  expect_identical(out$questions$type[1], "J")
  expect_false("question_theme_name" %in% names(out$questions))
})

test_that("a long text with the attribute keeps its type", {
  expect_identical(mt_type(mt_obj(type = "T", theme = "longfreetext")), "T")
})

test_that("an object without a map question comes back identical", {
  for (obj in list(mt_obj(attrs = c(location_mapservice = "0")),
                   mt_obj(theme = "my_short_text"))) {
    expect_identical(lss_map_as_question_type(obj), obj)
  }
  once <- lss_map_as_question_type(mt_obj())
  expect_identical(lss_map_as_question_type(once), once)
  # An object that lacks what the function reads.
  obj <- mt_obj()
  lacks <- list(
    within(unclass(obj), question_attributes <- NULL),
    within(unclass(obj), question_attributes$qid <- NULL),
    within(unclass(obj), question_attributes$attribute <- NULL),
    within(unclass(obj), question_attributes$value <- NULL),
    within(unclass(obj), questions$qid <- NULL),
    within(unclass(obj), questions$type <- NULL)
  )
  for (k in seq_along(lacks)) {
    x <- structure(lacks[[k]], class = "lss")
    expect_identical(lss_map_as_question_type(x), x, info = k)
  }
  demo <- demo_lss()
  expect_identical(lss_map_as_question_type(demo), demo)
})

test_that("lss_current_form() applies both conversions", {
  obj <- mt_obj()
  expect_identical(lss_current_form(obj), lss_map_as_question_type(obj))
  demo <- demo_lss()
  expect_identical(lss_current_form(demo), lss_ranking_as_subquestions(demo))
})

test_that("lss_model() reads the short text form as a map question", {
  lss <- mt_lss("S")
  m <- lss_model(lss, c("en", "fr"))
  qs <- unlist(lapply(m$groups, function(g) g$questions), recursive = FALSE)
  q <- Filter(function(x) identical(x$code, "emailcontact"), qs)[[1]]
  expect_identical(q$type, "J")
  expect_identical(q$type_label, "Map")
  # The object given to lss_model() is not changed.
  expect_identical(lss$questions$type[lss$questions$title == "emailcontact"], "S")
})

# ---- the writer ----------------------------------------------------------------

test_that("as_lss_spec() refuses a Map question with the reason of the table", {
  d <- lss_kinds_deferred[lss_kinds_deferred$type == "J", , drop = FALSE]
  expect_identical(nrow(d), 1L)
  expect_identical(d$label, "Map")
  expect_identical(d$reason, paste0(
    "A question type of its own since LimeSurvey 7.12.0, not yet seen in a ",
    "real export."
  ))
  err <- expect_error(as_lss_spec(mt_lss()), class = "lssdoc_unconvertible")
  row <- err$items[err$items$code == "emailcontact", , drop = FALSE]
  expect_identical(nrow(row), 1L)
  expect_identical(row$item, "type")
  expect_identical(row$reason, paste0(
    "Map (type \"J\") is not authorable: ", d$reason
  ))
})

# ---- the rendered documents, in both forms of the question ----------------------

test_that("cards: the card of a Map question", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  for (form in c("J", "S")) {
    doc <- parity_render(mt_lss(form), "cards", key = paste0("map_", form))
    band <- Filter(function(t) any(vapply(t, function(r) "emailcontact" %in% r,
                                          logical(1))), doc$tables)[[1]]
    expect_identical(parity_squish(band[[2]])[2:4],
                     c("emailcontact", "Map", "No"), info = form)
    rows <- parity_card_rows(doc, "emailcontact")
    value <- Filter(function(r) identical(r[[1]], "Value"), rows)
    expect_length(value, 1L)
    expect_identical(
      parity_squish(value[[1]]),
      c("Value", rep("Position chosen on a map (latitude;longitude)", 2L)),
      info = form
    )
    expect_false(any(grepl("Unknown type", unlist(doc$tables), fixed = TRUE)),
                 info = form)
  }
})

test_that("table: the row of a Map question", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  for (form in c("J", "S")) {
    grid <- parity_table_grid(parity_render(mt_lss(form), "table",
                                            key = paste0("map_", form)))
    k <- which(grid[, "Variable"] == "emailcontact")
    expect_length(k, 1L)
    expect_identical(unname(grid[k, c("Field", "Type", "Value")]),
                     c("Question", "Map", "[lat;lng]"), info = form)
    # The short text of the survey keeps the token of a text.
    s <- which(grid[, "Variable"] == "occupation")
    expect_identical(unname(grid[s, "Value"]), "[text]", info = form)
  }
})

test_that("questionnaire: the answer line of a Map question, in two languages", {
  skip_on_cran()
  skip_if_not_installed("officer")
  for (form in c("J", "S")) {
    for (lg in c("en", "fr")) {
      out <- tempfile(fileext = ".docx")
      suppressMessages(render_questionnaire(mt_lss(form), out, language = lg))
      txt <- officer::docx_summary(officer::read_docx(out))$text
      unlink(out)
      k <- grep("emailcontact", txt, fixed = TRUE)
      expect_length(k, 1L)
      want <- if (lg == "en") "Answer: position on a map" else
        "R\u00E9ponse\u00A0: position sur une carte"
      expect_identical(parity_squish(txt[k + 1L]), parity_squish(want),
                       info = paste(form, lg))
    }
  }
})
