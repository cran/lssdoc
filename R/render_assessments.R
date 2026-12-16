# The assessments of a survey: reading the rules of the file, modelling the
# rules and the scores, and the section "Assessments" of
# render_documentation().
#
# What LimeSurvey does, read in its source (7.14.0): the survey setting
# `assessments` is `Y` (on), `N` (off) or `I` (inherited from the survey
# group). The section `<assessments>` of the file holds the rules, one row
# per rule and language with the same `id`: a scope (`T` the whole survey,
# `G` one group, with its `gid`), a name, a minimum and a maximum (both
# included) and a message. At the end of the survey LimeSurvey shows the
# message of every rule whose range holds the total of its scope. The score
# of an answer option is `answers.assessment_value` (types 1, F, H, L, ! and
# O); the score of an option of a multiple choice (M, P) is the attribute
# `assessment_value` of its subquestion, 1 when the attribute is absent.

#' The columns of `lss$assessments`
#' @keywords internal
#' @noRd
LSS_ASSESSMENT_COLS <- c("id", "sid", "scope", "gid", "name", "minimum",
                         "maximum", "message", "language")

#' The assessment rules of a `.lss` file, in one data frame
#'
#' The section `assessments` of the file, with the columns
#' `LSS_ASSESSMENT_COLS`, all character, in that order: a column the file
#' lacks is `NA`, a column the file has in addition is dropped. A file
#' without the section, or whose section has no row, gives that data frame
#' with no row.
#'
#' @param doc The parsed XML document.
#' @keywords internal
#' @noRd
lss_assessments <- function(doc) {
  tab <- lss_section(doc, "assessments")
  if (is.null(tab)) tab <- data.frame()
  out <- lapply(LSS_ASSESSMENT_COLS, function(cc) {
    if (cc %in% names(tab)) {
      as.character(tab[[cc]])
    } else {
      rep(NA_character_, nrow(tab))
    }
  })
  names(out) <- LSS_ASSESSMENT_COLS
  as.data.frame(out, stringsAsFactors = FALSE)
}

#' The score of an option of a multiple choice
#'
#' The attribute `assessment_value` of the subquestion, its first value that
#' is not empty once trimmed, trimmed; `"1"` when it has none, the score
#' LimeSurvey gives a checked option.
#'
#' @param attrs The attributes of the subquestion (a data frame with
#'   `attribute` and `value`), or `NULL`.
#' @return A string.
#' @keywords internal
#' @noRd
lss_option_score <- function(attrs) {
  if (!is.data.frame(attrs) ||
      !all(c("attribute", "value") %in% names(attrs))) {
    return("1")
  }
  v <- attrs$value[attrs$attribute %in% "assessment_value"]
  v <- trimws(v[!is.na(v) & nzchar(trimws(v))])
  if (length(v)) v[1] else "1"
}

#' The assessment rules of a survey, one per id
#'
#' The rows of `lss$assessments` grouped by `id`, in the numeric order of
#' the ids. Each rule is a list: `id`, `scope`, `gid`, `minimum` and
#' `maximum` as stored in the first row of the id, and `names` and
#' `messages`, lists named by the languages `langs`, `NA` for a language
#' without a row.
#'
#' @param tab `lss$assessments`, or `NULL`.
#' @param langs The languages of the document.
#' @return A list, empty when there is no rule.
#' @keywords internal
#' @noRd
lss_assessment_rules <- function(tab, langs) {
  if (is.null(tab) || !is.data.frame(tab) || nrow(tab) == 0L ||
      !("id" %in% names(tab))) {
    return(list())
  }
  col <- function(name, rows) {
    if (name %in% names(tab)) {
      as.character(tab[[name]][rows])
    } else {
      rep(NA_character_, length(rows))
    }
  }
  ids <- unique(as.character(tab$id))
  ids <- ids[!is.na(ids)]
  ids <- ids[order(suppressWarnings(as.numeric(ids)), ids)]
  lapply(ids, function(id) {
    rows <- which(tab$id %in% id)
    lang <- col("language", rows)
    per_lang <- function(name) {
      v <- col(name, rows)
      stats::setNames(lapply(langs, function(lg) {
        hit <- which(lang %in% lg)
        if (length(hit)) v[hit[1]] else NA_character_
      }), langs)
    }
    list(
      id = id,
      scope = col("scope", rows[1]),
      gid = col("gid", rows[1]),
      minimum = col("minimum", rows[1]),
      maximum = col("maximum", rows[1]),
      names = per_lang("name"),
      messages = per_lang("message")
    )
  })
}

#' A message of a rule as plain text: the tags dropped and the white space
#' squished, as the quota messages are.
#' @keywords internal
#' @noRd
lss_assessment_text <- function(x) {
  if (is.null(x) || length(x) == 0L || is.na(x[1])) return("")
  gsub("[ \t\r\n]+", " ", trimws(gsub("<[^>]+>", " ", x[1])))
}

#' The rows of the table of the rules
#'
#' One row per rule of `model$assessments`, in their order: `rule`, its
#' name in the first language of the document that has one (the empty
#' marker when none has); `scope`, `assess_scope_total`, or
#' `assess_scope_group_fmt` with the title of the group as the table of
#' contents writes it (`lss_group_title()`; the gid when the group is not in
#' the model); `total`, `assess_range_fmt` with the minimum and the maximum
#' as stored; and `messages`, a list column, each a character vector named
#' by language holding the message of each language that has one, as plain
#' text.
#'
#' @param model The model of the document (`lss_model()`).
#' @param theme The theme (its `chrome` and `empty_marker`).
#' @return A data frame, no row without a rule.
#' @keywords internal
#' @noRd
lss_assessment_rule_rows <- function(model, theme) {
  chrome <- theme$chrome
  langs <- model$languages
  rules <- model$assessments
  gids <- vapply(model$groups, function(g) as.character(g$gid), character(1))
  rule <- vapply(rules, function(r) {
    name <- NA_character_
    for (lg in langs) {
      v <- r$names[[lg]]
      if (!is.null(v) && !is.na(v) && nzchar(trimws(v))) { name <- v; break }
    }
    if (is.na(name)) theme$empty_marker else name
  }, character(1))
  scope <- vapply(rules, function(r) {
    if (!identical(toupper(trimws(as.character(r$scope))), "G")) {
      return(chrome$assess_scope_total)
    }
    gi <- match(as.character(r$gid), gids)
    title <- if (is.na(gi)) {
      as.character(r$gid)
    } else {
      lss_group_title(model$groups[[gi]], langs)
    }
    sprintf(chrome$assess_scope_group_fmt, title)
  }, character(1))
  total <- vapply(rules, function(r) {
    sprintf(chrome$assess_range_fmt, r$minimum, r$maximum)
  }, character(1))
  messages <- lapply(rules, function(r) {
    m <- vapply(langs, function(lg) lss_assessment_text(r$messages[[lg]]),
                character(1))
    m[nzchar(m)]
  })
  out <- data.frame(rule = rule, scope = scope, total = total,
                    stringsAsFactors = FALSE)
  out$messages <- messages
  out
}

#' The rows of the table of the scores
#'
#' One row per question that has scores, in the order of the questionnaire:
#' `question`, its code, and `scores`, the pairs `code = score` of its
#' options joined by ", ". A score is printed as stored, `0` when empty.
#' A dual-scale array (type 1) has one line per scale, opened by
#' `assess_scale_fmt`, the lines joined by "\n". A question of the types 1,
#' F, H, L, ! and O whose options all score 0 is left out. A multiple
#' choice (M, P) lists its options with their scores (`lss_option_score()`),
#' 1 included. A question of another type has no scores.
#'
#' @param model The model of the document (`lss_model()`).
#' @param theme The theme (its `chrome`).
#' @return A data frame with `question` and `scores`, no row when no
#'   question has scores.
#' @keywords internal
#' @noRd
lss_assessment_score_rows <- function(model, theme) {
  chrome <- theme$chrome
  shown <- function(v) {
    v <- trimws(as.character(v))
    ifelse(is.na(v) | !nzchar(v), "0", v)
  }
  pairs <- function(codes, values) {
    paste(sprintf("%s = %s", codes, shown(values)), collapse = ", ")
  }
  question <- character(0)
  scores <- character(0)
  for (g in model$groups) {
    for (q in g$questions) {
      type <- as.character(q$type)
      text <- NULL
      if (type %in% c("1", "F", "H", "L", "!", "O") && length(q$answers)) {
        codes <- vapply(q$answers, function(a) as.character(a$code),
                        character(1))
        values <- vapply(q$answers, function(a) {
          v <- a$assessment_value
          if (is.null(v)) NA_character_ else as.character(v)
        }, character(1))
        num <- suppressWarnings(as.numeric(shown(values)))
        if (all(is.na(num) | num == 0)) next
        if (identical(type, "1")) {
          scale <- vapply(q$answers, function(a) as.character(a$scale_id),
                          character(1))
          lines <- vapply(unique(scale), function(s) {
            k <- scale %in% s
            n <- suppressWarnings(as.integer(s))
            sprintf(chrome$assess_scale_fmt, if (is.na(n)) 1L else n + 1L,
                    pairs(codes[k], values[k]))
          }, character(1))
          text <- paste(lines, collapse = "\n")
        } else {
          text <- pairs(codes, values)
        }
      } else if (type %in% c("M", "P") && length(q$subquestions)) {
        codes <- vapply(q$subquestions, function(s) as.character(s$code),
                        character(1))
        values <- vapply(q$subquestions, function(s) {
          v <- s$assessment_value
          if (is.null(v)) "1" else as.character(v)
        }, character(1))
        text <- pairs(codes, values)
      }
      if (is.null(text)) next
      question <- c(question, as.character(q$code))
      scores <- c(scores, text)
    }
  }
  data.frame(question = question, scores = scores, stringsAsFactors = FALSE)
}

#' The note under the heading of the section: `assess_note_on` when the
#' survey setting `assessments` is `Y`, `assess_note_off` when it is `N`,
#' `assess_note_inherit` when it is `I`, missing or anything else.
#' @keywords internal
#' @noRd
lss_assessment_note <- function(lss, theme) {
  chrome <- theme$chrome
  v <- if (!is.null(lss$surveys) && "assessments" %in% names(lss$surveys)) {
    toupper(trimws(as.character(lss$surveys$assessments[1])))
  } else {
    NA_character_
  }
  if (identical(v, "Y")) return(chrome$assess_note_on)
  if (identical(v, "N")) return(chrome$assess_note_off)
  chrome$assess_note_inherit
}

#' TRUE when the document prints the section: the survey has a rule.
#' Shared by the renderer and the table of contents.
#' @keywords internal
#' @noRd
lss_assessments_present <- function(model) {
  length(model$assessments) > 0L
}

#' Render the section "Assessments" as back matter
#'
#' Printed when the survey has at least one rule, after the quotas and
#' before the variable index, on a page of its own like the quotas: the
#' heading with its bookmark, the note (`lss_assessment_note()`), the table
#' of the rules (`lss_assessment_rule_rows()`) and, when a question has
#' scores, the table of the scores (`lss_assessment_score_rows()`). The
#' message of a rule takes one line per language that has one, opened by
#' the name of its language when the document has several. Both layouts
#' print the same section.
#'
#' @keywords internal
#' @noRd
lss_render_assessments <- function(doc, lss, model, langs, theme) {
  if (!lss_assessments_present(model)) return(doc)
  chrome <- theme$chrome
  doc <- officer::body_add_break(doc)
  doc <- lss_render_section_heading(
    doc, theme, chrome$assess_title, lss_section_bookmark("assessments")
  )
  doc <- lss_render_survey_notes(doc, lss_assessment_note(lss, theme), theme)

  cell_props <- officer::fp_text(font.family = theme$font_body,
                                 font.size = theme$size_question,
                                 color = theme$color_text)
  lang_props <- officer::fp_text(font.family = theme$font_body,
                                 font.size = theme$size_question,
                                 color = theme$color_muted, bold = TRUE)
  thin <- officer::fp_border(color = theme$color_grid, width = 0.5)
  polish <- function(ft) {
    ft <- flextable::font(ft, fontname = theme$font_body, part = "all")
    ft <- flextable::fontsize(ft, size = theme$size_question, part = "all")
    ft <- flextable::bold(ft, part = "header")
    ft <- flextable::color(ft, color = theme$color_primary, part = "header")
    ft <- flextable::bg(ft, bg = theme$color_band, part = "header")
    ft <- flextable::border_remove(ft)
    ft <- flextable::hline(ft, border = thin, part = "all")
    ft <- flextable::vline(ft, border = thin, part = "all")
    ft <- flextable::vline_left(ft, border = thin, part = "all")
    ft <- flextable::vline_right(ft, border = thin, part = "all")
    ft <- flextable::valign(ft, valign = "top", part = "body")
    ft <- flextable::valign(ft, valign = "center", part = "header")
    ft <- flextable::padding(ft, padding = 3, part = "all")
    flextable::align(ft, align = "left", part = "all")
  }

  # The rules.
  rows <- lss_assessment_rule_rows(model, theme)
  df <- data.frame(rule = rows$rule, scope = rows$scope, total = rows$total,
                   message = "", stringsAsFactors = FALSE)
  ft <- flextable::flextable(df)
  ft <- flextable::set_header_labels(
    ft, rule = chrome$assess_rule, scope = chrome$assess_scope,
    total = chrome$assess_total, message = chrome$assess_message
  )
  for (i in seq_len(nrow(rows))) {
    m <- rows$messages[[i]]
    chunks <- list()
    for (lg in names(m)) {
      if (length(chunks) > 0L) {
        chunks[[length(chunks) + 1L]] <- flextable::as_chunk(
          "\n", props = cell_props)
      }
      if (length(langs) > 1L) {
        chunks[[length(chunks) + 1L]] <- flextable::as_chunk(
          sprintf("%s  ", lss_language_label(lg)), props = lang_props)
      }
      chunks[[length(chunks) + 1L]] <- flextable::as_chunk(
        m[[lg]], props = cell_props)
    }
    if (!length(chunks)) {
      chunks <- list(flextable::as_chunk(theme$empty_marker,
                                         props = cell_props))
    }
    ft <- flextable::compose(ft, i = i, j = "message",
                             value = do.call(flextable::as_paragraph, chunks))
  }
  ft <- polish(ft)
  ft <- flextable::bold(ft, j = "rule", part = "body")
  ft <- flextable::color(ft, j = "rule", color = theme$color_primary,
                         part = "body")
  ft <- flextable::width(ft, j = "rule", width = 1.50, unit = "in")
  ft <- flextable::width(ft, j = "scope", width = 1.40, unit = "in")
  ft <- flextable::width(ft, j = "total", width = 0.90, unit = "in")
  # The message absorbs the surplus so the table spans the body width.
  ft <- flextable::width(ft, j = "message",
                         width = theme$content_width_in - 3.80, unit = "in")
  # The header is chrome. A rule's name and a group title are content, and
  # a message cell holds every language, which a column cannot declare.
  ft <- lss_proofing_mark(ft, theme, c("", "", "", ""),
                          header = rep("chrome", 4L))
  doc <- flextable::body_add_flextable(doc, ft, align = "left")

  # The scores, when a question has some.
  scores <- lss_assessment_score_rows(model, theme)
  if (nrow(scores) > 0L) {
    doc <- officer::body_add_par(doc, "", style = "Normal")
    ft <- flextable::flextable(scores)
    ft <- flextable::set_header_labels(
      ft, question = chrome$assess_question, scores = chrome$assess_scores
    )
    ft <- polish(ft)
    # Question codes are identifiers, in the monospace font as in the
    # variable index.
    ft <- flextable::font(ft, j = "question", fontname = theme$font_code,
                          part = "body")
    ft <- flextable::width(ft, j = "question", width = 1.60, unit = "in")
    ft <- flextable::width(ft, j = "scores",
                           width = theme$content_width_in - 1.60, unit = "in")
    ft <- lss_proofing_mark(ft, theme, c("code", "code"),
                            header = rep("chrome", 2L))
    doc <- flextable::body_add_flextable(doc, ft, align = "left")
  }
  doc
}
