# Item rendering for the cards template: groups, leaf items, compound items, parent stems, subquestions, shared scales, answer rows, attribute rows, item-table assembly.
#
# Extracted from R/render_lss_docx.R.

#' Render one group: a banner, optional description, then each item
#'
#' Groups become a visible section banner (bold colored paragraph, not a
#' Heading style) followed by their items. The banner has outline level 2,
#' under the level-1 section headings, so Word's navigation pane lists it.
#' Its text is `lss_group_title()`: the first name of the group among the
#' languages of the document, as the author wrote it. With more than one
#' language, a block under the banner (and under the group's condition)
#' gives the names in every language, then the description
#' (`lss_render_group_names_block()`). With one language, or without the
#' banner, the description keeps its own block of one row.
#' Every paragraph of the banner, of the lines under it and of the block of
#' the names or of the description carries `keep_with_next`, as do the
#' spacer and the bar of the first card: a page break does not separate
#' them from the first row of the item table of that card.
#' Items are not headings and have no outline level: each one starts with
#' its meta table (or with the bold "N. variable" line when
#' `show_item_heading = TRUE`). Its number, shown in the "No" column of
#' the meta table, is the question's number from `lss_item_numbers()`
#' (`"28"`, `"28.1"` for a sub-item, an en dash when the question is not
#' numbered), read from `state$numbers` and never counted here.
#'
#' @keywords internal
#' @noRd
lss_render_group <- function(doc, group, langs, theme,
                             show_help, show_attrs,
                             state,
                             show_groups = TRUE,
                             show_group_description = TRUE) {
  # The group index advances even when the banner itself is hidden: it
  # names the bookmark of each group heading, which the table of
  # contents links to by the same count.
  state$group_index <- state$group_index + 1L
  # Render as a styled paragraph (no Heading 1 style) so Word does NOT
  # add its own list number, and the heading stays typographically
  # uniform (one font face/size/colour for the whole title).
  #
  # The asymmetric padding (24 pt above, 8 pt below) signals "section
  # break" at the right strength: the air above is roughly three times
  # the air below, so the eye reads the title as bound to the questions
  # that follow it. The under-line at 1 pt gives a clean banner finish
  # without enclosing the title in a box -- thinner than the previous
  # 1.5 pt so it does not visually compete with the dark meta-table
  # header bands of the items below it.
  if (isTRUE(show_groups)) {
    # The name as the author wrote it, in the first language that has
    # one: no number is added and none is removed.
    heading_text <- lss_group_title(group, langs)
    doc <- officer::body_add_fpar(
      doc,
      officer::fpar(
        officer::ftext(
          heading_text,
          prop = officer::fp_text(
            font.family = theme$font_body, font.size = theme$size_heading1,
            bold = TRUE, color = theme$color_primary
          )
        ),
        fp_p = officer::fp_par(
          padding.top = 24, padding.bottom = 8,
          border.bottom = officer::fp_border(
            color = theme$color_primary, width = 1
          ),
          # Keep the group title with the content that follows so it is
          # never stranded alone at the foot of a page.
          keep_with_next = TRUE
        )
      )
    )
    doc <- lss_set_outline_level(doc, 2L)
    # Anchor the group heading with a bookmark so the manual TOC entries
    # can hyperlink to it.
    doc <- officer::body_bookmark(doc, lss_group_bookmark(state$group_index))
    # The group's own condition, right under the heading: the whole group
    # is shown only when it holds. Without a heading (show_groups = FALSE)
    # the Filter cell of each card still carries it.
    if (lss_has_condition(group$relevance)) {
      doc <- lss_render_group_filter(doc, group$relevance, theme,
                                     show_raw = isTRUE(state$show_raw_filter))
    }
    # The randomization group of the group, when it is shared, on the line
    # after its condition: muted italic, at the body size of the cards.
    shuffled <- lss_group_random_note(group, theme, state$random_groups$groups)
    if (!is.null(shuffled)) {
      doc <- officer::body_add_fpar(
        doc,
        officer::fpar(
          lss_proofing_run(officer::ftext(shuffled, prop = officer::fp_text(
            font.family = theme$font_body, font.size = theme$size_question,
            color = theme$color_muted, italic = TRUE
          )), theme),
          fp_p = officer::fp_par(padding.top = 0, padding.bottom = 4,
                                 keep_with_next = TRUE)
        )
      )
    }
  }
  any_desc <- any(vapply(
    group$descriptions, function(v) !is.null(v) && !is.na(v) && nzchar(trimws(v)),
    logical(1)
  ))
  show_desc <- any_desc && isTRUE(show_group_description)
  # Like the heading and the lines under it, the table of the names or of
  # the description is kept with the next block, down to the bar of the
  # first card, itself kept with its item table.
  if (isTRUE(show_groups) && length(langs) > 1L) {
    doc <- lss_render_group_names_block(doc, group, langs, theme,
                                        show_description = show_desc)
  } else if (show_desc) {
    doc <- lss_render_lang_block(doc, group$descriptions, langs, theme,
                                 size = theme$size_subq, italic = TRUE,
                                 keep_with_next = TRUE)
  }

  for (q in group$questions) {
    doc <- lss_render_question_block(
      doc, q, langs, theme,
      show_help = show_help,
      show_attrs = show_attrs,
      state = state
    )
  }
  doc
}

#' Dispatch a parent question to leaf or compound rendering
#' @keywords internal
#' @noRd
lss_render_question_block <- function(doc, q, langs, theme,
                                      show_help, show_attrs, state) {
  info <- lss_type_info(q$type)
  if (identical(q$type, "R")) {
    # Ranking: one data column per rank, named by the rank (devicerank[1]),
    # as many as the items and at most max_subquestions. One card.
    doc <- lss_render_ranking_item(
      doc, q, langs, theme,
      show_help = show_help, show_attrs = show_attrs,
      state = state
    )
  } else if (isTRUE(info$has_subquestions) && length(q$subquestions) > 0L) {
    doc <- lss_render_compound_question(
      doc, q, langs, theme,
      show_help = show_help,
      show_attrs = show_attrs,
      info = info,
      state = state
    )
  } else {
    doc <- lss_render_leaf_item(
      doc, q, langs, theme,
      show_help = show_help,
      show_attrs = show_attrs,
      item_code = q$code,
      texts_by_lang = lapply(langs, function(lg) q$texts[[lg]]$question),
      help_by_lang = lapply(langs, function(lg) q$texts[[lg]]$help),
      state = state
    )
  }
  # When the question's `other` flag is set, LimeSurvey adds a free-text
  # input as a sibling response variable named `parent_other`. We
  # document it as an item in its own right so the reader sees the
  # variable and the customized prompt.
  if (identical(q$other, "Y")) {
    doc <- lss_render_other_item(
      doc, q, langs, theme,
      state = state
    )
  }
  # List-with-comment (type O) adds a free-text comment column.
  if (identical(q$type, "O")) {
    doc <- lss_render_comment_item(
      doc, q, langs, theme,
      state = state
    )
  }
  # File upload adds the column of the number of files uploaded, a card
  # built like the one of the comment.
  file_count <- lss_file_count_variable(q, theme$variable_names)
  if (!is.null(file_count)) {
    doc <- lss_render_comment_item(
      doc, q, langs, theme,
      state = state,
      variable = file_count, type = "N",
      type_label = theme$chrome$type_number,
      label = theme$chrome$item_value,
      value = theme$chrome$value_file_count
    )
  }
  doc
}

#' Render a compound question (a parent with subquestions)
#'
#' Variable-centric rendering: each subquestion becomes its own
#' self-contained block (meta table + item table), with the parent stem
#' shown as the "Question" row, the subquestion label as a "Subquestion"
#' row, and the answer modalities (when any) repeated underneath. The
#' parent code itself is not surfaced as a meta entry because LimeSurvey
#' does not create a data variable named after the parent of an array,
#' multiple-choice, or multi-numerical question -- only the
#' `parent_subqcode` columns exist in the export. Repeating the stem and
#' the scale per subquestion is intentionally redundant: every variable
#' the reviewer can encounter in the dataset has all of its context in a
#' single block.
#'
#' @keywords internal
#' @noRd
lss_render_compound_question <- function(doc, q, langs, theme,
                                         show_help, show_attrs,
                                         info, state) {
  # Multiple-choice questions (types M / P) are question-centric: the
  # stem appears once and every option is a row carrying its own Yes/No
  # variable code. Arrays, multiple-numeric and multiple-short-text keep
  # the variable-centric per-subquestion blocks (each subquestion is a
  # genuinely distinct input, not one option of a shared battery).
  if (identical(info$family, "multiple")) {
    return(lss_render_multiple_choice(
      doc, q, langs, theme,
      show_help = show_help,
      show_attrs = show_attrs,
      state = state
    ))
  }
  # Dual-scale arrays (type 1): each subquestion yields TWO data columns,
  # one per scale, and each column is a single-choice variable in its own
  # right. We therefore render one self-contained block per
  # (subquestion x scale), exactly like a plain array decomposes into one
  # single-choice block per subquestion -- with a "Scale" row naming the
  # scale (the dualscale header) and the real per-scale variable name
  # (`<q>_<subq>_<1|2>`, the 1-based scale index LimeSurvey uses in its
  # data export, e.g. `trustinstitutions[PARL][1]`). The dual-scale
  # grouping is a presentation detail with no methodological weight, so we
  # do not preserve it specially.
  dual_scale <- isTRUE(info$has_scales) &&
    !is.null(q$scales) && length(q$scales) > 1L
  # Two-dimensional arrays (array numbers ":", array texts ";", array by
  # column "H"): subquestions live on two axes -- rows on scale 0, columns
  # on scale 1 -- so each data column is the (row x column) cross product,
  # e.g. `adaptability[NEW_NOW]`. Render one block per cell, with the row
  # label on the "Subquestion" line and the column label on a "Column"
  # line.
  sq_scale <- function(s) {
    if (is.null(s$scale_id) || is.na(s$scale_id)) "0" else as.character(s$scale_id)
  }
  two_d <- !dual_scale &&
    length(unique(vapply(q$subquestions, sq_scale, character(1)))) > 1L
  # `k` is the rank of each block among the question's sub-items, in
  # rendering order; the block is numbered `<question>.<k>`.
  k <- 0L
  if (two_d) {
    rows_sq <- Filter(function(s) sq_scale(s) == "0", q$subquestions)
    cols_sq <- Filter(function(s) sq_scale(s) != "0", q$subquestions)
    for (rsq in rows_sq) {
      for (csq in cols_sq) {
        k <- k + 1L
        item_code <- lss_variable_name(
          q$code, paste0(rsq$code, "_", csq$code),
          style = theme$variable_names
        )
        doc <- lss_render_subq_item(
          doc, q, rsq, langs, theme,
          item_code = item_code,
          show_help = show_help,
          show_attrs = show_attrs,
          state = state,
          column = csq,
          k = k
        )
      }
    }
    return(doc)
  }
  for (sq in q$subquestions) {
    if (dual_scale) {
      for (si in seq_along(q$scales)) {
        k <- k + 1L
        item_code <- lss_variable_name(q$code, sq$code, si,
                                       theme$variable_names)
        doc <- lss_render_subq_item(
          doc, q, sq, langs, theme,
          item_code = item_code,
          show_help = show_help,
          show_attrs = show_attrs,
          state = state,
          scale = list(
            answers = q$scales[[si]],
            header = lss_dualscale_header(q, si, langs),
            index = si
          ),
          k = k
        )
      }
    } else {
      k <- k + 1L
      doc <- lss_render_subq_item(
        doc, q, sq, langs, theme,
        item_code = lss_variable_name(q$code, sq$code,
                                      style = theme$variable_names),
        show_help = show_help,
        show_attrs = show_attrs,
        state = state,
        k = k
      )
    }
  }
  doc
}

#' Render a ranking question (R) as one grouped card
#'
#' A ranking has one data column per rank, `parent[1]`, `parent[2]` and so
#' on, as many as its items (its subquestions) and at most
#' `max_subquestions` (`lss_ranking_positions()`). Rendered like multiple
#' choice: the variable family `parent[*]` in the meta band, a "Positions"
#' section listing each rank column (its rank, the suffix of its name), and
#' a "Value" section listing the items (the codes a rank column can hold),
#' then, when an item has a condition of its own, the note row of
#' `lss_option_filter_row()`. Every rank column is registered in the
#' variable index.
#'
#' @keywords internal
#' @noRd
lss_render_ranking_item <- function(doc, q, langs, theme,
                                    show_help, show_attrs, state) {
  chrome <- theme$chrome
  item_no <- lss_item_label(state$numbers, q$qid)
  n <- lss_ranking_positions(q)
  for (i in seq_len(n)) {
    state$index_entries[[length(state$index_entries) + 1L]] <- list(
      code = lss_variable_name(q$code, i, style = theme$variable_names),
      no = item_no
    )
  }
  doc <- lss_render_item_spacer(doc, theme)
  if (isTRUE(state$show_item_heading)) {
    heading_text <- lss_item_heading_text(item_no, q$code)
    heading_prop <- officer::fp_text(
      font.family = theme$font_body, font.size = theme$size_heading2,
      bold = TRUE, color = theme$color_text
    )
    doc <- officer::body_add_fpar(
      doc,
      officer::fpar(
        officer::ftext(heading_text, prop = heading_prop),
        fp_p = officer::fp_par(padding.top = 8, padding.bottom = 2,
                               keep_with_next = TRUE)
      )
    )
  }
  doc <- lss_render_question_meta_table(
    doc, theme,
    item_no = item_no,
    variable = lss_variable_name(q$code, "*", style = theme$variable_names),
    type = q$type, type_label = lss_localized_type_label(q, theme),
    mandatory = q$mandatory, relevance = q$relevance,
    show_raw_filter = isTRUE(state$show_raw_filter),
    hidden = lss_question_hidden(q$attributes),
    encrypted = lss_question_encrypted(q$encrypted),
    group_relevance = q$group_relevance,
    array_filter = lss_array_filter_sources(q)
  )
  doc <- lss_render_intra_item_gap(doc, theme)

  parent_text <- lapply(langs, function(lg) q$texts[[lg]]$question)
  parent_help <- lapply(langs, function(lg) q$texts[[lg]]$help)
  blank <- stats::setNames(as.list(rep("", length(langs))), langs)
  rows <- list()
  rows[[length(rows) + 1L]] <- list(
    label = chrome$item_question,
    texts = stats::setNames(parent_text, langs),
    size = theme$size_question
  )
  if (isTRUE(show_help) && lss_any_present(parent_help)) {
    rows[[length(rows) + 1L]] <- list(
      label = chrome$item_help,
      texts = stats::setNames(parent_help, langs),
      size = theme$size_help, color = theme$color_muted, italic = TRUE
    )
  }
  rows <- c(rows, lss_attr_rows(q, langs, theme, show_attrs))
  # The randomization group of the question, when it is shared: one
  # "Order" row before the rows of the answers.
  grow <- lss_random_group_row(q, langs, theme, state)
  if (!is.null(grow)) rows[[length(rows) + 1L]] <- grow
  # Positions section: one row per rank column. The rank is the suffix
  # that fills the `[*]` family in the meta band, and the chrome
  # annotation across the language columns.
  rows[[length(rows) + 1L]] <- list(
    label = sprintf("%s (%d)", chrome$item_positions, n),
    texts = blank, size = theme$size_meta, section_header = TRUE
  )
  for (i in seq_len(n)) {
    rows[[length(rows) + 1L]] <- list(
      label = as.character(i),
      texts = stats::setNames(
        rep(list(sprintf(chrome$item_rank_fmt, i)), length(langs)), langs
      ),
      size = theme$size_answer, code_row = TRUE, span_note = TRUE
    )
  }
  # Value section: the items -- the codes a rank column can hold. A
  # non-default presentation order of the items is noted on the section
  # header.
  vrows <- list(list(
    label = chrome$item_value, texts = blank,
    size = theme$size_meta, section_header = TRUE
  ))
  for (a in lss_ranking_items(q, langs)) {
    vrows[[length(vrows) + 1L]] <- list(
      label = a$code,
      texts = stats::setNames(lapply(langs, function(lg) a$labels[[lg]]), langs),
      size = theme$size_answer, value_row = TRUE
    )
  }
  vrows <- lss_apply_order_note(vrows, lss_order_note(q, theme), langs,
                                theme)
  rows <- c(rows, vrows)
  # Items offered only under a condition of their own: one note row after
  # the items, one line per conditional item, as for the options of a
  # multiple choice.
  frow <- lss_option_filter_row(q$subquestions, langs, theme,
                                show_raw = isTRUE(state$show_raw_filter))
  if (!is.null(frow)) rows[[length(rows) + 1L]] <- frow
  lss_render_item_table(doc, theme, langs, rows)
}

#' Render a multiple-choice question (M / P) as one grouped card
#'
#' Question-centric layout: a single meta band (with the variable family
#' shown as `parent_*`), the stem once, then an `Options` section listing
#' every response option as a row -- its full LimeSurvey variable code
#' (`parent_subqcode`) in monospace next to the option label per language
#' -- and a single localized coding line (Y = selected, blank = not).
#' Every individual option variable is still registered in the variable
#' index, so a reviewer looking up `parent_subqcode` is routed back to
#' this question. The parent code itself is never a data column, hence the
#' `parent_*` family notation rather than a bare parent code.
#'
#' @keywords internal
#' @noRd
lss_render_multiple_choice <- function(doc, q, langs, theme,
                                       show_help, show_attrs, state) {
  # One card for the whole question, so it carries the question's own
  # number; every option variable points to it in the index.
  item_no <- lss_item_label(state$numbers, q$qid)
  # Register every option variable in the index (lookup preserved); with
  # comments (type P), the comment variable of each option and of "Other"
  # too, at the same number; for a type M with "Other", the box of
  # "Other" after the options.
  comments <- identical(q$type, "P")
  for (sq in q$subquestions) {
    state$index_entries[[length(state$index_entries) + 1L]] <- list(
      code = lss_variable_name(q$code, sq$code, style = theme$variable_names),
      no = item_no
    )
    if (comments) {
      state$index_entries[[length(state$index_entries) + 1L]] <- list(
        code = lss_comment_variable(q, sq$code, theme$variable_names),
        no = item_no
      )
    }
  }
  checked <- lss_other_checked_variable(q, theme$variable_names)
  if (!is.null(checked)) {
    state$index_entries[[length(state$index_entries) + 1L]] <- list(
      code = checked, no = item_no
    )
  }
  if (comments && identical(q$other, "Y")) {
    state$index_entries[[length(state$index_entries) + 1L]] <- list(
      code = lss_comment_variable(q, "other", theme$variable_names),
      no = item_no
    )
  }

  doc <- lss_render_item_spacer(doc, theme)
  if (isTRUE(state$show_item_heading)) {
    heading_text <- lss_item_heading_text(item_no, q$code)
    heading_prop <- officer::fp_text(
      font.family = theme$font_body, font.size = theme$size_heading2,
      bold = TRUE, color = theme$color_text
    )
    doc <- officer::body_add_fpar(
      doc,
      officer::fpar(
        officer::ftext(heading_text, prop = heading_prop),
        fp_p = officer::fp_par(padding.top = 8, padding.bottom = 2,
                               keep_with_next = TRUE)
      )
    )
  }

  # Meta band: the variable FAMILY (parent_*), not a single column -- the
  # type / mandatory / filter are all question-level and shared by every
  # option.
  doc <- lss_render_question_meta_table(
    doc, theme,
    item_no = item_no,
    variable = lss_variable_name(q$code, "*", style = theme$variable_names),
    type = q$type, type_label = lss_localized_type_label(q, theme),
    mandatory = q$mandatory, relevance = q$relevance,
    show_raw_filter = isTRUE(state$show_raw_filter),
    hidden = lss_question_hidden(q$attributes),
    encrypted = lss_question_encrypted(q$encrypted),
    group_relevance = q$group_relevance,
    array_filter = lss_array_filter_sources(q)
  )
  doc <- lss_render_intra_item_gap(doc, theme)

  parent_text <- lapply(langs, function(lg) q$texts[[lg]]$question)
  parent_help <- lapply(langs, function(lg) q$texts[[lg]]$help)

  rows <- list()
  rows[[length(rows) + 1L]] <- list(
    label = theme$chrome$item_question,
    texts = stats::setNames(parent_text, langs),
    size = theme$size_question
  )
  if (isTRUE(show_help) && lss_any_present(parent_help)) {
    rows[[length(rows) + 1L]] <- list(
      label = theme$chrome$item_help,
      texts = stats::setNames(parent_help, langs),
      size = theme$size_help,
      color = theme$color_muted,
      italic = TRUE
    )
  }
  # Parent-level attributes (prefix, suffix, validation, ...).
  rows <- c(rows, lss_attr_rows(q, langs, theme, show_attrs))
  # The options checked by default: one row for all of them.
  drow <- lss_default_row(q, langs, theme, state$model$base_language)
  if (!is.null(drow)) rows[[length(rows) + 1L]] <- drow
  # The randomization group of the question, when it is shared: one
  # "Order" row before the rows of the answers.
  grow <- lss_random_group_row(q, langs, theme, state)
  if (!is.null(grow)) rows[[length(rows) + 1L]] <- grow
  # Options section header, with the option count. A non-default
  # presentation order of the options (lss_order_note()) is noted in the
  # language-column area of this header.
  opt_note <- lss_order_note(q, theme)
  rows[[length(rows) + 1L]] <- list(
    label = sprintf("%s (%d)", theme$chrome$item_options,
                    length(q$subquestions)),
    texts = if (is.null(opt_note)) {
      stats::setNames(as.list(rep("", length(langs))), langs)
    } else {
      stats::setNames(rep(list(opt_note), length(langs)), langs)
    },
    size = theme$size_meta,
    section_header = TRUE,
    section_with_text = !is.null(opt_note),
    span_note = !is.null(opt_note),
    color = if (!is.null(opt_note)) theme$color_muted else NULL,
    italic = !is.null(opt_note)
  )
  # One row per option: the option suffix only (the LimeSurvey
  # subquestion code) in monospace, next to the option label per
  # language. The shared prefix is announced once in the meta band as
  # `<parent>_*`, so the full column name is fully determined on the
  # card (`<parent>_*` + suffix) without repeating the long prefix on
  # every row, which would wrap the narrow label column. The complete
  # names `<parent>_<suffix>` are also listed verbatim in the variable
  # index for direct lookup.
  for (sq in q$subquestions) {
    rows[[length(rows) + 1L]] <- list(
      label = sq$code,
      texts = stats::setNames(
        lapply(langs, function(lg) sq$texts[[lg]]$question), langs
      ),
      size = theme$size_answer,
      code_row = TRUE
    )
  }
  # The box of "Other" of a type M: one more option after those of the
  # survey (the count of the header stays theirs), the suffix of its name
  # as the label and, in each language column, the built-in label in the
  # language of that column.
  if (!is.null(checked)) {
    rows[[length(rows) + 1L]] <- list(
      label = "otherchecked",
      texts = lss_other_checked_labels(langs, theme$chrome),
      size = theme$size_answer,
      code_row = TRUE
    )
  }
  # Options shown only under a condition of their own: one note row, in
  # the look of the "Exclusive" row, one line per conditional option.
  frow <- lss_option_filter_row(q$subquestions, langs, theme,
                                show_raw = isTRUE(state$show_raw_filter))
  if (!is.null(frow)) rows[[length(rows) + 1L]] <- frow
  # Exclusive option(s): an option named in `exclude_all_others`
  # (e.g. "None of the above") clears every other selection when
  # checked. One row names them (lss_exclusive_options_text(), the
  # sentence the table prints too).
  excl_text <- lss_exclusive_options_text(q, theme$chrome)
  if (!is.null(excl_text)) {
    rows[[length(rows) + 1L]] <- list(
      label = theme$chrome$item_exclusive,
      texts = stats::setNames(rep(list(excl_text), length(langs)), langs),
      size = theme$size_meta,
      color = theme$color_muted,
      italic = TRUE,
      span_note = TRUE
    )
  }
  # Coding descriptor as the same "Value" band row every other variable
  # type uses (lss_value_implicit_row), so the multiple-choice card is
  # consistent with single-choice, Yes/No, numeric, etc. -- one "Value"
  # row carrying the localized "Y = selected, blank = not selected"
  # (for type P, followed by the pattern of the names of the comment
  # variables).
  vrow <- lss_value_implicit_row(q, langs, theme)
  if (!is.null(vrow)) rows[[length(rows) + 1L]] <- vrow

  lss_render_item_table(doc, theme, langs, rows)
}

#' Render the LimeSurvey "Other:" text input as a standalone item
#'
#' When a question has `other = "Y"`, LimeSurvey generates an
#' additional response variable named `<parent>_other` that holds the
#' free text the respondent typed in the "Other:" field. The prompt
#' shown next to that input can be customized via the
#' `other_replace_text` attribute (per language); without it, each
#' language column prints the default prompt of LimeSurvey in its own
#' language (`lss_other_prompt()`). We surface this as
#' its own card so the reader sees the variable code in the index and
#' meta table, alongside any other items. The field belongs to its
#' question, so the card carries the question's own number; the variable
#' name tells it apart from the main card.
#'
#' @keywords internal
#' @noRd
lss_render_other_item <- function(doc, q, langs, theme, state) {
  item_no <- lss_item_label(state$numbers, q$qid)
  item_code <- lss_other_variable(q, theme$variable_names)
  state$index_entries[[length(state$index_entries) + 1L]] <- list(
    code = item_code, no = item_no
  )
  doc <- lss_render_item_spacer(doc, theme)

  # The prompt of the "Other:" field in each language: the customized
  # one, else the default prompt of LimeSurvey in that language.
  texts_by_lang <- stats::setNames(
    lapply(langs, function(lg) lss_other_prompt(q, lg, theme$chrome)), langs
  )

  if (isTRUE(state$show_item_heading)) {
    heading_text <- lss_item_heading_text(item_no, item_code)
    heading_prop <- officer::fp_text(
      font.family = theme$font_body, font.size = theme$size_heading2,
      bold = TRUE, color = theme$color_text
    )
    doc <- officer::body_add_fpar(
      doc,
      officer::fpar(
        officer::ftext(heading_text, prop = heading_prop),
        fp_p = officer::fp_par(padding.top = 8, padding.bottom = 2,
                               keep_with_next = TRUE)
      )
    )
  }

  doc <- lss_render_question_meta_table(
    doc, theme,
    item_no = item_no,
    variable = item_code,
    type = "T", type_label = theme$chrome$type_text_other,
    mandatory = "N",
    relevance = q$relevance,
    show_raw_filter = isTRUE(state$show_raw_filter),
    hidden = lss_question_hidden(q$attributes),
    encrypted = lss_question_encrypted(q$encrypted),
    group_relevance = q$group_relevance,
    array_filter = lss_array_filter_sources(q)
  )
  doc <- lss_render_intra_item_gap(doc, theme)
  rows <- list(list(
    label = theme$chrome$item_question,
    texts = texts_by_lang,
    size = theme$size_question
  ))
  # The default text of the "Other:" field of a list.
  drow <- lss_default_row(q, langs, theme, state$model$base_language,
                          other = TRUE)
  if (!is.null(drow)) rows[[length(rows) + 1L]] <- drow
  # The "Other:" field is a single-line free-text input, so document its
  # response shape in the Value section like any other free-text item.
  rows[[length(rows) + 1L]] <- list(
    label = theme$chrome$item_value,
    texts = stats::setNames(
      rep(list(theme$chrome$value_free_text_short), length(langs)), langs
    ),
    size = theme$size_answer,
    section_header = TRUE,
    section_with_text = TRUE,
    span_note = TRUE
  )
  lss_render_item_table(doc, theme, langs, rows)
}

#' Render the free-text comment of a "list with comment" question (type O)
#'
#' A list-with-comment question yields a second data column holding the
#' respondent's free-text comment, `<parent>[comment]`
#' (`lss_comment_variable()`). We surface it as its own card so the reader
#' sees the variable in the index and meta table alongside the list. Like
#' the "Other" field, it carries the question's own number.
#'
#' The card of the number of files of a file upload is built the same way:
#' it passes its `variable`, its `type` and `type_label`, and the `label`
#' and `value` of the row under the Question row (a Value row with
#' `value_file_count`). The defaults give the card of the comment.
#'
#' @keywords internal
#' @noRd
lss_render_comment_item <- function(doc, q, langs, theme, state,
                                    variable = lss_comment_variable(
                                      q, style = theme$variable_names
                                    ),
                                    type = "S",
                                    type_label = theme$chrome$type_text_short,
                                    label = theme$chrome$item_comment,
                                    value = theme$chrome$value_free_text_short) {
  item_no <- lss_item_label(state$numbers, q$qid)
  item_code <- variable
  state$index_entries[[length(state$index_entries) + 1L]] <- list(
    code = item_code, no = item_no
  )
  doc <- lss_render_item_spacer(doc, theme)
  if (isTRUE(state$show_item_heading)) {
    heading_text <- lss_item_heading_text(item_no, item_code)
    heading_prop <- officer::fp_text(
      font.family = theme$font_body, font.size = theme$size_heading2,
      bold = TRUE, color = theme$color_text
    )
    doc <- officer::body_add_fpar(
      doc,
      officer::fpar(
        officer::ftext(heading_text, prop = heading_prop),
        fp_p = officer::fp_par(padding.top = 8, padding.bottom = 2,
                               keep_with_next = TRUE)
      )
    )
  }
  doc <- lss_render_question_meta_table(
    doc, theme,
    item_no = item_no,
    variable = item_code,
    type = type, type_label = type_label,
    mandatory = "N",
    relevance = q$relevance,
    show_raw_filter = isTRUE(state$show_raw_filter),
    hidden = lss_question_hidden(q$attributes),
    encrypted = lss_question_encrypted(q$encrypted),
    group_relevance = q$group_relevance,
    array_filter = lss_array_filter_sources(q)
  )
  doc <- lss_render_intra_item_gap(doc, theme)
  stem <- lapply(langs, function(lg) q$texts[[lg]]$question)
  rows <- list(
    list(label = theme$chrome$item_question,
         texts = stats::setNames(stem, langs),
         size = theme$size_question),
    # A "Comment" line names what this free-text column records and
    # documents its response shape (single-line free text); the file count
    # has a Value line.
    list(label = label,
         texts = stats::setNames(
           rep(list(value), length(langs)), langs
         ),
         size = theme$size_answer, section_header = TRUE,
         section_with_text = TRUE, span_note = TRUE)
  )
  lss_render_item_table(doc, theme, langs, rows)
}

#' Render a subquestion as a fully self-contained sub-item
#'
#' Each subquestion of a compound question (array, multiple short text,
#' multiple numerical, dual-scale array) is rendered as its own block
#' with the same shape as a leaf item:
#'
#' - meta table keyed by `parent_subqcode` (the actual data variable),
#' - item table whose first row ("Question") is the parent stem,
#'   second row ("Subquestion") is the subquestion label, optional
#'   "Help" row from the parent, then any subquestion-level attributes,
#'   then -- for types that carry an enumerated scale -- the parent's
#'   answer modalities repeated as a "Value" section + value rows.
#'
#' `k` is the block's rank among the question's sub-items, in rendering
#' order: the block is numbered `<question>.<k>` (see `lss_item_label()`).
#'
#' @keywords internal
#' @noRd
lss_render_subq_item <- function(doc, q, sq, langs, theme,
                                 item_code, show_help, show_attrs,
                                 state, scale = NULL,
                                 column = NULL, k = NULL) {
  item_no <- lss_item_label(state$numbers, q$qid, k)
  state$index_entries[[length(state$index_entries) + 1L]] <- list(
    code = item_code, no = item_no
  )
  doc <- lss_render_item_spacer(doc, theme)
  if (isTRUE(state$show_item_heading)) {
    heading_text <- lss_item_heading_text(item_no, item_code)
    heading_prop <- officer::fp_text(
      font.family = theme$font_body, font.size = theme$size_heading2,
      bold = TRUE, color = theme$color_text
    )
    doc <- officer::body_add_fpar(
      doc,
      officer::fpar(
        officer::ftext(heading_text, prop = heading_prop),
        fp_p = officer::fp_par(padding.top = 8, padding.bottom = 2,
                               keep_with_next = TRUE)
      )
    )
  }
  doc <- lss_render_question_meta_table(
    doc, theme,
    item_no = item_no,
    variable = item_code,
    type = q$type, type_label = lss_localized_type_label(q, theme),
    mandatory = q$mandatory, relevance = q$relevance,
    show_raw_filter = isTRUE(state$show_raw_filter),
    hidden = lss_question_hidden(q$attributes),
    encrypted = lss_question_encrypted(q$encrypted),
    group_relevance = q$group_relevance,
    array_filter = lss_array_filter_sources(q),
    # The card stands for one subquestion (one cell of a two-dimensional
    # array: its row and its column), whose own condition joins the
    # question's.
    subq_relevance = c(sq$relevance, column$relevance)
  )
  doc <- lss_render_intra_item_gap(doc, theme)

  parent_text <- lapply(langs, function(lg) q$texts[[lg]]$question)
  parent_help <- lapply(langs, function(lg) q$texts[[lg]]$help)
  subq_text  <- stats::setNames(
    lapply(langs, function(lg) sq$texts[[lg]]$question), langs
  )

  rows <- list()
  rows[[length(rows) + 1L]] <- list(
    label = theme$chrome$item_question,
    texts = stats::setNames(parent_text, langs),
    size = theme$size_question
  )
  # The "Subquestion" line carries the row item, with the second-axis
  # facet appended in parentheses when present: the dual-scale header
  # ("Parliament (Trust)") or the 2-D array column ("Trying new things
  # (Today)"). One self-contained, jargon-free item label for both, with no
  # empty parentheses when the facet has no label in a given language.
  subq_merged <- lapply(langs, function(lg) {
    s <- subq_text[[lg]]
    f <- lss_subq_facet(scale, column, lg, theme)
    s_ok <- !is.null(s) && !is.na(s) && nzchar(trimws(s))
    if (!is.null(f)) {
      if (s_ok) paste0(s, " (", f, ")") else f
    } else {
      s
    }
  })
  if (lss_any_present(subq_merged)) {
    rows[[length(rows) + 1L]] <- list(
      label = theme$chrome$item_subquestion,
      texts = stats::setNames(subq_merged, langs),
      size = theme$size_subq
    )
  }
  if (isTRUE(show_help) && lss_any_present(parent_help)) {
    rows[[length(rows) + 1L]] <- list(
      label = theme$chrome$item_help,
      texts = stats::setNames(parent_help, langs),
      size = theme$size_help,
      color = theme$color_muted,
      italic = TRUE
    )
  }
  # Subquestion-level attributes first, then parent-level (prefix,
  # suffix, validation, ...). `exclude_all_others*` are deliberately
  # filtered out of these generic loops: their meaning is "this single
  # subquestion is the exclusive one" and surfacing them on every
  # subquestion would lie about the rule. We emit one targeted row via
  # `lss_exclusive_row()` instead, only when THIS subquestion is the
  # named exclusive entry.
  rows <- c(rows, lss_attr_rows(sq, langs, theme, show_attrs))
  rows <- c(rows, lss_attr_rows(q, langs, theme, show_attrs))
  exclusive <- lss_exclusive_row(q, sq, langs, theme)
  if (!is.null(exclusive)) rows[[length(rows) + 1L]] <- exclusive
  # The default value of the subquestion.
  drow <- lss_default_row(q, langs, theme, state$model$base_language, sq = sq)
  if (!is.null(drow)) rows[[length(rows) + 1L]] <- drow
  # The randomization group of the question, when it is shared: one
  # "Order" row before the rows of the answers.
  grow <- lss_random_group_row(q, langs, theme, state)
  if (!is.null(grow)) rows[[length(rows) + 1L]] <- grow
  # Value section. For a dual-scale block this is THIS scale's answers
  # only (the block is a single-choice variable). Otherwise: enumerated
  # codes (F, 1) or a single implicit-format row describing the response
  # shape (M/P "Y selected", K "Numeric", ...).
  vrows <- list()
  if (!is.null(scale)) {
    vrows <- lss_value_section_rows(scale$answers, langs, theme)
  } else if (length(q$answers) > 0L) {
    vrows <- lss_answer_rows(q, langs, theme)
  } else {
    pre <- lss_predefined_value_rows(q, langs, theme)
    if (!is.null(pre)) {
      vrows <- pre
    } else {
      vrow <- lss_value_implicit_row(q, langs, theme)
      if (!is.null(vrow)) vrows <- list(vrow)
    }
  }
  # The order of the subquestions of the question, on the Value header of
  # each of its cards, as on the card of a leaf question.
  vrows <- lss_apply_order_note(vrows, lss_order_note(q, theme), langs,
                                theme)
  rows <- c(rows, vrows)
  doc <- lss_render_item_table(doc, theme, langs, rows)
  doc
}

#' Render a leaf question (no subquestions) as one card
#'
#' The card carries the question's number, or an en dash for a text
#' display, an equation or a hidden question (see `lss_item_numbers()`).
#'
#' @keywords internal
#' @noRd
lss_render_leaf_item <- function(doc, q, langs, theme,
                                 show_help, show_attrs,
                                 item_code,
                                 texts_by_lang, help_by_lang, state) {
  item_no <- lss_item_label(state$numbers, q$qid)
  state$index_entries[[length(state$index_entries) + 1L]] <- list(
    code = item_code, no = item_no
  )
  doc <- lss_render_item_spacer(doc, theme)
  if (isTRUE(state$show_item_heading)) {
    heading_text <- lss_item_heading_text(item_no, item_code)
    heading_prop <- officer::fp_text(
      font.family = theme$font_body, font.size = theme$size_heading2,
      bold = TRUE, color = theme$color_text
    )
    doc <- officer::body_add_fpar(
      doc,
      officer::fpar(
        officer::ftext(heading_text, prop = heading_prop),
        fp_p = officer::fp_par(padding.top = 8, padding.bottom = 2,
                               keep_with_next = TRUE)
      )
    )
  }

  # Structured meta table: No | Variable | Type | Mandatory | Filter
  doc <- lss_render_question_meta_table(
    doc, theme,
    item_no = item_no,
    variable = q$code,
    type = q$type, type_label = lss_localized_type_label(q, theme),
    mandatory = q$mandatory, relevance = q$relevance,
    show_raw_filter = isTRUE(state$show_raw_filter),
    hidden = lss_question_hidden(q$attributes),
    encrypted = lss_question_encrypted(q$encrypted),
    group_relevance = q$group_relevance,
    array_filter = lss_array_filter_sources(q)
  )
  doc <- lss_render_intra_item_gap(doc, theme)

  # Build the unified item table: Question, optional Help, then one
  # row per answer option (for has_answers leaf types like L, !, O).
  rows <- list()
  rows[[length(rows) + 1L]] <- list(
    label = theme$chrome$item_question,
    texts = stats::setNames(texts_by_lang, langs),
    size = theme$size_question
  )
  if (isTRUE(show_help) && lss_any_present(help_by_lang)) {
    rows[[length(rows) + 1L]] <- list(
      label = theme$chrome$item_help,
      texts = stats::setNames(help_by_lang, langs),
      size = theme$size_help,
      color = theme$color_muted,
      italic = TRUE
    )
  }
  # Question attributes (prefix, suffix, validation, ...) as italic rows
  # inside the item table itself, between Help and the Value section.
  rows <- c(rows, lss_attr_rows(q, langs, theme, show_attrs))
  # The default value of the question.
  drow <- lss_default_row(q, langs, theme, state$model$base_language)
  if (!is.null(drow)) rows[[length(rows) + 1L]] <- drow
  # The randomization group of the question, when it is shared: one
  # "Order" row before the rows of the answers.
  grow <- lss_random_group_row(q, langs, theme, state)
  if (!is.null(grow)) rows[[length(rows) + 1L]] <- grow
  # Value section: enumerated codes (L, !, F, 1) when q$answers is
  # populated; otherwise a single implicit-format row describing the
  # response shape (Y "Y = Yes, N = No", N "Numeric input", T "Free
  # text", ...). Skips entirely for X (boilerplate).
  if (length(q$answers) > 0L) {
    vrows <- lss_answer_rows(q, langs, theme)
  } else {
    pre <- lss_predefined_value_rows(q, langs, theme)
    if (!is.null(pre)) {
      vrows <- pre
    } else {
      vrow <- lss_value_implicit_row(q, langs, theme)
      vrows <- if (!is.null(vrow)) list(vrow) else list()
    }
  }
  # Note a non-default answer order (lss_order_note()) on the Value
  # header.
  vrows <- lss_apply_order_note(vrows, lss_order_note(q, theme), langs,
                                theme)
  rows <- c(rows, vrows)
  doc <- lss_render_item_table(doc, theme, langs, rows)
  doc
}

#' Per-language header text for one scale of a dual-scale array (type 1)
#'
#' Reads `dualscale_headerA` (scale 1) or `dualscale_headerB` (scale 2)
#' from the question attributes and returns a list named by language, or
#' `NULL` when the question defines no header for that scale.
#'
#' @keywords internal
#' @noRd
lss_dualscale_header <- function(q, scale_idx, langs) {
  if (is.null(q$attributes) || nrow(q$attributes) == 0L) return(NULL)
  attr_name <- if (scale_idx == 1L) "dualscale_headerA" else "dualscale_headerB"
  rows <- q$attributes[q$attributes$attribute == attr_name, , drop = FALSE]
  if (nrow(rows) == 0L) return(NULL)
  pick <- function(lg) {
    v <- rows$value[rows$language == lg]
    if (length(v) && !is.na(v[1]) && nzchar(trimws(v[1]))) return(v[1])
    ev <- rows$value[is.na(rows$language) | !nzchar(rows$language)]
    if (length(ev) && !is.na(ev[1]) && nzchar(trimws(ev[1]))) ev[1] else NA_character_
  }
  vals <- stats::setNames(lapply(langs, pick), langs)
  if (all(vapply(vals, function(v) is.na(v) || !nzchar(trimws(v)), logical(1)))) {
    return(NULL)
  }
  vals
}

#' Second-axis facet label for a subquestion block, in one language
#'
#' The facet appended in parentheses to the "Subquestion" line: for a
#' dual-scale array, the translated `dualscale_header` (e.g. "Trust"), or a
#' "Scale N" fallback when the author left it blank; for a 2-D array, the
#' column subquestion label (e.g. "Today"). Returns `NULL` when there is no
#' facet for this language, so the caller can omit the parentheses.
#'
#' @keywords internal
#' @noRd
lss_subq_facet <- function(scale, column, lg, theme) {
  if (!is.null(scale)) {
    h <- if (!is.null(scale$header)) scale$header[[lg]] else NULL
    if (!is.null(h) && !is.na(h) && nzchar(trimws(h))) return(h)
    return(sprintf("%s %d", theme$chrome$item_scale, scale$index))
  }
  if (!is.null(column)) {
    v <- column$texts[[lg]]$question
    if (!is.null(v) && !is.na(v) && nzchar(trimws(v))) return(v)
  }
  NULL
}

#' "Value" section header plus one row per answer for a plain answer list
#'
#' The single-scale core of `lss_answer_rows()`: a "Value" section header
#' followed by one row per code (code on the left, label per language on
#' the right). Used directly for one scale of a dual-scale array, where
#' each scale is rendered as its own single-choice block.
#'
#' @keywords internal
#' @noRd
lss_value_section_rows <- function(answers, langs, theme) {
  out <- list(list(
    label = theme$chrome$item_value,
    texts = stats::setNames(as.list(rep("", length(langs))), langs),
    size = theme$size_meta, section_header = TRUE
  ))
  for (a in answers) {
    out[[length(out) + 1L]] <- list(
      label = a$code,
      texts = stats::setNames(lapply(langs, function(lg) a$labels[[lg]]), langs),
      size = theme$size_answer, value_row = TRUE
    )
  }
  out
}

#' Build the rows that document the answer scale of a (sub)question
#'
#' Emits a "Value" section header followed by one row per answer option,
#' code on the left, label per language on the right. Returns an empty
#' list when the question carries no enumerated answers (e.g.
#' multiple-choice M, free numeric input K) -- in those cases the coding
#' row already documents the response value mapping. Dual-scale arrays
#' (type 1) no longer reach this helper: each scale is rendered as its
#' own single-choice block via `lss_value_section_rows()` upstream, so
#' the multi-scale branch here is retained only as a defensive fallback.
#'
#' @keywords internal
#' @noRd
lss_answer_rows <- function(q, langs, theme) {
  if (length(q$answers) == 0L) return(list())
  out <- list()
  multi_scale <- !is.null(q$scales) && length(q$scales) > 1L
  bundles <- if (multi_scale) q$scales else list(q$answers)
  for (si in seq_along(bundles)) {
    answers <- bundles[[si]]
    if (length(answers) == 0L) next
    if (multi_scale) {
      # Dual-scale array: label the scale and, when the question defines
      # them, show the per-scale header (dualscale_headerA / _headerB),
      # translated across the language columns.
      hdr <- lss_dualscale_header(q, si, langs)
      out[[length(out) + 1L]] <- if (!is.null(hdr)) {
        list(label = sprintf(theme$chrome$item_value_scale_fmt, si),
             texts = hdr, size = theme$size_meta,
             section_header = TRUE, section_with_text = TRUE)
      } else {
        list(label = sprintf(theme$chrome$item_value_scale_fmt, si),
             texts = stats::setNames(as.list(rep("", length(langs))), langs),
             size = theme$size_meta, section_header = TRUE)
      }
    } else {
      out[[length(out) + 1L]] <- list(
        label = theme$chrome$item_value,
        texts = stats::setNames(as.list(rep("", length(langs))), langs),
        size = theme$size_meta, section_header = TRUE
      )
    }
    for (a in answers) {
      out[[length(out) + 1L]] <- list(
        label = a$code,
        texts = stats::setNames(lapply(langs, function(lg) a$labels[[lg]]), langs),
        size = theme$size_answer,
        value_row = TRUE
      )
    }
  }
  out
}

#' Width of the Label column of the cards, in inches
#'
#' One width for every item table of a document, so that no word of the
#' column breaks inside the word: 1.0 in, or what the widest word needs,
#' up to the cap of `lss_grow_columns()` (15% of the room the language
#' columns have, the content width less 1.0 in). The words are those of:
#'
#' * the row labels of the chrome pack in use (the `item_*` strings but
#'   for those printed elsewhere, the label of the formula, of the two
#'   families of rules and of the text attributes, the label of the filter
#'   of an option), and the headers of the sections that carry a count
#'   ("Options (12)"), in bold;
#' * the labels the attribute rows of this document print (the name as
#'   stored for an attribute without a label in the chrome), in bold;
#' * the codes the cards print in the column: the answer codes, the codes
#'   of the options of a multiple choice, `otherchecked`, the items and the
#'   positions of a ranking, and the codes of the predefined scales, in the
#'   regular weight.
#'
#' Each is measured at `theme$size_question` by `lss_filter_label_width()`
#' (4 pt of padding on each side of the cell, 1 pt, rounded up to 0.01 in).
#' The labels of the pack count whether or not the document prints them:
#' two documents in the same chrome language and theme share a width,
#' unless a name or a code of one of them needs more.
#'
#' @param model An `lss_model`.
#' @param show_attrs The names of `show_attrs`.
#' @param measure Passed to `lss_filter_label_width()`.
#' @keywords internal
#' @noRd
lss_cards_label_width <- function(model, theme, langs, show_attrs,
                                  measure = NULL) {
  chrome <- theme$chrome
  known <- lss_attr_known()
  text_attrs <- names(known)[vapply(known, function(k) {
    identical(k$kind, "text")
  }, logical(1L))]
  # The item_* strings are the row labels of the column, but for those the
  # documents print elsewhere: under the meta band, in a language cell, in
  # the Filter cell or in the table layout.
  elsewhere <- c("item_hidden", "item_encrypted", "item_field", "item_group",
                 "item_rank_fmt", "item_scale")
  keys <- c(setdiff(grep("^item_", names(chrome), value = TRUE), elsewhere),
            "attr_equation", "attr_family_validation",
            "attr_family_time_limit", paste0("attr_", text_attrs),
            "meta_filter")
  labels <- unlist(chrome[intersect(keys, names(chrome))])
  codes <- character(0)
  qs <- unlist(lapply(model$groups, function(g) g$questions),
               recursive = FALSE)
  for (q in qs) {
    for (x in c(list(q), q$subquestions)) {
      labels <- c(labels, vapply(lss_attr_rows(x, langs, theme, show_attrs),
                                 function(r) as.character(r$label),
                                 character(1L)))
    }
    answers <- c(q$answers, unlist(q$scales, recursive = FALSE))
    codes <- c(codes, vapply(answers, function(a) as.character(a$code),
                             character(1L)))
    pre <- lss_predefined_value_rows(q, langs, theme)
    codes <- c(codes, vapply(pre, function(r) as.character(r$label),
                             character(1L)))
    if (q$type %in% c("M", "P")) {
      n <- length(q$subquestions)
      labels <- c(labels, sprintf("%s (%d)", chrome$item_options, n))
      codes <- c(codes, vapply(q$subquestions, function(s) {
        as.character(s$code)
      }, character(1L)))
      if (identical(q$type, "M") && identical(q$other, "Y")) {
        codes <- c(codes, "otherchecked")
      }
    }
    if (identical(q$type, "R")) {
      n <- lss_ranking_positions(q)
      labels <- c(labels, sprintf("%s (%d)", chrome$item_positions, n))
      codes <- c(codes, as.character(seq_len(n)),
                 vapply(lss_ranking_items(q, langs), function(a) {
                   as.character(a$code)
                 }, character(1L)))
    }
  }
  need <- max(
    lss_filter_label_width(labels, theme$font_body, theme$size_question, 8,
                           measure = measure, bold = TRUE),
    lss_filter_label_width(codes, theme$font_body, theme$size_question, 8,
                           measure = measure)
  )
  lss_grow_columns(1.0, need, theme$content_width_in - 1.0)
}

#' Whether a table opens with the row of language names
#'
#' The item tables of the `"cards"` template, the text blocks and the
#' consent block open with a row that names the language of each column.
#' `theme$show_language_header` holds the choice of
#' `render_documentation()`. `TRUE` or `FALSE` forces the row. Without a
#' choice (`NULL`), the row is shown when the document has more than one
#' language.
#'
#' @keywords internal
#' @noRd
lss_show_language_header <- function(theme, langs) {
  show <- theme$show_language_header
  if (is.null(show)) length(langs) > 1L else isTRUE(show)
}

#' Drop the row of language names of a table when it is not shown
#'
#' `ft` is a table styled by `lss_table_polish()`, whose header row names
#' the language of each column. When `lss_show_language_header()` is
#' `FALSE`, the header row is deleted and the first body row opens the
#' table: it gets the thin rule of the grid on its top edge, so the table
#' keeps a visible top. Otherwise `ft` is returned as it is.
#'
#' @keywords internal
#' @noRd
lss_language_header <- function(ft, theme, langs) {
  if (lss_show_language_header(theme, langs)) return(ft)
  ft <- flextable::delete_part(ft, part = "header")
  flextable::hline_top(
    ft, part = "body",
    border = officer::fp_border(color = theme$color_grid, width = 0.5)
  )
}

#' Render a unified item table with a left "Label" column
#'
#' Builds a single flextable per item with the layout
#' `Language | Fran\u00E7ais | Deutsch | ...` as header and one body row per
#' content element (`Question`, `Help`, `Value 1`, `Value 2`, ...).
#' Each row carries its own label so the document reads as
#' self-describing: the reviewer sees `Question:` and `Help:` rather
#' than having to infer it from position. This is the ESS/MOSAiCH
#' convention where each tabular row names what it represents. The
#' header row is dropped when `lss_show_language_header()` is `FALSE`
#' (`lss_language_header()`).
#'
#' @param rows A list of `list(label = "...", texts = list(lang = "..."), size = ...)`.
#'   `texts` is a named list keyed by language code; `size` is the body
#'   font size for that row (defaults to `theme$size_question` when
#'   omitted). Rows missing or empty across every language are kept
#'   (we never silently drop content), with cells filled by the muted
#'   em-dash placeholder. A row may bring its own composed `paragraph`
#'   (a flextable paragraph), printed in every language column instead of
#'   `texts`. A row with `raw = TRUE` (the formula of a computed question)
#'   prints each text as written, upright, in the monospace face and the
#'   text colour, without reading it as HTML. A row with `lines` (the rules
#'   of a family, `lss_attr_rows()`) prints them one under the other,
#'   through `lss_attr_rule_chunks()`. A row with `plain = TRUE` (a default
#'   value, `lss_default_row()`) prints each text as stored, upright, in the
#'   body face and the text colour, without reading it as HTML.
#' @keywords internal
#' @noRd
lss_render_item_table <- function(doc, theme, langs, rows) {
  if (length(rows) == 0L) return(doc)

  df <- data.frame(
    Label = vapply(rows, function(r) r$label, character(1)),
    stringsAsFactors = FALSE
  )
  for (lg in langs) df[[lg]] <- ""

  ft <- flextable::flextable(df)
  ft <- flextable::set_header_labels(
    ft,
    values = c(
      list(Label = theme$chrome$item_language),
      stats::setNames(as.list(lss_language_label(langs)), langs)
    )
  )
  for (i in seq_along(rows)) {
    # The cards item table renders every row at one uniform size (the
    # content size, theme$size_question), matching the meta band. The
    # question reads as a questionnaire; the row-type and code
    # distinctions are carried by weight, italic and colour -- not size.
    # The per-row `size` field is kept on the row specs for the table
    # template, which sizes differently.
    sz <- theme$size_question
    italic <- isTRUE(rows[[i]]$italic)
    color <- if (!is.null(rows[[i]]$color)) rows[[i]]$color else theme$color_text
    is_section <- isTRUE(rows[[i]]$section_header)
    section_with_text <- isTRUE(rows[[i]]$section_with_text)
    is_blank <- isTRUE(rows[[i]]$blank)
    for (lg in langs) {
      if (!is.null(rows[[i]]$paragraph)) {
        # A row that brings its own composed paragraph (the filter note
        # of a multiple choice: several lines, the raw forms in the
        # monospace face).
        ft <- flextable::compose(ft, i = i, j = lg, value = rows[[i]]$paragraph)
      } else if (!is.null(rows[[i]]$lines)) {
        # The rules of a family (lss_attr_rows()): one line per rule, the
        # label muted italic, an expression in the monospace face, a value
        # upright in the body face, never read as HTML.
        ft <- flextable::compose(
          ft, i = i, j = lg,
          value = do.call(flextable::as_paragraph, lss_attr_rule_chunks(
            rows[[i]]$lines, theme,
            label_props = officer::fp_text(
              font.family = theme$font_body, font.size = sz,
              color = color, italic = TRUE
            ),
            code_props = officer::fp_text(
              font.family = theme$font_code,
              font.size = theme$size_question - 2L,
              color = theme$color_text
            ),
            plain_props = officer::fp_text(
              font.family = theme$font_body, font.size = sz,
              color = theme$color_text
            )
          ))
        )
      } else if (isTRUE(rows[[i]]$plain)) {
        # A text as stored (a default value): the body face, upright, in
        # the text colour, never read as HTML; the muted empty marker for a
        # language that has none.
        text <- rows[[i]]$texts[[lg]]
        absent <- is.null(text) || is.na(text) || !nzchar(trimws(text))
        ft <- flextable::compose(
          ft, i = i, j = lg,
          value = flextable::as_paragraph(flextable::as_chunk(
            if (absent) theme$empty_marker else text,
            props = officer::fp_text(
              font.family = theme$font_body, font.size = sz,
              color = if (absent) theme$color_muted else theme$color_text
            )
          ))
        )
      } else if (isTRUE(rows[[i]]$raw)) {
        # The formula of a computed question: as written, in the monospace
        # face at the size of the raw expressions of the cards, never read
        # as HTML.
        ft <- flextable::compose(
          ft, i = i, j = lg,
          value = flextable::as_paragraph(flextable::as_chunk(
            rows[[i]]$texts[[lg]],
            props = officer::fp_text(
              font.family = theme$font_code,
              font.size = theme$size_question - 2L,
              color = theme$color_text
            )
          ))
        )
      } else if ((is_section && !section_with_text) || is_blank) {
        # Section header row, or a value row with no stored label (an
        # N-point numeric scale): language cells stay truly blank (no
        # em-dash placeholder), so the absent label is not mistaken for
        # a missing translation.
        ft <- flextable::compose(
          ft, i = i, j = lg,
          value = flextable::as_paragraph(flextable::as_chunk(""))
        )
      } else {
        ft <- flextable::compose(
          ft, i = i, j = lg,
          value = lss_compose(rows[[i]]$texts[[lg]], theme,
                              size = sz, color = color, italic_default = italic)
        )
      }
    }
  }
  ft <- lss_table_polish(ft, theme, lang_cols = langs,
                         body_size = theme$size_question,
                         header_size = theme$size_question)
  ft <- lss_language_header(ft, theme, langs)
  ft <- flextable::bold(ft, j = "Label", part = "body")
  ft <- flextable::color(ft, j = "Label", color = theme$color_primary, part = "body")
  ft <- flextable::align(ft, j = "Label", align = "left", part = "body")
  # Answer-code rows (label = "1", "2", ...) are centered to match the
  # shared scale convention from earlier renders: the Value section header
  # Code cells share one treatment across the whole document: answer
  # values (Value section, `value_row`) and multiple-choice option
  # suffixes (Options section, `code_row`) are both short LimeSurvey
  # codes, so both render in the monospace face, right-aligned. Right
  # alignment is the value-label listing convention (SPSS `label list`,
  # Stata, GESIS, the Swiss Household Panel): the code is pushed against
  # the adjacent language column so it sits next to the label it maps
  # to, and numeric codes line up by units (1, 2, ..., 10). The section
  # labels (Question, Help, Options, Value) stay left -- they are words,
  # not codes -- so the column reads "label on the left, code hugging
  # its meaning on the right".
  for (i in seq_along(rows)) {
    if (isTRUE(rows[[i]]$value_row) || isTRUE(rows[[i]]$code_row)) {
      # Value / option codes use the body font (NOT the monospace face):
      # the monospace face is reserved for the variable name and the raw
      # LimeSurvey filter expression -- the tokens a user copies verbatim.
      # Answer codes are short data values, read fine in the body font,
      # and keeping them out of monospace lightens the column.
      ft <- flextable::font(ft, i = i, j = "Label",
                            fontname = theme$font_body, part = "body")
      ft <- flextable::align(ft, i = i, j = "Label",
                             align = "right", part = "body")
      # Codes / values are a secondary reference, not bold: the row-type
      # labels (Question, Value, Options) keep the emphasis, the codes
      # read in a regular weight so the column stays light.
      ft <- flextable::bold(ft, i = i, j = "Label", bold = FALSE,
                            part = "body")
    }
  }
  # Label column width: one value for every item table of a document,
  # computed once before the first card (lss_cards_label_width(), kept in
  # theme$card_label_width_in). It is 1.0 in, or wider when the widest word
  # the column prints in this document needs it (a row label, the name of
  # an attribute, a code), within 15% of the room of the language columns.
  # The language columns split the remainder.
  label_w <- theme$card_label_width_in %||% 1.0
  total_w <- theme$content_width_in
  lang_w <- (total_w - label_w) / length(langs)
  ft <- flextable::width(ft, j = "Label", width = label_w, unit = "in")
  for (lg in langs) {
    ft <- flextable::width(ft, j = lg, width = lang_w, unit = "in")
  }
  # Section-header rows share the header's light-blue band background so
  # the Language / Value bands are visually consistent.
  for (i in seq_along(rows)) {
    if (isTRUE(rows[[i]]$section_header)) {
      ft <- flextable::bg(ft, i = i, bg = theme$color_band, part = "body")
    }
  }
  # Chrome-note rows (the coding descriptor, the exclusive note) carry
  # the same chrome-language sentence in every language column -- it is
  # not a translation but a structural annotation. Merge the language
  # columns for those rows so the note appears once, spanning the
  # content width, instead of being repeated per language.
  if (length(langs) > 1L) {
    for (i in seq_along(rows)) {
      if (isTRUE(rows[[i]]$span_note)) {
        ft <- flextable::merge_at(ft, i = i, j = langs, part = "body")
      }
    }
  }
  # The label column and the label of the header row are chrome, each
  # language column is in its language. A note row is a chrome sentence
  # across the language columns; the formula of a computed question
  # (`raw`) and a default value (`plain`) span them too, but are content,
  # in the language of the first column, unless the default is the chrome
  # sentence of the options of a multiple choice (`chrome_note`).
  note <- vapply(rows, function(r) {
    (isTRUE(r$span_note) && !isTRUE(r$raw) && !isTRUE(r$plain)) ||
      isTRUE(r$chrome_note)
  }, logical(1))
  ft <- lss_proofing_mark(ft, theme, c("chrome", langs),
                          chrome_rows = which(note))
  # The row that opens a section (Value, Value (scale 1), Options) is kept
  # with the first row under it (lss_card_keep_rows()), and a short row is
  # not broken across two pages (lss_apply_cant_split()).
  keep <- which(lss_card_keep_rows(rows))
  if (length(keep) > 0L) {
    ft <- flextable::keep_with_next(ft, i = keep, value = TRUE, part = "body")
  }
  ft <- lss_cant_split_mark(ft)
  flextable::body_add_flextable(doc, ft, align = "left")
}

#' The rows of an item table kept with the row under them
#'
#' A row that opens a section of the card (`section_header`: "Value",
#' "Value (scale 1)" of a dual-scale array, "Options") heads the rows under
#' it. It is kept with the next row, so that it does not end a page away
#' from them, unless the next row opens a section too or it is the last row
#' of the table: then nothing stands under it.
#'
#' @param rows The rows of the item table, in order.
#' @return A logical vector, one value per row.
#' @keywords internal
#' @noRd
lss_card_keep_rows <- function(rows) {
  n <- length(rows)
  if (n == 0L) return(logical(0))
  section <- vapply(rows, function(r) isTRUE(r$section_header), logical(1L))
  section & c(!section[-1L], FALSE)
}

#' Build a single-row "Value" section header carrying the response
#' format descriptor for question types that have no enumerated answer
#' table.
#'
#' Every variable in the dataset has a domain of valid responses; the
#' Value section of the item table is where reviewers expect to find
#' it. For enumerated types (L, !, F, 1) the rows come from
#' `lss_answer_rows()`; for the rest we emit a single section-header
#' row that holds the descriptor in the language columns (with the
#' band tone background, matching the enumerated case visually).
#' Returns `NULL` only for X (boilerplate/display-only), which stores
#' no response.
#'
#' @keywords internal
#' @noRd
lss_value_implicit_row <- function(q, langs, theme) {
  chrome <- theme$chrome
  text <- switch(
    q$type,
    # Multi-choice subquestions: each subq is a binary Y/blank flag.
    "M" = chrome$value_multi_y_blank,
    # With comments: the same, then the pattern of the names of the
    # comment variables, one per option (`Q[*comment]`).
    "P" = sprintf(chrome$value_multi_y_blank_with_comment,
                  lss_comment_variable(q, "*", theme$variable_names)),
    # Pre-defined enumerated types with implicit (not stored) codes.
    "Y" = chrome$value_yes_no,
    "G" = chrome$value_gender,
    "5" = chrome$value_5point,
    # Numeric inputs. K shares N's descriptor; the multi-variable
    # fan-out is conveyed by the `Type` cell and the `parent_subq`
    # variable code, not by a parenthetical on Value.
    "N" = chrome$value_numeric_input,
    "K" = chrome$value_numeric_input,
    # Free-text inputs. S is single-line (no line breaks in the data);
    # T and U are both multi-line (U is only a larger textarea), so they
    # share the multi-line descriptor.
    "S" = chrome$value_free_text_short,
    "T" = chrome$value_free_text,
    "U" = chrome$value_free_text,
    "Q" = chrome$value_free_text_short,
    # Array (Texts): one free-text cell per subquestion (multi-line
    # textarea like T). Array (Numbers): what one cell takes
    # (lss_number_cell_value()). The structural fan-out is in the Type
    # cell.
    ";" = chrome$value_free_text,
    ":" = lss_number_cell_value(q, chrome),
    # Date / time picker.
    "D" = chrome$value_date_input,
    # Equation: server-computed value, not respondent-entered.
    "*" = chrome$value_computed,
    # Ranking: respondent orders the subquestions.
    "R" = chrome$value_ranking,
    # File upload.
    "|" = chrome$value_file_upload,
    # Map: a position the respondent chose on a map, its parts by the map
    # service (lss_map_value()).
    "J" = lss_map_value(q, chrome),
    # Anything else (including X = boilerplate / display-only) gets no
    # Value section, since the variable carries no response in the data.
    NULL
  )
  if (is.null(text)) return(NULL)
  list(
    label = chrome$item_value,
    texts = stats::setNames(rep(list(text), length(langs)), langs),
    size = theme$size_answer,
    section_header = TRUE,
    section_with_text = TRUE,
    # The descriptor is the same chrome sentence in every language, so
    # the renderer spans it once across the language columns.
    span_note = TRUE
  )
}

#' The parts of a map answer that a question asks for
#'
#' With OpenStreetMap (`location_mapservice` not 1; 100 is the default)
#' the answer is latitude;longitude and this returns `NULL`. With Google
#' Maps (`location_mapservice` 1) the answer has six parts,
#' latitude;longitude;city;state;country;postal code, and each of the last
#' four is empty unless its attribute (`location_city`, `location_state`,
#' `location_country`, `location_postal`) is 1: this returns a logical
#' vector named `city`, `state`, `country`, `postal`, TRUE for a part
#' asked for. The Value descriptor of the cards (`lss_map_value()`) and the
#' token of the table (`lss_map_token()`) both read it.
#'
#' @param q A question of `lss_model()`.
#' @return `NULL`, or a named logical vector of length 4.
#' @keywords internal
#' @noRd
lss_map_parts <- function(q) {
  is_one <- function(name) {
    v <- lss_question_attr_value(q, name)
    !is.null(v) && identical(trimws(v), "1")
  }
  if (!is_one("location_mapservice")) return(NULL)
  vapply(c(city = "location_city", state = "location_state",
           country = "location_country", postal = "location_postal"),
         is_one, logical(1))
}

#' The Value descriptor of a map question
#'
#' `value_map` with OpenStreetMap; with Google Maps,
#' `value_map_google_fmt` with the six parts joined by ";", a part not
#' asked for written empty (`lss_map_parts()`).
#'
#' @param q A question of `lss_model()`.
#' @param chrome The chrome strings of the document.
#' @return A string.
#' @keywords internal
#' @noRd
lss_map_value <- function(q, chrome) {
  asked <- lss_map_parts(q)
  if (is.null(asked)) return(chrome$value_map)
  names4 <- c(chrome$map_part_city, chrome$map_part_state,
              chrome$map_part_country, chrome$map_part_postal)
  parts <- c(chrome$map_part_latitude, chrome$map_part_longitude,
             ifelse(asked, names4, ""))
  sprintf(chrome$value_map_google_fmt, paste(parts, collapse = ";"))
}

#' The token of a map question in the table layout
#'
#' `[lat;lng]` with OpenStreetMap; with Google Maps the six parts joined by
#' ";" with their short English names, a part not asked for left empty
#' (`[lat;lng;city;;country;]`). Like the other tokens it is not
#' translated.
#'
#' @param q A question of `lss_model()`.
#' @return A string.
#' @keywords internal
#' @noRd
lss_map_token <- function(q) {
  asked <- lss_map_parts(q)
  if (is.null(asked)) return("[lat;lng]")
  parts <- c("lat", "lng",
             ifelse(asked, c("city", "state", "country", "postal"), ""))
  sprintf("[%s]", paste(parts, collapse = ";"))
}

#' What a cell of an array of numbers takes
#'
#' LimeSurvey 7.14.0's rule
#' (`application/core/QuestionTypes/ArrayMultiFlexNumbers/RenderArrayMultiFlexNumbers.php`,
#' `setLayout()` and `setMinMaxStep()`): a checkbox when
#' `multiflexible_checkbox` is set, else a number field when `input_boxes`
#' is set, else a dropdown list of numbers. Each value is trimmed. The ends
#' of the list: both bounds empty, 1 to 10; the maximum alone, 1 to the
#' maximum; the minimum alone, the minimum to the minimum plus 10; a
#' minimum not below the maximum, 1 to 10. The step is 1 unless it is above
#' 0. A value that is not a number counts as not set.
#'
#' The list holds the values of PHP's `range()` over these ends
#' (`application/views/survey/questions/answer/arrays/multiflexi/rows/cells/answer_td.twig`):
#' the minimum, the minimum plus the step, and so on while the value is not
#' above the maximum. With `reverse` at 1, `setMinMaxStep()` swaps the ends
#' and makes the step negative: the maximum, the maximum less the step, and
#' so on while the value is not below the minimum. When the step does not
#' divide the range the far end is never offered, and `reverse` changes the
#' values (1 to 10 in steps of 4: 1, 5, 9; with `reverse` 10, 6, 2).
#'
#' `get(name)` returns the value of an attribute as stored (`NA` when the
#' question has none); by default the first value the question stores
#' (`lss_question_attr_value()`).
#'
#' Returns `NULL` for another type, else `list(kind, min, max, step)`:
#' `kind` is `"checkbox"`, `"number"` or `"list"`; for a list `min` and
#' `max` are the lowest and the highest value offered, and the three
#' numbers are `NA` for the other kinds.
#'
#' @keywords internal
#' @noRd
lss_number_cell <- function(q, get = NULL) {
  if (!identical(as.character(q$type), ":")) return(NULL)
  if (is.null(get)) {
    get <- function(name) {
      v <- lss_question_attr_value(q, name)
      if (is.null(v)) NA_character_ else v
    }
  }
  num <- function(name) suppressWarnings(as.numeric(trimws(get(name))))
  on <- function(name) {
    v <- num(name)
    !is.na(v) && v != 0
  }
  none <- list(min = NA_real_, max = NA_real_, step = NA_real_)
  if (on("multiflexible_checkbox")) return(c(list(kind = "checkbox"), none))
  if (on("input_boxes")) return(c(list(kind = "number"), none))
  lo <- num("multiflexible_min")
  hi <- num("multiflexible_max")
  if (is.na(lo) && is.na(hi)) {
    lo <- 1
    hi <- 10
  } else if (is.na(lo)) {
    lo <- 1
  } else if (is.na(hi)) {
    hi <- lo + 10
  } else if (lo >= hi) {
    lo <- 1
    hi <- 10
  }
  step <- num("multiflexible_step")
  if (is.na(step) || step <= 0) step <- 1
  # The number of steps the list takes, guarded against the noise of
  # doubles (0 to 1 in steps of 0.1 takes 10).
  n <- floor((hi - lo) / step + 1e-9)
  if (isTRUE(num("reverse") == 1)) {
    lo <- hi - n * step
  } else {
    hi <- lo + n * step
  }
  list(kind = "list", min = lo, max = hi, step = step)
}

#' A number as the documents print it: no scientific notation, no
#' trailing zero
#'
#' @keywords internal
#' @noRd
lss_number_text <- function(x) {
  format(x, scientific = FALSE, trim = TRUE, drop0trailing = TRUE,
         digits = 15)
}

#' The token of a cell of an array of numbers, in the Value cell of the table
#'
#' No word, so that it reads the same in every chrome language, like the
#' tokens of the other types (`Y/blank`, `1-5`, `[num]`). For a list
#' (`lss_number_cell()`): its range (`0-10`) when the step is 1, the
#' lowest value is 0 or more and the list holds more than one value; else
#' the values offered, all of them when they are four or fewer
#' (`1, 5, 9`), else the first two, an ellipsis and the last
#' (`0, 5, ..., 20`, the ellipsis one character). `1/blank` for a
#' checkbox, `[num]` for a number field.
#'
#' @keywords internal
#' @noRd
lss_number_token <- function(cell) {
  if (identical(cell$kind, "checkbox")) return("1/blank")
  if (identical(cell$kind, "number")) return("[num]")
  n <- floor((cell$max - cell$min) / cell$step + 1e-9) + 1
  if (cell$step == 1 && cell$min >= 0 && n > 1) {
    return(paste0(lss_number_text(cell$min), "-", lss_number_text(cell$max)))
  }
  at <- function(i) lss_number_text(cell$min + (i - 1) * cell$step)
  values <- if (n <= 4) {
    vapply(seq_len(n), at, "")
  } else {
    c(at(1), at(2), "\u2026", lss_number_text(cell$max))
  }
  paste(values, collapse = ", ")
}

#' The Value descriptor of a cell of an array of numbers, in the cards
#'
#' The sentence of the kind of cell `lss_number_cell()` gives: the
#' checkbox and its values, the number field, or the range of the list,
#' with its step when it is not 1.
#'
#' @keywords internal
#' @noRd
lss_number_cell_value <- function(q, chrome) {
  cell <- lss_number_cell(q)
  if (identical(cell$kind, "checkbox")) return(chrome$value_number_checkbox)
  if (identical(cell$kind, "number")) return(chrome$value_numeric_input)
  lo <- lss_number_text(cell$min)
  hi <- lss_number_text(cell$max)
  if (cell$step == 1) {
    sprintf(chrome$value_number_range_fmt, lo, hi)
  } else {
    sprintf(chrome$value_number_step_fmt, lo, hi, lss_number_text(cell$step))
  }
}

#' Code/label pairs for the labelled predefined scales LimeSurvey builds
#' in (and therefore does not store in the `.lss`)
#'
#' Yes/No/Uncertain (C), Increase/Same/Decrease (E), Yes/No (Y) and
#' gender (G) carry fixed, localizable labels. Returns a list of
#' `c(code, chrome_key)` pairs (the chrome key resolves to the label in
#' a pack of chrome strings, the one of each language column given by
#' `lss_builtin_strings()`), or `NULL` for any other type. Shared by the
#' cards Value rows (`lss_predefined_value_rows()`), the table layout
#' and the questionnaire so all three document the same mapping.
#'
#' @keywords internal
#' @noRd
lss_predefined_labelled <- function(type) {
  # `EXPR = type` is explicit so the "E" case label is not seen as a
  # partial match for switch()'s `EXPR` formal (R CMD check NOTE).
  switch(
    EXPR = type,
    "C" = list(c("Y", "value_array_yes"), c("U", "value_array_uncertain"),
               c("N", "value_array_no")),
    "E" = list(c("I", "value_array_increase"), c("S", "value_array_same"),
               c("D", "value_array_decrease")),
    "Y" = list(c("Y", "value_array_yes"), c("N", "value_array_no")),
    "G" = list(c("F", "value_gender_female"), c("M", "value_gender_male")),
    NULL
  )
}

#' Value rows for question types whose response scale is predefined by
#' LimeSurvey and therefore NOT stored in the `.lss`
#'
#' Some array / choice types carry a fixed scale that LimeSurvey builds
#' in (so `q$answers` is empty): Yes/No/Uncertain (C), Increase/Same/
#' Decrease (E), Yes/No (Y), and the 5- and 10-point arrays (A, B) and
#' the 5-point single choice (5). For the labelled scales we list each
#' code with its label, like a stored answer scale: each language column
#' takes the label in its own language, or in the chrome language when
#' lssdoc has no strings for it (`lss_builtin_strings()`). For the
#' numeric N-point scales LimeSurvey stores no labels at all, so we put
#' a "%d-point scale (1 to %d)" descriptor on the Value header and list
#' the bare points 1..N (their language cells are intentionally blank).
#' Returns `NULL` for any other type, so the caller falls back to the
#' implicit single-line descriptor.
#'
#' @keywords internal
#' @noRd
lss_predefined_value_rows <- function(q, langs, theme) {
  chrome <- theme$chrome
  blank <- stats::setNames(as.list(rep("", length(langs))), langs)
  header <- function(text = NULL) {
    if (is.null(text)) {
      list(label = chrome$item_value, texts = blank, size = theme$size_meta,
           section_header = TRUE)
    } else {
      list(label = chrome$item_value,
           texts = stats::setNames(rep(list(text), length(langs)), langs),
           size = theme$size_meta, section_header = TRUE,
           section_with_text = TRUE, span_note = TRUE)
    }
  }
  value_row <- function(code, texts) {
    list(label = code, texts = texts, size = theme$size_answer,
         value_row = TRUE)
  }

  # Labelled predefined scales: list each code with its label, taken in
  # each language column from the strings of that language.
  labelled <- lss_predefined_labelled(q$type)
  if (!is.null(labelled)) {
    packs <- stats::setNames(
      lapply(langs, lss_builtin_strings, chrome = chrome), langs
    )
    rows <- list(header())
    for (cl in labelled) {
      rows[[length(rows) + 1L]] <- value_row(
        cl[1], lapply(packs, function(p) p[[cl[2]]])
      )
    }
    return(rows)
  }

  # Numeric N-point scales (no stored labels): descriptor on the header,
  # then the bare points 1..N with blank language cells.
  npoint <- switch(q$type, "5" = 5L, "A" = 5L, "B" = 10L, NA_integer_)
  if (!is.na(npoint)) {
    rows <- list(header(sprintf(chrome$value_npoint_fmt, npoint, npoint)))
    for (i in seq_len(npoint)) {
      rows[[length(rows) + 1L]] <- list(
        label = as.character(i), texts = blank,
        size = theme$size_answer, value_row = TRUE, blank = TRUE
      )
    }
    return(rows)
  }
  NULL
}

#' First non-empty value of a question-level attribute
#'
#' `answer_order` / `subquestion_order` are stored without a language
#' (one global value per question), so this returns the first non-blank
#' `value` across all rows for `attr_name`, or `NULL` when absent.
#'
#' @keywords internal
#' @noRd
lss_question_attr_value <- function(q, attr_name) {
  if (is.null(q$attributes) || nrow(q$attributes) == 0L) return(NULL)
  hit <- q$attributes[q$attributes$attribute == attr_name, , drop = FALSE]
  if (nrow(hit) == 0L) return(NULL)
  v <- hit$value[!is.na(hit$value) & nzchar(trimws(hit$value))]
  if (length(v) == 0L) return(NULL)
  v[1]
}

#' The order in which the items of a question are presented
#'
#' The one reader of the order attributes, as LimeSurvey 7.14.0 applies
#' them. Each type has one order attribute (its `config.xml` under
#' `application/views/survey/questions/answer/`), and LimeSurvey still
#' honours the older ones a file of an earlier version holds. Another
#' order attribute on a type is not read: LimeSurvey deletes the
#' attributes a type does not have when the question is saved
#' (`AttributesService::sanitizeAttributesByType()`,
#' `application/models/services/QuestionAggregateService/`).
#'
#' * Lists (`!`, `L`, `O`), whose answer options are ordered:
#'   `answer_order` when it is set; else, the attributes of older files,
#'   which the import merges into `answer_order`
#'   (`application/helpers/admin/import_helper.php`): `random_order`
#'   neither empty nor `0` gives random, else `alphasort` neither empty
#'   nor `0` gives alphabetical.
#' * Multiple choice (`M`, `P`) and ranking (`R`), whose subquestions are
#'   ordered: random when `random_order` is 1 or `subquestion_order` is
#'   `random`, else the other values of `subquestion_order`
#'   (`application/models/services/QuestionOrderingService/SortingStrategy.php`).
#'   The `random_order` of a ranking is read as the file holds it, as
#'   `as_lss_spec()` reads it: the import of LimeSurvey turns it into an
#'   `answer_order`, which it never reads on a ranking.
#' * Arrays (`A`, `B`, `C`, `E`, `F`, `H`, `1`, `:`, `;`), multiple
#'   numeric (`K`) and multiple short text (`Q`): random when
#'   `random_order` is 1.
#'
#' Returns `"random"`, `"alphabetical"` or `"random_alphabetical"`
#' (alphabetical, A to Z or Z to A drawn at random), or `NULL` for the
#' order of the survey.
#'
#' @keywords internal
#' @noRd
lss_item_order <- function(q) {
  type <- q$type
  value <- function(name) {
    v <- lss_question_attr_value(q, name)
    if (is.null(v)) NULL else tolower(trimws(v))
  }
  is_one <- function(v) {
    !is.null(v) && isTRUE(suppressWarnings(as.numeric(v)) == 1)
  }
  known <- c("random", "alphabetical", "random_alphabetical")
  pick <- function(v) if (!is.null(v) && v %in% known) v else NULL
  if (is.null(type) || length(type) != 1L || is.na(type)) return(NULL)
  if (type %in% c("!", "L", "O")) {
    ao <- value("answer_order")
    if (!is.null(ao)) return(pick(ao))
    ro <- value("random_order")
    if (!is.null(ro) && !identical(ro, "0")) return("random")
    al <- value("alphasort")
    if (!is.null(al) && !identical(al, "0")) return("alphabetical")
    return(NULL)
  }
  if (type %in% c("M", "P", "R")) {
    if (is_one(value("random_order"))) return("random")
    return(pick(value("subquestion_order")))
  }
  if (type %in% c("A", "B", "C", "E", "F", "H", "1", ":", ";", "K", "Q")) {
    if (is_one(value("random_order"))) return("random")
  }
  NULL
}

#' The codes of the items that keep their place
#'
#' `keep_codes_order`, split at `;`, each code trimmed, the empty ones
#' dropped (`RandomizerHelper::splitCodes()`,
#' `application/models/services/QuestionOrderingService/RandomizerHelper.php`).
#' The items with these codes keep their position in a random or an
#' alphabetical order.
#'
#' @keywords internal
#' @noRd
lss_keep_codes <- function(q) {
  v <- lss_question_attr_value(q, "keep_codes_order")
  if (is.null(v)) return(character(0))
  codes <- trimws(strsplit(v, ";", fixed = TRUE)[[1]])
  codes[nzchar(codes)]
}

#' The note on the order of the items of a question
#'
#' The sentence of `lss_item_order()`: on the labels for a list, a
#' multiple choice and a ranking, on the subquestions for an array, a
#' multiple numeric and a multiple short text. When codes keep their place
#' (`lss_keep_codes()`), a second sentence follows after a full stop. `NULL`
#' for the order of the survey: the codes kept at their place print
#' nothing then. Printed on the header of the Value or Options rows of the
#' cards (`lss_apply_order_note()`) and in the "Order" row of the table.
#'
#' @keywords internal
#' @noRd
lss_order_note <- function(q, theme) {
  chrome <- theme$chrome
  order <- lss_item_order(q)
  if (is.null(order)) return(NULL)
  note <- if (!q$type %in% c("!", "L", "O", "M", "P", "R")) {
    chrome$value_order_subquestions_random
  } else {
    switch(order,
           random = chrome$value_order_random,
           alphabetical = chrome$value_order_alphabetical,
           random_alphabetical = chrome$value_order_random_alphabetical)
  }
  keep <- lss_keep_codes(q)
  if (length(keep)) {
    note <- paste0(note, ". ",
                   sprintf(chrome$value_order_keep_fmt,
                           paste(keep, collapse = ", ")))
  }
  note
}

#' The randomization groups that move something
#'
#' LimeSurvey shuffles the places of the questions whose `random_group` is
#' the same non-empty name, compared as stored (`randomizationQuestion()`,
#' `application/helpers/frontend_helper.php`), and those of the groups
#' whose `randomization_group` is the same (`randomizationGroup()`). A name
#' held by one question or one group alone moves nothing. Returns
#' `list(questions, groups)`, the names held by two questions or more and
#' by two groups or more. An equation is left out: its type is the only
#' one without `random_group`, an attribute LimeSurvey deletes from it at
#' the next save (`AttributesService::sanitizeAttributesByType()`).
#'
#' @keywords internal
#' @noRd
lss_random_group_names <- function(model) {
  shared <- function(x) {
    x <- x[!is.na(x) & nzchar(trimws(x))]
    unique(x[duplicated(x)])
  }
  qs <- unlist(lapply(model$groups, function(g) {
    lapply(g$questions, function(q) {
      if (identical(q$type, "*")) return(NULL)
      lss_question_attr_value(q, "random_group")
    })
  }))
  gs <- unlist(lapply(model$groups, function(g) g$randomization_group))
  list(questions = as.character(shared(qs)), groups = as.character(shared(gs)))
}

#' The sentence of the randomization group of a question
#'
#' `value_order_random_group_fmt` with the name of the `random_group` of
#' `q`, when that name is one of `shared` (`lss_random_group_names()`);
#' `NULL` otherwise, and always for an equation.
#'
#' @keywords internal
#' @noRd
lss_random_group_note <- function(q, theme, shared) {
  if (identical(q$type, "*")) return(NULL)
  name <- lss_question_attr_value(q, "random_group")
  if (is.null(name) || !name %in% shared) return(NULL)
  sprintf(theme$chrome$value_order_random_group_fmt, name)
}

#' The sentence of the randomization group of a group of questions
#'
#' `group_random_fmt` with the `randomization_group` of `group`, when that
#' name is one of `shared` (`lss_random_group_names()`); `NULL` otherwise.
#'
#' @keywords internal
#' @noRd
lss_group_random_note <- function(group, theme, shared) {
  name <- group$randomization_group
  if (is.null(name) || length(name) != 1L || is.na(name) ||
      !nzchar(trimws(name)) || !name %in% shared) {
    return(NULL)
  }
  sprintf(theme$chrome$group_random_fmt, name)
}

#' The "Order" row of a card for the randomization group of a question
#'
#' One row labelled `item_order`, in the look of the note rows (muted,
#' italic, spanning the language columns), holding the sentence of
#' `lss_random_group_note()`, printed as written (never read as HTML).
#' `NULL` when the question takes part in no shared randomization group.
#'
#' @keywords internal
#' @noRd
lss_random_group_row <- function(q, langs, theme, state) {
  note <- lss_random_group_note(q, theme, state$random_groups$questions)
  if (is.null(note)) return(NULL)
  list(
    label = theme$chrome$item_order,
    texts = stats::setNames(rep(list(note), length(langs)), langs),
    size = theme$size_meta,
    color = theme$color_muted,
    italic = TRUE,
    span_note = TRUE,
    paragraph = flextable::as_paragraph(flextable::as_chunk(
      note,
      props = officer::fp_text(
        font.family = theme$font_body, font.size = theme$size_question,
        color = theme$color_muted, italic = TRUE
      )
    ))
  )
}

#' Attach the answer-order note to a block of Value rows
#'
#' Places the note on the "Value" section header, in the language-column
#' area (spanning the columns as a single annotation, like the other
#' chrome notes). When that header already carries an implicit-format
#' descriptor (e.g. "Numeric input"), the note is appended to it; when
#' the header is otherwise blank (enumerated or labelled scales), the
#' note becomes its text, rendered muted and italic. Returns the rows
#' unchanged when there is no note or no section header to attach to.
#'
#' @keywords internal
#' @noRd
lss_apply_order_note <- function(value_rows, note, langs, theme) {
  if (is.null(note) || length(value_rows) == 0L) return(value_rows)
  idx <- NULL
  for (i in seq_along(value_rows)) {
    if (isTRUE(value_rows[[i]]$section_header)) { idx <- i; break }
  }
  if (is.null(idx)) return(value_rows)
  row <- value_rows[[idx]]
  if (isTRUE(row$section_with_text)) {
    # Append to the existing descriptor, keeping its styling: a sentence
    # of its own, after a full stop.
    row$texts <- stats::setNames(lapply(langs, function(lg) {
      base <- row$texts[[lg]]
      if (is.null(base) || !nzchar(trimws(base))) note else paste0(base, ". ", note)
    }), langs)
  } else {
    row$texts <- stats::setNames(rep(list(note), length(langs)), langs)
    row$section_with_text <- TRUE
    row$span_note <- TRUE
    row$color <- theme$color_muted
    row$italic <- TRUE
  }
  value_rows[[idx]] <- row
  value_rows
}

#' Insert a small vertical spacer before each item so consecutive
#' meta tables do not touch.
#'
#' Carries `keep_with_next` so the spacer stays anchored to its own
#' meta table at the top of the next item, which in turn keeps with
#' the gap and the item table (full meta -> gap -> item chain on
#' a single page).
#' @keywords internal
#' @noRd
lss_render_item_spacer <- function(doc, theme) {
  officer::body_add_fpar(
    doc,
    officer::fpar(
      officer::ftext(" ", prop = officer::fp_text(
        font.family = theme$font_body,
        font.size = theme$size_meta
      )),
      fp_p = officer::fp_par(padding.top = 14, padding.bottom = 0,
                             keep_with_next = TRUE)
    )
  )
}

#' Thin breathing space between the meta table and the item table
#' so they read as two separate panels rather than one continuous block.
#' Carries `keep_with_next` so Word does not break a page between the
#' meta table and the item table that follows: the dark band stays
#' anchored to its content.
#' @keywords internal
#' @noRd
lss_render_intra_item_gap <- function(doc, theme) {
  officer::body_add_fpar(
    doc,
    officer::fpar(
      officer::ftext(" ", prop = officer::fp_text(
        font.family = theme$font_body,
        font.size = 4
      )),
      fp_p = officer::fp_par(keep_with_next = TRUE)
    )
  )
}

#' Render the names of a group in every language, then its description
#'
#' One table, one column per language, without header and without label
#' column: a row with the name of the group in each language, upright
#' and bold in the body colour, then, when `show_description` is `TRUE`,
#' the row of the description in italic, as `lss_render_lang_block()`
#' prints it. Both rows are at the size of the description
#' (`theme$size_subq`). A language without a name shows the muted empty
#' marker. Every paragraph of the table is kept with the next block, so
#' that the names stay with the first card of the group.
#'
#' @keywords internal
#' @noRd
lss_render_group_names_block <- function(doc, group, langs, theme,
                                         show_description = FALSE) {
  n_rows <- if (isTRUE(show_description)) 2L else 1L
  df <- as.data.frame(
    matrix("", nrow = n_rows, ncol = length(langs)),
    stringsAsFactors = FALSE
  )
  names(df) <- langs
  ft <- flextable::flextable(df)
  ft <- flextable::delete_part(ft, part = "header")
  for (lg in langs) {
    name <- group$names[[lg]]
    if (!lss_any_present(list(name))) name <- NA_character_
    ft <- flextable::compose(
      ft, i = 1L, j = lg,
      value = lss_compose_plain(name, theme, size = theme$size_subq,
                                bold = !is.na(name))
    )
    if (n_rows == 2L) {
      ft <- flextable::compose(
        ft, i = 2L, j = lg,
        value = lss_compose(group$descriptions[[lg]], theme,
                            size = theme$size_subq, italic_default = TRUE)
      )
    }
  }
  ft <- lss_table_polish(ft, theme, lang_cols = langs)
  ft <- flextable::keep_with_next(ft, value = TRUE, part = "all")
  ft <- lss_proofing_mark(ft, theme, langs)
  flextable::body_add_flextable(doc, ft, align = "left")
}

#' Render a one-row flextable with one column per language
#'
#' Generic helper used everywhere a snippet of text needs to be shown side
#' by side per language (stems, descriptions, help, subquestion items).
#' With `keep_with_next = TRUE`, every paragraph of the table is kept with
#' the next block (the description of a group, with its first card).
#'
#' @keywords internal
#' @noRd
lss_render_lang_block <- function(doc, texts_by_lang, langs, theme,
                                  size = theme$size_question,
                                  color = theme$color_text,
                                  italic = FALSE,
                                  show_header = FALSE,
                                  keep_with_next = FALSE) {
  df <- as.data.frame(
    matrix("", nrow = 1L, ncol = length(langs)),
    stringsAsFactors = FALSE
  )
  names(df) <- langs
  ft <- flextable::flextable(df)
  if (isTRUE(show_header)) {
    ft <- flextable::set_header_labels(
      ft, values = stats::setNames(lss_language_label(langs), langs)
    )
  } else {
    ft <- flextable::delete_part(ft, part = "header")
  }
  for (lg in langs) {
    ft <- flextable::compose(
      ft, i = 1L, j = lg,
      value = lss_compose(
        texts_by_lang[[lg]], theme,
        size = size, color = color, italic_default = italic
      )
    )
  }
  ft <- lss_table_polish(ft, theme, lang_cols = langs)
  if (isTRUE(keep_with_next)) {
    ft <- flextable::keep_with_next(ft, value = TRUE, part = "all")
  }
  ft <- lss_proofing_mark(ft, theme, langs)
  flextable::body_add_flextable(doc, ft, align = "left")
}

#' The attributes lssdoc knows, with their kind and their "off" values
#'
#' One entry per attribute name as stored in the `.lss` (and `preg`, a field
#' of the question that is printed like an attribute), in the order in which
#' a family prints its members. Each entry is
#' `list(kind, family, off, needs)`:
#'
#' - `kind`: `"text"` (a text of the author, one per language),
#'   `"expression"` (printed as written), `"value"` (a bound, a sum, a count,
#'   a date, a file size or types, seconds: printed as written, since it can
#'   hold an expression), `"switch"` (printed only when on, `1` or `Y`),
#'   `"keyword"` (the chrome sentence `attr_<name>_<value>`, an unknown value
#'   as written), or `"formula"` (the formula of a computed question);
#' - `family`: `"validation"`, `"time_limit"` or `NA`, the name of
#'   `show_attrs` that stands for the attribute with the others of its
#'   family;
#' - `off`: the values, besides an empty one, that print nothing;
#' - `needs`: `NA`, or the attribute without which this one is never shown
#'   to the respondent, so is not printed: a validation message needs its
#'   condition.
#' - `cell`: `NA`, or the kind of cell of an array of numbers
#'   (`lss_number_cell()`) on which alone the attribute restricts the
#'   answer: the bounds `multiflexible_min` and `multiflexible_max` are
#'   checked by the Expression Manager only when the cells are number
#'   fields (`em_manager_helper.php`); for a list they are the ends of the
#'   list, which the Value row gives.
#'
#' The kinds, the "off" values and the dependencies follow LimeSurvey
#' 7.14.0, `application/helpers/expressions/em_manager_helper.php`: `0` and
#' `N` for a switch, `0` for `min_answers` and `min_num_of_files`,
#' `allways` for `commented_checkbox`; `max_answers` is a limit whenever it
#' is not empty; the message of a validation is set only when its
#' condition is not empty. The label of an attribute is the chrome string
#' `attr_<name>`.
#'
#' @keywords internal
#' @noRd
lss_attr_known <- function() {
  k <- function(kind, family = NA_character_, off = character(0),
                needs = NA_character_, cell = NA_character_) {
    list(kind = kind, family = family, off = off, needs = needs,
         cell = cell)
  }
  sw <- c("0", "N")
  v <- "validation"
  tl <- "time_limit"
  list(
    prefix = k("text"),
    suffix = k("text"),
    equation = k("formula"),
    em_validation_q = k("expression", v),
    em_validation_q_tip = k("text", v, needs = "em_validation_q"),
    em_validation_sq = k("expression", v),
    em_validation_sq_tip = k("text", v, needs = "em_validation_sq"),
    preg = k("expression", v),
    min_num_value_n = k("value", v),
    max_num_value_n = k("value", v),
    multiflexible_min = k("value", v, cell = "number"),
    multiflexible_max = k("value", v, cell = "number"),
    num_value_int_only = k("switch", v, sw),
    min_num_value = k("value", v),
    max_num_value = k("value", v),
    equals_num_value = k("value", v),
    maximum_chars = k("value", v),
    numbers_only = k("switch", v, sw),
    min_answers = k("value", v, "0"),
    max_answers = k("value", v),
    other_numbers_only = k("switch", v, sw),
    other_comment_mandatory = k("switch", v, sw),
    commented_checkbox = k("keyword", v, "allways"),
    date_min = k("value", v),
    date_max = k("value", v),
    min_num_of_files = k("value", v, "0"),
    max_num_of_files = k("value", v),
    max_filesize = k("value", v),
    allowed_filetypes = k("value", v),
    time_limit = k("value", tl),
    time_limit_action = k("keyword", tl),
    time_limit_countdown_message = k("text", tl),
    time_limit_message = k("text", tl),
    time_limit_warning_message = k("text", tl),
    time_limit_warning_2_message = k("text", tl)
  )
}

#' Is the attribute an attribute depends on set?
#'
#' `TRUE` when `attr_name` needs no other attribute (`needs` of
#' `lss_attr_known()`), or when the attribute it needs has a non-empty value
#' in one of the rows of `attrs` (a validation message and its condition).
#' Read by the documentation and by the readable questionnaire.
#'
#' @keywords internal
#' @noRd
lss_attr_needs_met <- function(attrs, attr_name) {
  needs <- lss_attr_known()[[attr_name]]$needs
  if (is.null(needs) || is.na(needs)) return(TRUE)
  if (is.null(attrs) || nrow(attrs) == 0L) return(FALSE)
  v <- attrs$value[attrs$attribute == needs]
  any(!is.na(v) & nzchar(trimws(v)))
}

#' The attribute names that a `show_attrs` vector stands for
#'
#' Each family name (`"validation"`, `"time_limit"`) is replaced by the
#' members of its family, in the order of `lss_attr_known()`; any other
#' name is kept. A missing or an empty name is dropped. A name met a second
#' time, by itself or through a family, is dropped: the first place wins.
#'
#' @keywords internal
#' @noRd
lss_attr_names <- function(show_attrs) {
  known <- lss_attr_known()
  family <- vapply(known, function(k) k$family, "")
  wanted <- as.character(show_attrs)
  wanted <- wanted[!is.na(wanted) & nzchar(wanted)]
  out <- unlist(lapply(wanted, function(a) {
    if (a %in% family) names(known)[family %in% a] else a
  }))
  unique(as.character(out))
}

#' The attributes of a question to print, one item each
#'
#' The names of `show_attrs` are read by `lss_attr_names()` (families, a
#' name printed once); the items come in that order. An attribute is
#' skipped when it is empty in every language, when it holds an "off" value
#' of `lss_attr_known()`, when the attribute it needs is not set, when the
#' question is not an array of numbers whose cells are of the kind the
#' attribute asks for (`cell`), and, for the time limit family, when
#' `time_limit` does not hold a number above 0.
#' `other_replace_text` is omitted because it is documented on its own card
#' via `lss_render_other_item()`. `preg` is read from the field of the
#' question.
#'
#' Each item is a list with `attribute` (the name), `kind` and `label` (the
#' chrome string `attr_<name>`, else the name as stored), then:
#'
#' - a text of the author (a name lssdoc does not know included) and the
#'   formula: `texts`, one per language (the row of the language, else the
#'   row without a language); the formula is its text without the outer
#'   braces, and no item when that leaves nothing (`{}`);
#' - an expression, a value, a switch, a keyword: `family`, `text` and
#'   `face`. `text` is the first non-empty value in the order of `langs`
#'   (LimeSurvey stores these without a language), as stored, in the face
#'   `"code"` for an expression and `"plain"` for a value; for a keyword the
#'   chrome sentence of its value in the face `"chrome"`, else the value as
#'   stored in the face `"plain"`; a switch that is on has no text and no
#'   face, its label says it.
#'
#' No flextable, no officer: the layouts draw the rows of
#' `lss_attr_rows()`.
#'
#' @keywords internal
#' @noRd
lss_attr_items <- function(q, langs, theme, show_attrs) {
  wanted <- setdiff(lss_attr_names(show_attrs), "other_replace_text")
  if (length(wanted) == 0L) {
    return(list())
  }
  attrs <- q$attributes
  known <- lss_attr_known()
  # The value of an attribute in each language: the row of the language,
  # else the row without a language, else "". `preg` is a field of the
  # question, the same in every language.
  value_of <- function(attr_name) {
    if (identical(attr_name, "preg")) {
      v <- q$preg
      v <- if (length(v) == 0L || is.na(v[1])) "" else as.character(v[1])
      return(stats::setNames(rep(v, length(langs)), langs))
    }
    if (is.null(attrs)) {
      return(stats::setNames(rep("", length(langs)), langs))
    }
    matches <- attrs[attrs$attribute == attr_name, , drop = FALSE]
    vapply(langs, function(lg) {
      lang_hit <- matches$value[matches$language == lg]
      if (length(lang_hit) > 0L && nzchar(trimws(lang_hit[1]))) return(lang_hit[1])
      empty_lang <- matches$value[!nzchar(matches$language)]
      if (length(empty_lang) > 0L && nzchar(trimws(empty_lang[1]))) return(empty_lang[1])
      ""
    }, character(1))
  }
  # The time limit family prints only when time_limit holds a number above
  # 0.
  limit <- suppressWarnings(as.numeric(trimws(value_of("time_limit")[1])))
  timed <- isTRUE(limit > 0)
  items <- list()
  for (attr_name in wanted) {
    per_lang <- value_of(attr_name)
    if (!lss_any_present(as.list(per_lang))) next
    info <- known[[attr_name]]
    kind <- if (is.null(info)) "text" else info$kind
    if (identical(info$family, "time_limit") && !timed) next
    if (!lss_attr_needs_met(attrs, attr_name)) next
    if (!is.null(info) && !is.na(info$cell) &&
        !identical(lss_number_cell(q)$kind, info$cell)) next
    stored <- unname(per_lang[nzchar(trimws(per_lang))][1])
    value <- trimws(stored)
    if (value %in% info$off) next
    if (identical(kind, "switch") && !value %in% c("1", "Y")) next
    if (identical(kind, "formula")) {
      # The formula of a computed question, its outer braces removed; no
      # item when nothing is left.
      per_lang[] <- lss_equation_formula(q)
      if (!nzchar(trimws(per_lang[1]))) next
    }

    # Skip technical attributes when they hold their default/inactive
    # value (so a reviewer never sees a noisy row like
    # `exclude_all_others_auto = 0` that documents the absence of a
    # behavior).
    fmt <- lss_format_attr(attr_name, per_lang, langs)
    if (is.null(fmt)) next
    # The label in the chrome when it has one, else the name as stored.
    label <- theme$chrome[[paste0("attr_", attr_name)]]
    if (!is.null(label) && nzchar(label)) fmt$label <- label

    item <- list(attribute = attr_name, kind = kind, label = fmt$label)
    if (kind %in% c("text", "formula")) {
      item$texts <- fmt$texts
    } else {
      item$family <- info$family
      if (identical(kind, "keyword")) {
        sentence <- theme$chrome[[paste0("attr_", attr_name, "_", value)]]
        item$text <- if (is.null(sentence)) stored else sentence
        item$face <- if (is.null(sentence)) "plain" else "chrome"
      } else if (!identical(kind, "switch")) {
        item$text <- stored
        item$face <- if (identical(kind, "expression")) "code" else "plain"
      }
    }
    items[[length(items) + 1L]] <- item
  }
  items
}

#' Build item-table rows for the requested question attributes
#'
#' The rows both layouts draw, from the items of `lss_attr_items()`, in
#' italic muted gray so they stay visually distinct from the question text
#' and the answer values:
#'
#' - a text of the author: its own row, `texts` one per language, `kind`
#'   `"text"` and `attribute`;
#' - the formula of a computed question: its own row, `kind` `"formula"`,
#'   `raw = TRUE` (each layout prints it as written in its monospace face
#'   and never reads it as HTML) and `span_note = TRUE` (its text is the
#'   same in every language: the language columns are merged);
#' - the rules of a family (its expressions, values, switches, keywords):
#'   one row, where the first of them stood, labelled with the chrome string
#'   `attr_family_<family>`, with `kind = "rules"`, `family`, `lines` (the
#'   items, one line each, drawn by `lss_attr_rule_chunks()`) and
#'   `span_note = TRUE`. Its `texts` give, in every language, the lines
#'   joined by a line break, a line being
#'   `sprintf(chrome$filter_level_fmt, label, text)`, or the label alone for
#'   a switch.
#'
#' No flextable, no officer.
#'
#' @keywords internal
#' @noRd
lss_attr_rows <- function(q, langs, theme, show_attrs) {
  rows <- list()
  at <- list()
  for (it in lss_attr_items(q, langs, theme, show_attrs)) {
    if (it$kind %in% c("text", "formula")) {
      row <- list(
        label = it$label,
        texts = it$texts,
        size = theme$size_meta,
        color = theme$color_muted,
        italic = TRUE,
        attribute = it$attribute,
        kind = it$kind
      )
      if (identical(it$kind, "formula")) {
        row$raw <- TRUE
        row$span_note <- TRUE
      }
      rows[[length(rows) + 1L]] <- row
      next
    }
    line <- list(attribute = it$attribute, kind = it$kind, label = it$label,
                 text = it$text, face = it$face)
    k <- at[[it$family]]
    if (is.null(k)) {
      rows[[length(rows) + 1L]] <- list(
        label = theme$chrome[[paste0("attr_family_", it$family)]],
        size = theme$size_meta,
        color = theme$color_muted,
        italic = TRUE,
        kind = "rules",
        family = it$family,
        lines = list(line),
        span_note = TRUE
      )
      at[[it$family]] <- length(rows)
    } else {
      rows[[k]]$lines[[length(rows[[k]]$lines) + 1L]] <- line
    }
  }
  fmt <- theme$chrome$filter_level_fmt
  for (k in unlist(at)) {
    text <- paste(vapply(rows[[k]]$lines, function(ln) {
      if (is.null(ln$text)) ln$label else sprintf(fmt, ln$label, ln$text)
    }, ""), collapse = "\n")
    rows[[k]]$texts <- stats::setNames(rep(list(text), length(langs)), langs)
  }
  rows
}

#' The flextable chunks of the lines of a rules row
#'
#' One line per rule, a line break between two lines, as the Filter cell
#' does (`lss_filter_chunks()`). The label and its separator,
#' `sprintf(chrome$filter_level_fmt, label, "")` (the "label: text" format
#' of the conditions, reused here; French gets its no-break space before
#' the colon), are in `label_props`; then the text as written, never read as
#' HTML: an expression in `code_props`, a value in `plain_props`, the
#' sentence of a keyword in `label_props`. A switch is its label alone,
#' without the separator. Each layout hands its own props.
#'
#' @keywords internal
#' @noRd
lss_attr_rule_chunks <- function(lines, theme, label_props, code_props,
                                 plain_props) {
  fmt <- theme$chrome$filter_level_fmt
  chunks <- list()
  for (k in seq_along(lines)) {
    ln <- lines[[k]]
    if (k > 1L) {
      chunks[[length(chunks) + 1L]] <- flextable::as_chunk("\n", props = label_props)
    }
    if (is.null(ln$text)) {
      chunks[[length(chunks) + 1L]] <- flextable::as_chunk(ln$label, props = label_props)
      next
    }
    chunks[[length(chunks) + 1L]] <- flextable::as_chunk(
      sprintf(fmt, ln$label, ""), props = label_props
    )
    props <- switch(ln$face, code = code_props, chrome = label_props,
                    plain_props)
    chunks[[length(chunks) + 1L]] <- flextable::as_chunk(ln$text, props = props)
  }
  chunks
}

#' Format a question/subquestion attribute for display in the item table
#'
#' Returns a `list(label, texts)` ready to be wrapped into an
#' attribute row, or `NULL` when the attribute should be hidden.
#'
#' `exclude_all_others` and `exclude_all_others_auto` are intentionally
#' suppressed here. They live on the parent question of a compound
#' multi-choice question, and surfacing them through the generic
#' attribute loop repeats the same exclusion notice on every
#' subquestion. They are handled specially in `lss_render_subq_item()`
#' where the renderer knows the current subquestion code and can
#' target the message at the right row only.
#'
#' All other attributes pass through with the name as stored as label and
#' the per-language value.
#'
#' @keywords internal
#' @noRd
lss_format_attr <- function(attr_name, per_lang, langs) {
  if (attr_name %in% c("exclude_all_others", "exclude_all_others_auto")) {
    return(NULL)
  }
  list(
    label = attr_name,
    texts = stats::setNames(as.list(per_lang), langs)
  )
}

#' Extract the exclusive subquestion codes of a question
#'
#' Returns the subquestion codes listed in the parent's
#' `exclude_all_others` attribute, which LimeSurvey (and `write_lss()`)
#' separates with a semicolon (`"4;5"`), or an empty character vector
#' when the question has no exclusive option. Shared by the
#' per-subquestion path (`lss_exclusive_text()`) and the grouped form
#' (`lss_exclusive_options_text()`), in both layouts.
#'
#' @keywords internal
#' @noRd
lss_exclusive_codes <- function(q) {
  if (is.null(q$attributes) || nrow(q$attributes) == 0L) return(character(0))
  hit <- q$attributes[q$attributes$attribute == "exclude_all_others", , drop = FALSE]
  if (nrow(hit) == 0L) return(character(0))
  raw <- trimws(as.character(hit$value[1L]))
  if (!nzchar(raw)) return(character(0))
  codes <- trimws(strsplit(raw, ";", fixed = TRUE)[[1L]])
  codes[nzchar(codes)]
}

#' The sentence of the exclusive options of a multiple choice
#'
#' `sprintf(chrome$exclusive_options_fmt, <codes>)`, the codes of
#' `lss_exclusive_codes()` joined by ", ", or `NULL` when the question has
#' none. The "Exclusive" row of the card of a multiple choice and of its
#' block in the table.
#'
#' @keywords internal
#' @noRd
lss_exclusive_options_text <- function(q, chrome) {
  codes <- lss_exclusive_codes(q)
  if (length(codes) == 0L) return(NULL)
  sprintf(chrome$exclusive_options_fmt, paste(codes, collapse = ", "))
}

#' The sentence of an exclusive subquestion
#'
#' For a question shown as one item per subquestion: when `sq` is named in
#' the `exclude_all_others` attribute of `q` (`lss_exclusive_codes()`),
#' `sprintf(chrome$exclusive_text_fmt, <question code>)`, else `NULL`. A
#' cell of a two-dimensional array passes its row subquestion. Read by the
#' card of the subquestion (`lss_exclusive_row()`) and by its row in the
#' table, so that both print it under the same condition.
#'
#' @keywords internal
#' @noRd
lss_exclusive_text <- function(q, sq, chrome) {
  if (!(sq$code %in% lss_exclusive_codes(q))) return(NULL)
  sprintf(chrome$exclusive_text_fmt, q$code)
}

#' The "Exclusive" row of the card of a subquestion
#'
#' A muted italic row spanning the language columns, holding
#' `lss_exclusive_text()`; `NULL` (no row) when the attribute is absent or
#' does not name this subquestion.
#'
#' @keywords internal
#' @noRd
lss_exclusive_row <- function(q, sq, langs, theme) {
  text <- lss_exclusive_text(q, sq, theme$chrome)
  if (is.null(text)) return(NULL)
  list(
    label = theme$chrome$item_exclusive,
    texts = stats::setNames(rep(list(text), length(langs)), langs),
    size = theme$size_meta,
    color = theme$color_muted,
    italic = TRUE,
    span_note = TRUE
  )
}

#' The default value of an item, per language
#'
#' LimeSurvey 7.14.0 gives a field its default in three places only
#' (`createFieldMap()`, `application/helpers/common_helper.php`): a question
#' without subquestions, the ranking and the file upload apart, takes the
#' row of `q$defaults` with `sqid` 0 and no special type; the "Other" text
#' of a list (`L`, `!`) with "Other" (`other = TRUE`) the row with the
#' special type `other`; each subquestion `sq` of the types with one answer
#' per subquestion (`M`, `P`, `A`, `B`, `C`, `E`, `F`, `H`, `K`, `Q`) the
#' row whose `sqid` is the id of the subquestion. An array of numbers or of
#' texts, a dual scale, a ranking, a file upload and the "Other" text of a
#' multiple choice take none, so a row of the file for them gives nothing.
#'
#' A text display, an equation and a language switch (`X`, `*`, `I`) are
#' questions without subquestions for `createFieldMap()`, but the
#' respondent finds no field a default would fill: the first two have no
#' input, and the language switch shows the language of the session
#' (`RenderLanguageSelector::render()`,
#' `application/core/QuestionTypes/Language/`). The editor of LimeSurvey
#' offers these three types no default value (`hasdefaultvalues` 0 in
#' their `config.xml`). A row of the file for them gives nothing either.
#'
#' Each language has the value stored for it. With `same_default = "1"` the
#' value of `base`, the base language of the survey, serves every language,
#' those that store a value of their own included. The value is as stored;
#' an empty one is none.
#'
#' @return A list named by `langs`, a value or `NA` in each, or `NULL` when
#'   no language has one.
#' @keywords internal
#' @noRd
lss_item_default <- function(q, langs, base, sq = NULL, other = FALSE) {
  dv <- q$defaults
  if (is.null(dv) || nrow(dv) == 0L) return(NULL)
  type <- if (length(q$type)) as.character(q$type[1]) else NA_character_
  if (is.na(type)) return(NULL)
  per_sq <- c("M", "P", "A", "B", "C", "E", "F", "H", "K", "Q")
  special <- dv$specialtype
  special[is.na(special)] <- ""
  if (isTRUE(other)) {
    if (!type %in% c("L", "!") || !identical(q$other, "Y")) return(NULL)
    hit <- special == "other"
  } else if (!is.null(sq)) {
    if (!type %in% per_sq) return(NULL)
    hit <- special == "" & dv$sqid %in% sq$qid
  } else {
    if (type %in% c(per_sq, ":", ";", "1", "R", "|", "X", "*", "I")) {
      return(NULL)
    }
    hit <- special == "" & dv$sqid %in% "0"
  }
  rows <- dv[hit, , drop = FALSE]
  same <- identical(q$same_default, "1")
  out <- lapply(langs, function(lg) {
    v <- rows$value[rows$language %in% (if (same) base else lg)]
    v <- v[length(v)]
    if (length(v) == 1L && !is.na(v) && nzchar(trimws(v))) v else NA_character_
  })
  names(out) <- langs
  if (!lss_any_present(out)) return(NULL)
  out
}

#' The default values of the options of a multiple choice, per language
#'
#' The editor of LimeSurvey offers, for each option of a multiple choice,
#' no value or `Y`, checked (`getDefaultValues()`,
#' `application/controllers/QuestionAdministrationController.php`). In
#' each language: `sprintf(chrome$default_checked_fmt, <codes>)`, the codes
#' of the options whose default is `Y` (`lss_item_default()`) joined by
#' ", ", then one line per option with another value,
#' `sprintf(chrome$filter_level_fmt, <code>, <value as stored>)`, the lines
#' joined by a line break.
#'
#' @return A list named by `langs`, a text or `NA` in each, or `NULL` when
#'   no option has a default.
#' @keywords internal
#' @noRd
lss_default_options_text <- function(q, langs, base, chrome) {
  vals <- lapply(q$subquestions, function(s) {
    lss_item_default(q, langs, base, sq = s)
  })
  codes <- vapply(q$subquestions, function(s) as.character(s$code), "")
  out <- lapply(langs, function(lg) {
    v <- vapply(vals, function(x) if (is.null(x)) NA_character_ else x[[lg]], "")
    yes <- !is.na(v) & v == "Y"
    set <- !is.na(v) & !yes
    lines <- c(
      if (any(yes)) {
        sprintf(chrome$default_checked_fmt, paste(codes[yes], collapse = ", "))
      },
      sprintf(chrome$filter_level_fmt, codes[set], v[set])
    )
    if (length(lines)) paste(lines, collapse = "\n") else NA_character_
  })
  names(out) <- langs
  if (!lss_any_present(out)) return(NULL)
  out
}

#' The "Default value" row of an item, for the cards and the table
#'
#' Labelled `item_default`, `kind = "default"`, its `texts` the values of
#' `lss_item_default()` for the item (`sq`, `other` as there), or, for a
#' multiple choice itself (`M`, `P`, no `sq`), the text of
#' `lss_default_options_text()`. `plain = TRUE`: each layout prints a text
#' as stored, in the body face, upright, in the text colour, never read as
#' HTML, and the empty marker for a language without one. `span_note` is
#' `TRUE` when every language has the same text: the language columns are
#' merged. `NULL` when the item has no default.
#'
#' @keywords internal
#' @noRd
lss_default_row <- function(q, langs, theme, base, sq = NULL, other = FALSE) {
  options <- is.null(sq) && !isTRUE(other) && length(q$type) == 1L &&
    q$type %in% c("M", "P")
  texts <- if (options) {
    lss_default_options_text(q, langs, base, theme$chrome)
  } else {
    lss_item_default(q, langs, base, sq = sq, other = other)
  }
  if (is.null(texts)) return(NULL)
  vals <- unlist(texts)
  list(
    label = theme$chrome$item_default,
    texts = texts,
    kind = "default",
    size = theme$size_meta,
    plain = TRUE,
    span_note = !anyNA(vals) && length(unique(vals)) == 1L,
    # The text of the options of a multiple choice is a chrome sentence.
    chrome_note = options
  )
}


#' The paragraph of a group's condition, under the group heading
#'
#' `sprintf(filter_level_fmt, chrome$meta_filter, plain)`: the label in the
#' muted colour, the expression in the text colour, body font at the card
#' body size, kept with the next paragraph. With `show_raw`, the raw
#' expression follows on its own line (the monospace muted italic of the
#' raw line of the meta band) when it differs from the plain form.
#'
#' @keywords internal
#' @noRd
lss_render_group_filter <- function(doc, relevance, theme, show_raw = FALSE) {
  ln <- lss_filter_lines(NA_character_, relevance, NULL, theme)[[1L]]
  label_prop <- officer::fp_text(
    font.family = theme$font_body, font.size = theme$size_question,
    color = theme$color_muted
  )
  text_prop <- officer::fp_text(
    font.family = theme$font_body, font.size = theme$size_question,
    color = theme$color_text
  )
  runs <- list(
    lss_proofing_run(officer::ftext(
      sprintf(theme$chrome$filter_level_fmt, theme$chrome$meta_filter, ""),
      prop = label_prop
    ), theme),
    lss_proofing_run(officer::ftext(ln$plain, prop = text_prop), theme)
  )
  if (isTRUE(show_raw) && !identical(ln$plain, ln$raw)) {
    raw_prop <- officer::fp_text(
      font.family = theme$font_code, font.size = theme$size_question - 2L,
      color = theme$color_muted, italic = TRUE
    )
    runs <- c(runs, list(officer::run_linebreak(),
                         officer::ftext(ln$raw, prop = raw_prop)))
  }
  officer::body_add_fpar(
    doc,
    do.call(officer::fpar, c(runs, list(fp_p = officer::fp_par(
      padding.top = 0, padding.bottom = 4, keep_with_next = TRUE
    ))))
  )
}

#' The note row of the options that carry a condition of their own
#'
#' For the card of a multiple choice, which lists its options as rows, and
#' for the card of a ranking, which lists its items as rows: one
#' row labelled with `chrome$meta_filter`, in the look of the "Exclusive"
#' row (muted, italic, spanning the language columns), holding one line per
#' conditional option, `sprintf(filter_level_fmt, <option code>, plain)`,
#' with the raw form under its line when `show_raw` and it differs.
#' `NULL` when no option has a condition.
#'
#' @keywords internal
#' @noRd
lss_option_filter_row <- function(subquestions, langs, theme, show_raw = FALSE) {
  cond <- Filter(function(s) lss_has_condition(s$relevance), subquestions)
  if (length(cond) == 0L) return(NULL)
  lines <- lapply(cond, function(s) {
    ln <- lss_filter_lines(NA_character_, NULL, s$relevance, theme)[[1L]]
    ln$label <- s$code
    ln
  })
  note_props <- officer::fp_text(
    font.family = theme$font_body, font.size = theme$size_question,
    color = theme$color_muted, italic = TRUE
  )
  raw_props <- officer::fp_text(
    font.family = theme$font_code, font.size = theme$size_question - 2L,
    color = theme$color_muted, italic = TRUE
  )
  chunks <- lss_filter_chunks(lines, theme, plain_props = note_props,
                              raw_props = raw_props, show_raw = show_raw)
  list(
    label = theme$chrome$meta_filter,
    texts = stats::setNames(rep(list(""), length(langs)), langs),
    size = theme$size_meta,
    color = theme$color_muted,
    italic = TRUE,
    span_note = TRUE,
    paragraph = do.call(flextable::as_paragraph, chunks)
  )
}
