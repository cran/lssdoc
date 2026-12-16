# Meta-table rendering for cards items.
#
# Extracted from R/render_lss_docx.R.

#' Apply consistent visual polish to a flextable
#' @keywords internal
#' @noRd
lss_table_polish <- function(ft, theme, lang_cols, meta_header = FALSE,
                             has_code = meta_header,
                             body_size = theme$size_answer,
                             header_size = theme$size_lang_header) {
  ft <- flextable::font(ft, fontname = theme$font_body, part = "all")
  # Body fontsize hits the non-composed cells (the left "Label" column
  # and any plain code column); the composed language cells carry their
  # own size from lss_compose(). The cards item tables pass
  # body_size = header_size = size_question so labels, codes and the
  # language header all sit at the uniform card body size (10 pt);
  # the variable index keeps the defaults.
  ft <- flextable::fontsize(ft, size = body_size, part = "body")
  ft <- flextable::fontsize(ft, size = header_size, part = "header")
  ft <- flextable::bold(ft, part = "header")
  ft <- flextable::color(ft, color = theme$color_text, part = "body")
  ft <- flextable::color(ft, color = theme$color_primary, part = "header")
  ft <- flextable::bg(ft, bg = theme$color_band, part = "header")
  # Language column headers (`Francais`, `Deutsch`, `English`) sit
  # centered above the translation paragraph below: in a wide column
  # they read as a section title rather than a left-anchored label.
  # Same convention as ESS / MOSAiCH / Eurobarometer multilingual
  # survey documentation. The optional `code` column header (short atom) stays
  # centered too (handled below); the meta header line, when present,
  # explicitly resets to left.
  ft <- flextable::align(ft, align = "center", part = "header")
  # The `Label` column (when present) holds row-type labels:
  # "Language", "Question", "Help", "Value 1", "Value 2", ... It
  # reads as a small left-margin index of row types, so both header
  # and body sit left.
  if ("Label" %in% colnames(ft$body$dataset)) {
    ft <- flextable::align(ft, j = "Label", align = "left", part = "all")
  }
  if (isTRUE(meta_header)) {
    # The meta line is the first header row when add_header_lines was used.
    ft <- flextable::bg(ft, i = 1L, bg = theme$color_primary, part = "header")
    ft <- flextable::color(ft, i = 1L, color = theme$color_white, part = "header")
    ft <- flextable::fontsize(ft, i = 1L, size = theme$size_meta, part = "header")
    ft <- flextable::align(ft, i = 1L, align = "left", part = "header")
  }
  ft <- flextable::border_remove(ft)
  thin <- officer::fp_border(color = theme$color_grid, width = 0.5)
  ft <- flextable::hline(ft, border = thin, part = "all")
  ft <- flextable::vline(ft, border = thin, part = "all")
  # Outer left/right borders close the table as a rectangle (otherwise
  # flextable draws only the inner vlines and the table looks open on the
  # sides, especially next to the cream meta-table body).
  ft <- flextable::vline_left(ft, border = thin, part = "all")
  ft <- flextable::vline_right(ft, border = thin, part = "all")
  # Editorial line hierarchy: keep ALL item borders at 0.5 pt soft gray
  # (theme$color_grid). The dark accent is reserved for group banners
  # only -- per-item primary outlines would multiply on dense pages and
  # produce visual noise. Pew/ESS/OECD questionnaires use the same
  # restraint: items differentiate by the cream meta body and the
  # inter-item spacer, not by heavy framing.
  if (isTRUE(has_code)) {
    # `code` column holds short atom values (answer codes like `1`, `Y`,
    # `A1`). Cell-symmetric: header and body both centered.
    ft <- flextable::align(ft, j = "code", align = "center", part = "all")
    ft <- flextable::width(ft, j = "code", width = 0.6, unit = "in")
  }
  # Body cells are top-aligned so multiline answer labels read from the
  # top down (question text, then subquestion / answer rows). The header
  # labels (language codes on the tinted band) get an explicit center
  # so they sit visually in the band instead of clinging to the top
  # edge -- noticeable when the body grows tall (long question text,
  # several answer modalities).
  ft <- flextable::valign(ft, valign = "top", part = "body")
  ft <- flextable::valign(ft, valign = "center", part = "header")
  ft <- flextable::padding(ft, padding.top = 2, padding.bottom = 2,
                           padding.left = 4, padding.right = 4, part = "all")
  # Distribute language columns so the total table width matches the
  # printable body width (theme$content_width_in). When a `code` column is
  # present (shared scale, leaf item answers) reserve 0.6 in for it first.
  code_reserve <- if (isTRUE(has_code)) 0.6 else 0
  lang_total <- theme$content_width_in - code_reserve
  lang_w <- lang_total / max(length(lang_cols), 1L)
  for (lg in lang_cols) {
    ft <- flextable::width(ft, j = lg, width = lang_w, unit = "in")
  }
  ft
}

#' Render the 5-column structured meta table for an item
#'
#' Columns: `No` (the number label from `lss_item_label()`: `"28"` for a
#' question, `"28.1"` for a sub-item, an en dash for an unnumbered
#' question, empty when `NA`), `Variable` (the LimeSurvey variable code,
#' `parent_subq` for subquestion items), `Type` (legacy code + label),
#' `Mand.` (mandatory: `yes`, `no`, `soft`), `Filter`. The Filter cell
#' prints the lines of `lss_filter_lines()`, one under the other: the
#' question's own filter alone and unlabelled when neither its group
#' (`group_relevance`) nor the subquestion(s) the card stands for
#' (`subq_relevance`) carry a condition and the question has no array
#' filter (`array_filter`, from `lss_array_filter_sources()`); otherwise one
#' labelled line per level that has one. Each line shows the plain form with
#' the raw LimeSurvey expression beneath (small italic gray) when
#' `show_raw_filter` is `TRUE`.
#'
#' Takes the fields explicitly rather than a `q` object so subquestion
#' items can pass their composite variable code with the parent's type /
#' mandatory / relevance (inherited from the parent in LimeSurvey).
#' A subquestion has no type of its own, but it may carry its own
#' relevance, which the card of that subquestion passes as
#' `subq_relevance` (the row and the column for a cell of a
#' two-dimensional array).
#' `hidden = TRUE` adds a muted footer line under the band saying the
#' question is hidden from respondents, and `encrypted = TRUE` one saying
#' that its answers are stored encrypted; with both, one line each, the
#' hidden one first.
#'
#' @keywords internal
#' @noRd
lss_render_question_meta_table <- function(doc, theme,
                                           item_no = NA_integer_,
                                           variable,
                                           type,
                                           type_label,
                                           mandatory,
                                           relevance,
                                           show_raw_filter = FALSE,
                                           hidden = FALSE,
                                           encrypted = FALSE,
                                           group_relevance = NULL,
                                           subq_relevance = NULL,
                                           array_filter = NULL) {
  # The decorative outer parentheses LimeSurvey adds around every
  # relevance expression are stripped there; the inner parens that
  # actually group conditions are preserved.
  filter_lines <- lss_filter_lines(relevance, group_relevance,
                                   subq_relevance, theme,
                                   array_filter = array_filter)
  # The legacy type code (L, M, F, ...) is implicit in the variable's
  # data and meaningful only to LimeSurvey insiders. The descriptive
  # label is what reviewers read; drop the code prefix to avoid the
  # redundant "L - List (radio)" form.
  type_full <- type_label
  no_value <- if (is.null(item_no) || is.na(item_no)) "" else as.character(item_no)

  df <- data.frame(
    No = no_value,
    Variable = variable,
    Type = type_full,
    Mandatory = lss_yes_no(mandatory, theme, soft = TRUE),
    Filter = "",
    check.names = FALSE,
    stringsAsFactors = FALSE
  )

  ft <- flextable::flextable(df)
  ft <- flextable::set_header_labels(
    ft,
    No        = theme$chrome$meta_no,
    Variable  = theme$chrome$meta_variable,
    Type      = theme$chrome$meta_type,
    Mandatory = theme$chrome$meta_mandatory,
    Filter    = theme$chrome$meta_filter
  )
  # The human-readable filter form sits at the uniform card body size.
  plain_props <- officer::fp_text(
    font.family = theme$font_body, font.size = theme$size_question,
    color = theme$color_text
  )
  # Raw expression rendered in the monospace face so operators and dots
  # like `!is_empty(X.NAOK) && (X.NAOK == 1)` stay readable. It drops TWO
  # points below the band body (not one): Consolas has a taller x-height
  # than Calibri (~0.55 vs ~0.47 em), so at an equal point size it looks
  # larger; -2 nets out to a genuinely secondary, smaller-looking line.
  # (The variable name, by contrast, keeps the band size on purpose so
  # the monospace heft makes it stand out as the anchor.)
  raw_props <- officer::fp_text(
    font.family = theme$font_code, font.size = theme$size_question - 2L,
    color = theme$color_muted, italic = TRUE
  )
  # The label of a level (Group, Question, Subquestion) in the muted
  # colour, so the expressions stay the anchor of the cell.
  label_props <- officer::fp_text(
    font.family = theme$font_body, font.size = theme$size_question,
    color = theme$color_muted
  )
  filter_chunks <- lss_filter_chunks(
    filter_lines, theme, plain_props = plain_props, raw_props = raw_props,
    label_props = label_props, show_raw = isTRUE(show_raw_filter)
  )
  ft <- flextable::compose(
    ft, i = 1L, j = "Filter",
    value = do.call(flextable::as_paragraph, filter_chunks)
  )

  ft <- flextable::font(ft, fontname = theme$font_body, part = "all")
  # The whole meta band sits at the uniform card body size (matching the
  # item table); the variable code still stands out through weight
  # (bold) and the monospace face rather than a larger size.
  ft <- flextable::fontsize(ft, size = theme$size_question, part = "all")
  ft <- flextable::bold(ft, j = "Variable", part = "body")
  # Variable code is an identifier (e.g. `satisfaction_4`); monospace
  # disambiguates l/1/I, 0/O and keeps the underscore visible.
  ft <- flextable::font(ft, j = "Variable", fontname = theme$font_code, part = "body")
  # Dark petrol header (#1F4E5F) with white text gives every item a
  # clear "new variable" banner without competing with the group banner
  # above (which uses the deeper #133B52).
  ft <- flextable::bold(ft, part = "header")
  ft <- flextable::color(ft, color = theme$color_white, part = "header")
  ft <- flextable::bg(ft, bg = theme$color_band_dark, part = "header")
  # Light cream tint across the body row marks the start of a new item
  # without a redundant heading line. Resilient to page breaks because
  # the tint is on a single body row.
  ft <- flextable::bg(ft, i = 1L, bg = theme$color_zebra, part = "body")
  ft <- flextable::border_remove(ft)
  thin <- officer::fp_border(color = theme$color_grid, width = 0.5)
  ft <- flextable::hline(ft, border = thin, part = "all")
  ft <- flextable::vline(ft, border = thin, part = "all")
  # Outer left/right borders so the item table reads as a closed rectangle
  # (without them, Word draws only the internal vlines and the table looks
  # open on the sides).
  ft <- flextable::vline_left(ft, border = thin, part = "all")
  ft <- flextable::vline_right(ft, border = thin, part = "all")
  # Vertical alignment: the meta table has a single body row with short
  # cells (No, Variable, Type, Mand.) plus a Filter cell that may grow
  # to two lines when the raw expression is shown beneath the plain
  # form. With `valign = "top"` everywhere, the short cells appear
  # to float at the top of the tall row and the header labels drift up
  # in the dark band. Centering both header and body keeps the short
  # cells vertically balanced against the Filter cell and gives the
  # dark-band labels their visual seat.
  ft <- flextable::valign(ft, valign = "center", part = "all")
  ft <- flextable::padding(ft, padding = 2, part = "all")
  # Cell-symmetric alignment (Quarto gt / knitr / pandoc convention):
  # the header label takes the same alignment as the column body, so
  # each column reads as a coherent unit and the dark-band label sits
  # over its content.
  # - "No": right (digits stack as a column when scanning across cards)
  # - "Variable": left (monospace identifier; left preserves the prefix
  #   scan, e.g. q1 / q2 / semestre_1)
  # - "Type": center (short categorical token)
  # - "Mandatory": center (Yes / No)
  # - "Filter": left (expression reads left-to-right; operators stay
  #   anchored at the cell's left edge)
  ft <- flextable::align(ft, align = "right",  j = "No",        part = "all")
  ft <- flextable::align(ft, align = "left",   j = "Variable",  part = "all")
  ft <- flextable::align(ft, align = "center", j = "Type",      part = "all")
  ft <- flextable::align(ft, align = "center", j = "Mandatory", part = "all")
  ft <- flextable::align(ft, align = "left",   j = "Filter",    part = "all")
  # Column widths sum to theme$content_width_in (6.30 in). Calibrated at
  # the uniform 10 pt band font (~0.083 in/char Consolas for Variable,
  # ~0.066 in/char Calibri for the others):
  #   No        0.35  - the minimum, which holds "28.1" at 10 pt. One width
  #                     per document, theme$meta_no_width_in, set from the
  #                     widest label the cards print (lss_no_width(), with
  #                     the 2 pt padding on each side used here); the
  #                     extra comes out of Filter.
  #   Variable  2.30  - holds identifiers up to ~27 chars in 10 pt
  #                     Consolas (e.g. `trustinstitutions[PARL][1]`) on
  #                     one line; longer codes wrap. Widened from 2.05
  #                     (and Filter narrowed to match) now that the
  #                     bracket export names run longer.
  #   Type      1.10  - holds the common 10 pt labels ("Single choice",
  #                     "Multiple choice", "Number") on one line; long
  #                     localized variants ("Choix multiple avec
  #                     commentaire", 31 chars) wrap, acceptable for a
  #                     rare type. Widened from 1.00 to absorb the move
  #                     from 8 pt to 10 pt.
  #   Mandatory 0.95  - "Mandatory" header (9 chars bold) needs ~0.73 in
  #                     at 10 pt but ~0.88 in at base_size 12, so 0.80
  #                     wrapped the final "y" on a larger body; widened
  #                     to 0.95 to stay on one line up to base_size ~14.
  #                     Body holds the short Yes/No/Soft tokens.
  #   Filter    1.60  - the human-readable form on top and the raw
  #                     LimeSurvey expression in smaller italic mono
  #                     below; 2-3 chained conditions fit on a line.
  no_w <- if (is.null(theme$meta_no_width_in)) 0.35 else theme$meta_no_width_in
  ft <- flextable::width(ft, j = "No", width = no_w, unit = "in")
  ft <- flextable::width(ft, j = "Variable", width = 2.30, unit = "in")
  ft <- flextable::width(ft, j = "Type", width = 1.10, unit = "in")
  ft <- flextable::width(ft, j = "Mandatory", width = 0.95, unit = "in")
  # Filter absorbs the surplus so the band always spans the full body
  # width: 1.60 in in portrait (6.30 total), wider in landscape / A3,
  # narrower by whatever No takes beyond its 0.35 in.
  ft <- flextable::width(ft, j = "Filter",
                         width = theme$content_width_in - 4.70 - (no_w - 0.35),
                         unit = "in")
  # A question hidden from respondents says so on a footer line of the
  # band: one cell spanning the five columns (their widths are unchanged),
  # on the band's cream tint, in the muted italic of the raw filter line,
  # one point below the band body. A question stored encrypted says so on
  # a line of its own, the same, under the hidden one when it has both: the
  # mentions stand one under the other, as the lines of the Filter cell do.
  notes <- c(if (isTRUE(hidden)) theme$chrome$item_hidden,
             if (isTRUE(encrypted)) theme$chrome$item_encrypted)
  if (length(notes)) {
    ft <- flextable::add_footer_lines(ft, values = notes)
    ft <- flextable::font(ft, fontname = theme$font_body, part = "footer")
    ft <- flextable::fontsize(ft, size = theme$size_question - 1L,
                              part = "footer")
    ft <- flextable::italic(ft, part = "footer")
    ft <- flextable::color(ft, color = theme$color_muted, part = "footer")
    ft <- flextable::bg(ft, bg = theme$color_zebra, part = "footer")
    ft <- flextable::align(ft, align = "left", part = "footer")
    ft <- flextable::padding(ft, padding = 2, part = "footer")
    thin <- officer::fp_border(color = theme$color_grid, width = 0.5)
    ft <- flextable::hline_bottom(ft, border = thin, part = "footer")
    ft <- flextable::vline_left(ft, border = thin, part = "footer")
    ft <- flextable::vline_right(ft, border = thin, part = "footer")
  }
  # The band heads the item table under it: every paragraph of its rows
  # is kept with the next, and so is the gap paragraph that follows
  # (lss_render_intra_item_gap()), so that a page break never leaves the
  # band alone at the foot of a page, away from the first row of its
  # table. The `keepnext` argument of body_add_flextable() writes nothing.
  ft <- flextable::keep_with_next(ft, value = TRUE, part = "all")
  # Every cell of the band is chrome; the variable is in the code font,
  # which is left out of proofing.
  ft <- lss_proofing_mark(ft, theme, rep("chrome", 5L))
  flextable::body_add_flextable(doc, ft, align = "left")
}

