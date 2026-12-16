# Small render utilities: rendering state, group bookmark, group title, language label, title truncation, rich-text composers, yes/no localization.
#
# Extracted from R/render_lss_docx.R.




#' Mutable state passed through the render functions
#'
#' Holds the question numbers, computed once from the model by
#' `lss_item_numbers()` (no renderer counts items itself), the running
#' group index that names the group bookmarks (`lss_group_bookmark()`),
#' the shared randomization groups (`lss_random_group_names()`), and the
#' variable-index entries collected while rendering.
#'
#' @keywords internal
#' @noRd
lss_render_state <- function(model) {
  state <- new.env(parent = emptyenv())
  state$group_index <- 0L
  state$model <- model
  state$numbers <- lss_item_numbers(model)
  # The randomization groups of questions and of groups that two or more
  # share, the only ones that move something (lss_random_group_names()).
  state$random_groups <- lss_random_group_names(model)
  state$index_entries <- list()
  state
}

#' Build a response-variable name in the requested style
#'
#' Assembles the name of a response column from its parts, in one of two
#' styles:
#' * `"brackets"` (default) -- the heading of the column in the CSV and
#'   Excel export of LimeSurvey 7.14.0, "question code" style:
#'   `parent[part]`, `parent[part][scale]` (e.g. `sleephours[WEEK]`,
#'   `trustinstitutions[PARL][1]`, `devicerank[1]`).
#' * `"underscore"` -- `parent_part`, `parent_part_scale`: the name of the
#'   Expression Manager, used in conditions. For a dual scale the scale is
#'   counted from 1 here, as in the SPSS export; the Expression Manager
#'   counts it from 0.
#'
#' `part` is the subquestion code, one of the literals `"other"`,
#' `"comment"`, `"otherchecked"` and `"filecount"`, the part of a comment
#' variable (`lss_comment_variable()`), the rank of a ranking column, or
#' `"*"` for the family placeholder shown in a meta band. It is used as
#' given: a code made of digits keeps its leading zeros (`Q[001]`,
#' `Q_001`). `scale` is the 1-based dual-scale index.
#'
#' @keywords internal
#' @noRd
lss_variable_name <- function(parent, part = NULL, scale = NULL,
                              style = "brackets") {
  brackets <- !identical(style, "underscore")
  wrap <- function(x) if (brackets) paste0("[", x, "]") else paste0("_", x)
  out <- parent
  if (!is.null(part)) out <- paste0(out, wrap(part))
  if (!is.null(scale)) out <- paste0(out, wrap(scale))
  out
}

#' Data-column name of a question's free-text "Other" response
#'
#' `code[other]` in the brackets style and `code_other` in the underscore
#' style, for every type that has an "Other" field: list, dropdown list,
#' multiple choice and multiple choice with comments.
#'
#' @keywords internal
#' @noRd
lss_other_variable <- function(q, style = "brackets") {
  lss_variable_name(q$code, "other", style = style)
}

#' Data-column name of the box of "Other" of a multiple choice
#'
#' A multiple choice (type M) with "Other" has a column that records the
#' box of "Other": `Y` when it is ticked, empty otherwise. It is
#' `code[otherchecked]` in the brackets style and `code_otherchecked` in
#' the underscore style. The second is the name of the SPSS export: the
#' Expression Manager has no variable for this column. `NULL` for any
#' other question, a multiple choice with comments (type P) included: it
#' has no such column.
#'
#' @keywords internal
#' @noRd
lss_other_checked_variable <- function(q, style = "brackets") {
  if (!identical(q$type, "M") || !identical(q$other, "Y")) return(NULL)
  lss_variable_name(q$code, "otherchecked", style = style)
}

#' Data-column name of the number of files of a file upload question
#'
#' A file upload question (type `|`) has a column for the number of files
#' the respondent uploaded: `code[filecount]` in the brackets style,
#' `code_filecount` in the underscore style. `NULL` for any other question.
#'
#' @keywords internal
#' @noRd
lss_file_count_variable <- function(q, style = "brackets") {
  if (!identical(q$type, "|")) return(NULL)
  lss_variable_name(q$code, "filecount", style = style)
}

#' Data-column name of a comment variable
#'
#' The names LimeSurvey's field map gives the free-text comments:
#' * multiple choice with comments (type P), the comment of option `part`:
#'   the subquestion code followed by `comment`, `code[SQcomment]` or
#'   `code_SQcomment`; `part = "other"` gives the comment of "Other",
#'   `code[othercomment]`, and `part = "*"` the pattern of the names that
#'   the card prints, `code[*comment]`;
#' * list with comment (type O), `part = NULL`: `code[comment]` in the
#'   brackets style, `code_comment` in the underscore style.
#'
#' A code made of digits keeps its leading zeros (`Q[001comment]`), as in
#' the name of the option itself (`Q[001]`).
#'
#' @keywords internal
#' @noRd
lss_comment_variable <- function(q, part = NULL, style = "brackets") {
  part <- if (is.null(part)) "comment" else paste0(part, "comment")
  lss_variable_name(q$code, part, style = style)
}

#' Bookmark name for a group, used to wire TOC entries to group headings
#' @keywords internal
#' @noRd
lss_group_bookmark <- function(index) {
  sprintf("lssdoc_group_%d", as.integer(index))
}

#' Bookmark name for a top-level section (audit, consent, questionnaire,
#' quotas, index), used to wire the static TOC entries to the headings.
#' @keywords internal
#' @noRd
lss_section_bookmark <- function(name) {
  paste0("lssdoc_section_", name)
}

#' Render a top-level section heading (audit, consent, questionnaire,
#' quotas, index)
#'
#' A self-contained styled paragraph -- the package's own look (body
#' font, heading size, bold, primary colour, a thin primary underline)
#' rather than Word's "heading 1" style, so the rendering is identical
#' across Word, LibreOffice and the headless PDF path and does not
#' depend on the reference template's heading definition. The same look
#' as the group headings keeps the document typographically uniform.
#' `keep_with_next` stops the title from being stranded at the foot of a
#' page, and the bookmark anchors the matching static-TOC entry. Outline
#' level 1 lists the heading in Word's navigation pane, above the level-2
#' group headings.
#'
#' @keywords internal
#' @noRd
lss_render_section_heading <- function(doc, theme, text, bookmark) {
  doc <- officer::body_add_fpar(
    doc,
    officer::fpar(
      lss_proofing_run(officer::ftext(text, prop = officer::fp_text(
        font.family = theme$font_body, font.size = theme$size_heading1,
        bold = TRUE, color = theme$color_primary
      )), theme),
      fp_p = officer::fp_par(
        padding.top = 18, padding.bottom = 6,
        border.bottom = officer::fp_border(color = theme$color_primary, width = 1),
        keep_with_next = TRUE
      )
    )
  )
  doc <- lss_set_outline_level(doc, 1L)
  officer::body_bookmark(doc, bookmark)
}

#' Give the paragraph at the cursor a Word outline level
#'
#' Word builds its navigation pane from the outline level of each
#' paragraph, whatever its style, and adds no list number for it, so a
#' styled heading keeps its look and still shows in the pane.
#' `officer::fp_par()` has no argument for the level: the `w:outlineLvl`
#' element is written into the `w:pPr` of the block at the cursor, i.e.
#' the paragraph just added. `level` is Word's level (1 to 9); the XML
#' value is 0-based. The CT_PPr sequence ends with `w:divId`,
#' `w:cnfStyle`, `w:rPr`, `w:sectPr` and `w:pPrChange`, so the element
#' goes before the first of them when one is present. An existing level
#' is replaced. A block that is not a paragraph (a table) is left as it
#' is: Word ignores outline levels inside tables.
#'
#' @keywords internal
#' @noRd
lss_set_outline_level <- function(doc, level) {
  w <- "http://schemas.openxmlformats.org/wordprocessingml/2006/main"
  ns <- c(w = w)
  p <- officer::docx_current_block_xml(doc)
  if (!identical(xml2::xml_name(p), "p")) return(doc)
  ppr <- xml2::xml_find_first(p, "w:pPr", ns)
  if (inherits(ppr, "xml_missing")) {
    ppr <- xml2::xml_add_child(
      p, xml2::as_xml_document(sprintf("<w:pPr xmlns:w=\"%s\"/>", w)),
      .where = 0L
    )
  }
  xml2::xml_remove(xml2::xml_find_all(ppr, "w:outlineLvl", ns))
  lvl <- xml2::as_xml_document(sprintf(
    "<w:outlineLvl xmlns:w=\"%s\" w:val=\"%d\"/>", w, as.integer(level) - 1L
  ))
  closer <- xml2::xml_find_first(
    ppr,
    paste0("*[self::w:divId or self::w:cnfStyle or self::w:rPr or ",
           "self::w:sectPr or self::w:pPrChange]"),
    ns
  )
  if (inherits(closer, "xml_missing")) {
    xml2::xml_add_child(ppr, lvl)
  } else {
    xml2::xml_add_sibling(closer, lvl, .where = "before")
  }
  doc
}

lss_language_label <- function(code) {
  map <- c(
    fr = "Fran\u00e7ais",
    de = "Deutsch",
    en = "English",
    it = "Italiano",
    es = "Espa\u00f1ol",
    pt = "Portugu\u00eas",
    nl = "Nederlands",
    pl = "Polski",
    ru = "\u0420\u0443\u0441\u0441\u043a\u0438\u0439"
  )
  out <- unname(map[code])
  out[is.na(out)] <- code[is.na(out)]
  out
}

#' The quotation marks of a language, opening and closing
#'
#' Read from the primary subtag of a LimeSurvey language code, whatever its
#' case: `fr-CA` quotes as `fr`, `de-informal` as `de`. French takes
#' guillemets with a no-break space inside, German the low-high marks,
#' Spanish and Italian bare guillemets; any other language, and a missing
#' code, the English curly double quotes.
#'
#' @param lang A language code (`NA`, `""` and `NULL` accepted).
#' @return A character vector of two: the opening and the closing string.
#' @keywords internal
#' @noRd
lss_quote_marks <- function(lang) {
  primary <- if (length(lang) && !is.na(lang[1])) {
    tolower(sub("[-_].*$", "", as.character(lang[1])))
  } else {
    ""
  }
  switch(primary,
    fr = c("\u00AB\u00A0", "\u00A0\u00BB"),
    de = c("\u201E", "\u201C"),
    es = ,
    it = c("\u00AB", "\u00BB"),
    c("\u201C", "\u201D")
  )
}




#' Truncate a title with an ASCII ellipsis if it exceeds the budget
#' @keywords internal
#' @noRd
lss_truncate_title <- function(text, max_chars = 80L) {
  if (is.null(text) || is.na(text) || !nzchar(text)) return("")
  text <- trimws(text)
  if (nchar(text) <= max_chars) return(text)
  paste0(substr(text, 1L, max_chars - 3L), "...")
}

#' Convert an HTML fragment into a flextable paragraph
#'
#' The chunks of `lss_compose_chunks()` in the body font at `size` and in
#' `color`, in italic throughout when `italic_default` (an italic of the
#' author then set upright, as `lss_compose_chunks()` says). Falls back to an
#' em-dash placeholder when the fragment is empty so the cell never looks
#' accidentally blank.
#'
#' @keywords internal
#' @noRd
lss_compose <- function(html, theme,
                        size = theme$size_question,
                        color = theme$color_text,
                        italic_default = FALSE) {
  chunks <- lss_compose_chunks(html, officer::fp_text(
    font.family = theme$font_body, font.size = size, color = color,
    italic = isTRUE(italic_default)
  ))
  if (length(chunks) == 0L) {
    return(flextable::as_paragraph(
      flextable::as_chunk(
        theme$empty_marker,
        props = officer::fp_text(
          font.family = theme$font_body, font.size = size,
          color = theme$color_muted
        )
      )
    ))
  }
  do.call(flextable::as_paragraph, chunks)
}

#' The chunks of an HTML fragment over a base style
#'
#' The runs of `html` (`lss_html_to_blocks()`) as flextable chunks, each in
#' the style `base` (an `officer::fp_text()`) with the marks of its run
#' added: bold, underline, superscript or subscript, italic. A block after
#' the first starts on a new line; an item of a list starts with its bullet,
#' or with its number and a full stop in an ordered list ("2. "), indented by
#' two spaces per level below the first. The new lines between blocks and
#' the bullets or numbers take `base`, upright.
#' A run in italic is set in italic in an upright `base` and upright in an
#' italic one, the usual rule for emphasis inside italic text: an italic of
#' the author stays visible in a text that a layout sets in italic (a help,
#' an attribute, a subquestion of the table, the description of a group in
#' the cards). One rule for both layouts: `lss_compose()` reads it for the
#' cards and for the long texts, the cells of the table layout read it
#' directly.
#'
#' @param html A length-one character HTML fragment.
#' @param base An `officer::fp_text()`: font, size, colour and the marks
#'   every chunk starts from.
#' @return A list of chunks, empty when the fragment prints nothing.
#' @keywords internal
#' @noRd
lss_compose_chunks <- function(html, base) {
  blocks <- lss_html_to_blocks(html)
  plain <- stats::update(base, italic = FALSE)
  base_italic <- isTRUE(base$italic)
  chunks <- list()
  for (bi in seq_along(blocks)) {
    if (bi > 1L) {
      chunks[[length(chunks) + 1L]] <- flextable::as_chunk("\n", props = plain)
    }
    b <- blocks[[bi]]
    if (identical(b$type, "list_item")) {
      bullet <- lss_list_marker(b)
      indent <- if (b$level > 1L) {
        strrep("  ", b$level - 1L)
      } else {
        ""
      }
      chunks[[length(chunks) + 1L]] <- flextable::as_chunk(
        paste0(indent, bullet), props = plain
      )
    }
    for (r in b$runs) {
      props <- stats::update(
        base,
        bold = isTRUE(r$bold) || isTRUE(base$bold),
        italic = xor(isTRUE(r$italic), base_italic),
        underlined = isTRUE(r$underline) || isTRUE(base$underlined),
        vertical.align = if (isTRUE(r$superscript)) {
          "superscript"
        } else if (isTRUE(r$subscript)) {
          "subscript"
        } else {
          "baseline"
        }
      )
      if (isTRUE(r$linebreak)) {
        chunks[[length(chunks) + 1L]] <- flextable::as_chunk("\n", props = props)
      } else if (nzchar(r$text)) {
        chunks[[length(chunks) + 1L]] <- flextable::as_chunk(r$text, props = props)
      }
    }
  }
  chunks
}

#' One-line plain-text paragraph in the body font
#' @keywords internal
#' @noRd
lss_compose_plain <- function(text, theme, size = theme$size_meta,
                              color = theme$color_text,
                              bold = FALSE, italic = FALSE) {
  if (is.null(text) || is.na(text) || !nzchar(text)) {
    text <- theme$empty_marker
    color <- theme$color_muted
  }
  flextable::as_paragraph(flextable::as_chunk(
    text,
    props = officer::fp_text(
      font.family = theme$font_body, font.size = size, color = color,
      bold = bold, italic = italic
    )
  ))
}

#' Helper: TRUE if at least one element of a named list of strings is
#' non-empty after trimming.
#' @keywords internal
#' @noRd
lss_any_present <- function(values) {
  any(vapply(
    values,
    function(v) !is.null(v) && !is.na(v) && nzchar(trimws(as.character(v))),
    logical(1)
  ))
}

#' Translate a LimeSurvey Y/N/blank value into a display label
#'
#' When `theme` is supplied, the localized strings from
#' `theme$chrome$mandatory_yes` / `mandatory_no` / `mandatory_soft` are
#' used so the Mandatory cell reads in the chrome language. Without
#' `theme`, returns English (the legacy default used by audit-text
#' generation where the chrome is not threaded through).
#'
#' `soft = TRUE` is for the Mandatory cell of a question: `S`, soft
#' mandatory, gives `mandatory_soft` (LimeSurvey asks once for an answer and
#' lets the respondent go on, so the answer can be missing in the data;
#' `mandSoft` in `application/helpers/expressions/em_manager_helper.php`).
#' Without it, `S` gives `mandatory_no`, as the cover reads its Y/N fields
#' of the survey, which never hold `S`.
#' @keywords internal
#' @noRd
lss_yes_no <- function(x, theme = NULL, soft = FALSE) {
  if (is.null(x) || is.na(x) || !nzchar(x)) return("\u2014")
  yes <- if (!is.null(theme)) theme$chrome$mandatory_yes else "Yes"
  no  <- if (!is.null(theme)) theme$chrome$mandatory_no  else "No"
  s <- no
  if (isTRUE(soft)) {
    s <- if (!is.null(theme)) theme$chrome$mandatory_soft else "Soft"
  }
  switch(toupper(x), Y = yes, N = no, S = s, x)
}

#' The title of a group in a document
#'
#' The first non-empty name of the group among `langs`, the languages of
#' the document, in their order, as the author wrote it; "Group <gid>"
#' when none of them has a name. The heading of the group in the cards
#' and its entry in the table of contents both read it, so that the entry
#' reads like the heading it points to.
#'
#' @keywords internal
#' @noRd
lss_group_title <- function(group, langs) {
  name <- lss_first_label(group$names, langs)
  if (is.na(name)) paste0("Group ", group$gid) else name
}

#' The formula of a computed question, as plain text
#'
#' The question attribute `equation` when it is not empty, else the
#' question text in `language` (HTML stripped as the questionnaire does),
#' trimmed. When the whole string is one `{...}` expression its outer
#' braces are removed; nothing else is rewritten. Shared by
#' render_questionnaire() and render_documentation().
#'
#' @param q A model question.
#' @param language The language of the text to fall back on; `NULL` reads
#'   the attribute only.
#' @return A string, `""` when there is no formula.
#' @keywords internal
#' @noRd
lss_equation_formula <- function(q, language = NULL) {
  attrs <- q$attributes
  s <- ""
  if (is.data.frame(attrs) && all(c("attribute", "value") %in% names(attrs))) {
    v <- attrs$value[attrs$attribute %in% "equation"]
    v <- v[!is.na(v) & nzchar(trimws(v))]
    if (length(v)) s <- trimws(v[1])
  }
  if (!nzchar(s) && !is.null(language)) {
    s <- lss_q_clean(q$texts[[language]]$question)
  }
  lss_strip_outer_braces(s)
}

#' Remove the braces around a string that is one `{...}` expression
#'
#' `"{a + b}"` gives `"a + b"`; `"{a} + {b}"` and `"Total: {a} points"`
#' are returned as they are.
#'
#' @keywords internal
#' @noRd
lss_strip_outer_braces <- function(s) {
  n <- nchar(s)
  if (n < 2L || !startsWith(s, "{") || !endsWith(s, "}")) {
    return(s)
  }
  ch <- strsplit(s, "", fixed = TRUE)[[1]]
  depth <- cumsum((ch == "{") - (ch == "}"))
  if (any(depth[-n] <= 0L) || depth[n] != 0L) {
    return(s)
  }
  trimws(substr(s, 2L, n - 1L))
}

#' Mark a table whose short rows must not break across pages
#'
#' Word breaks a row across two pages unless the row carries
#' `w:cantSplit`, and flextable sets it on every row of a table or on none.
#' A row that cannot break and is taller than a page loses, in Word, the
#' text that does not fit, so only the short rows get it. The mark goes
#' into the title of the table (`w:tblCaption`), which
#' `lss_apply_cant_split()` reads, applies and removes before the file is
#' written. The property is set directly, since
#' `flextable::set_table_properties()` would reset the others.
#'
#' @keywords internal
#' @noRd
lss_cant_split_mark <- function(ft) {
  ft$properties$word_title <- "lssdoc-cantsplit"
  ft
}

#' Keep the short rows of the marked tables on one page
#'
#' Every row of a table marked by `lss_cant_split_mark()` whose content is
#' short gets `w:cantSplit`; the mark is then removed. A row is short when
#' its tallest cell holds at most `max_lines` lines by the estimate of
#' `lss_row_lines()`. The estimate is generous, so that a row it calls
#' short stays far below the height of a page: a long question text, a
#' long help or a long welcome text keeps its row breakable. The body is
#' changed in place.
#'
#' @param max_lines The most lines a row may hold and stay on one page.
#' @keywords internal
#' @noRd
lss_apply_cant_split <- function(doc, max_lines = 10L) {
  ns <- c(w = "http://schemas.openxmlformats.org/wordprocessingml/2006/main")
  body <- officer::docx_body_xml(doc)
  marks <- xml2::xml_find_all(
    body, "//w:tbl/w:tblPr/w:tblCaption[@w:val = 'lssdoc-cantsplit']", ns
  )
  node <- function(x) {
    xml2::read_xml(sprintf("<w:%s xmlns:w=\"%s\"/>", x, ns[["w"]]))
  }
  for (mark in marks) {
    tbl <- xml2::xml_parent(xml2::xml_parent(mark))
    grid <- as.numeric(xml2::xml_attr(
      xml2::xml_find_all(tbl, "w:tblGrid/w:gridCol", ns), "w:w", ns
    ))
    grid[is.na(grid)] <- 0
    for (tr in xml2::xml_find_all(tbl, "w:tr", ns)) {
      if (lss_row_lines(tr, grid, ns) > max_lines) next
      trpr <- xml2::xml_find_first(tr, "w:trPr", ns)
      if (inherits(trpr, "xml_missing")) {
        xml2::xml_add_child(tr, node("trPr"), .where = 0L)
        trpr <- xml2::xml_find_first(tr, "w:trPr", ns)
      }
      if (inherits(xml2::xml_find_first(trpr, "w:cantSplit", ns),
                   "xml_missing")) {
        xml2::xml_add_child(trpr, node("cantSplit"), .where = 0L)
      }
    }
    xml2::xml_remove(mark)
  }
  invisible(doc)
}

#' Estimate the number of lines of the tallest cell of a table row
#'
#' A cell is as wide as the grid columns it spans (`grid`, in twips, and
#' `w:gridSpan`), less its left and right margins (`w:tcMar`). Each of its
#' paragraphs, cut at its line breaks (`w:br`), takes at least one line,
#' and as many as its characters need at 0.6 em each in the largest size
#' of its runs (`w:sz`, 11 pt without one). 0.6 em is wider than the
#' average character of the body and code fonts (about 0.5 em), so the
#' estimate errs towards more lines.
#'
#' @param tr A `w:tr` node.
#' @param grid The widths of the grid columns of the table, in twips.
#' @return The number of lines, a whole number.
#' @keywords internal
#' @noRd
lss_row_lines <- function(tr, grid, ns) {
  tcs <- xml2::xml_find_all(tr, "w:tc", ns)
  if (length(tcs) == 0L) return(0)
  before <- xml2::xml_attr(
    xml2::xml_find_first(tr, "w:trPr/w:gridBefore", ns), "w:val", ns
  )
  span <- suppressWarnings(as.integer(xml2::xml_attr(
    xml2::xml_find_first(tcs, "w:tcPr/w:gridSpan", ns), "w:val", ns
  )))
  span[is.na(span)] <- 1L
  start <- 1L + (if (is.na(before)) 0L else as.integer(before)) +
    cumsum(c(0L, span[-length(span)]))
  margin <- function(tc, side) {
    v <- suppressWarnings(as.numeric(xml2::xml_attr(
      xml2::xml_find_first(tc, sprintf("w:tcPr/w:tcMar/w:%s", side), ns),
      "w:w", ns
    )))
    if (is.na(v)) 0 else v
  }
  lines <- vapply(seq_along(tcs), function(k) {
    cols <- seq.int(start[k], length.out = span[k])
    cols <- cols[cols <= length(grid)]
    tc <- tcs[[k]]
    # The width of the text, in points (20 twips each).
    width <- (sum(grid[cols]) - margin(tc, "left") - margin(tc, "right") -
                margin(tc, "start") - margin(tc, "end")) / 20
    width <- max(width, 18)
    paras <- xml2::xml_find_all(tc, ".//w:p", ns)
    sum(vapply(paras, function(p) {
      sz <- suppressWarnings(as.numeric(xml2::xml_attr(
        xml2::xml_find_all(p, ".//w:r/w:rPr/w:sz", ns), "w:val", ns
      )))
      size <- if (any(!is.na(sz))) max(sz, na.rm = TRUE) / 2 else 11
      # The text of the paragraph, with a mark at each line break.
      bits <- xml2::xml_find_all(p, ".//w:r/w:t | .//w:r/w:br", ns)
      text <- paste(ifelse(xml2::xml_name(bits) == "br", "\n",
                           xml2::xml_text(bits)), collapse = "")
      parts <- strsplit(text, "\n", fixed = TRUE)[[1L]]
      if (length(parts) == 0L) parts <- ""
      if (endsWith(text, "\n")) parts <- c(parts, "")
      sum(pmax(1, ceiling(nchar(parts) * 0.6 * size / width)))
    }, numeric(1)))
  }, numeric(1))
  max(lines)
}
