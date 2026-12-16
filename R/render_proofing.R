# The languages of the full documentation, declared to Word.
#
# render_documentation() shows up to four languages side by side, mostly in
# flextable tables, whose chunks cannot carry a language of their own. The
# tag of the first language goes into styles.xml, for the whole document. A
# table that holds another language, or the chrome in a language other than
# the first, is marked when it is built (lss_proofing_mark()), and the marks
# are applied to the runs of its cells once the body is complete
# (lss_apply_proofing()). A paragraph declares the language of its runs
# itself (lss_proofing_run()).

#' The language tags of the document, one per language
#'
#' Each language derives its tag from its code (`lss_q_proofing_lang()`:
#' `fr` gives `fr-FR`, `de-CH` stays), unless `proofing_lang` gives it. A
#' named vector gives the tags by language code; the languages it does not
#' name keep their derived tag. A tag without a name is accepted for a
#' document in one language only: in a document of several languages its
#' language would depend on their order, which the caller may not have
#' set. Each tag is a language tag as `render_questionnaire()` accepts one.
#'
#' @param proofing_lang `NULL`, a named character vector of language tags,
#'   or one tag for a document in one language.
#' @param langs The language codes of the document, in order.
#' @return An unnamed character vector, one tag per language of `langs`.
#' @keywords internal
#' @noRd
lss_proofing_tags <- function(proofing_lang, langs) {
  tags <- vapply(langs, lss_q_proofing_lang, character(1),
                 USE.NAMES = FALSE)
  if (is.null(proofing_lang)) {
    return(tags)
  }
  if (!is.character(proofing_lang) || length(proofing_lang) == 0L ||
      anyNA(proofing_lang) ||
      !all(grepl("^[A-Za-z]{2,3}(-[A-Za-z0-9]{1,8})*$", proofing_lang))) {
    lssdoc_abort(
      paste("{.arg proofing_lang} must be {.code NULL} or language tags",
            "such as {.val fr-CH}."),
      class = "lssdoc_bad_proofing_lang"
    )
  }
  keys <- names(proofing_lang)
  if (is.null(keys)) {
    if (length(proofing_lang) != 1L || length(langs) != 1L) {
      lssdoc_abort(
        c(
          paste("{.arg proofing_lang} must name the language of each tag,",
                "as in {.code c(fr = \"fr-CH\", de = \"de-CH\")}."),
          "i" = "Only a document in one language takes a tag without a name."
        ),
        class = "lssdoc_bad_proofing_lang"
      )
    }
    return(unname(proofing_lang))
  }
  if (any(!nzchar(keys)) || anyDuplicated(keys) > 0L ||
      !all(keys %in% langs)) {
    lssdoc_abort(
      paste("Each name of {.arg proofing_lang} must be a language of the",
            "document, once: {.val {langs}}."),
      class = "lssdoc_bad_proofing_lang"
    )
  }
  tags[match(keys, langs)] <- unname(proofing_lang)
  tags
}

#' The tag a run declares, or `NULL` when it needs none
#'
#' `role` names the language of a text. A language code of the document
#' (`names(theme$lang_tags)`) gives its tag. `"chrome"`, the labels lssdoc
#' adds, gives the tag of the language of the document that the chrome
#' language names (its primary subtag), so that a German chrome follows
#' German content declared `de-CH`, else the tag of `lss_q_chrome_tag()`.
#' Any other code, a text
#' lssdoc writes in that language (the messages of the audit, in English),
#' gives the tag that function derives for it. `NULL` for `""`, for the tag
#' of the first language, which `styles.xml` declares for the whole
#' document, and when the theme declares no language.
#'
#' @keywords internal
#' @noRd
lss_proofing_tag <- function(theme, role) {
  tags <- theme$lang_tags
  if (is.null(tags) || is.null(role) || !nzchar(role)) return(NULL)
  tag <- if (identical(role, "chrome")) {
    if (is.null(theme$chrome_lang)) return(NULL)
    same <- which(tolower(sub("-.*$", "", names(tags))) == theme$chrome_lang)
    if (length(same)) {
      tags[[same[1]]]
    } else {
      lss_q_chrome_tag(theme$chrome_lang, tags[[1]])
    }
  } else if (role %in% names(tags)) {
    tags[[role]]
  } else {
    lss_q_chrome_tag(role, tags[[1]])
  }
  if (is.null(tag) || identical(tag, tags[[1]])) NULL else tag
}

#' An officer run that declares the language of `role`
#'
#' The run as it is when `lss_proofing_tag()` gives no tag. Otherwise the
#' run gets the class `lssdoc_lang_run`, whose `to_wml()` method writes the
#' tag into its properties. Works on `officer::ftext()` and on
#' `officer::hyperlink_ftext()`.
#'
#' @keywords internal
#' @noRd
lss_proofing_run <- function(run, theme, role = "chrome") {
  tag <- lss_proofing_tag(theme, role)
  if (is.null(tag)) return(run)
  run$lang <- tag
  class(run) <- c("lssdoc_lang_run", class(run))
  run
}

#' Mark a table with the language of each of its columns
#'
#' `body` gives, for each column of `ft`, the role of the text of its cells
#' in the body and footer rows (see `lss_proofing_tag()`), `"code"` for a
#' column of codes, which Word should not check, or `""` for none. `header`
#' gives the same for the header rows. Every cell of the body rows
#' `chrome_rows` (numbered within the body) reads in the chrome language:
#' a sentence of the chrome across the language columns.
#'
#' flextable writes no `w:lang` on a run. The roles, resolved to tags, go
#' into the alternative text of the table (`w:tblDescription`), which
#' `lss_apply_proofing()` reads, applies to the runs and removes before the
#' file is written. The property is set directly, since
#' `flextable::set_table_properties()` would reset the others. A table
#' that needs no tag is left unmarked.
#'
#' @keywords internal
#' @noRd
lss_proofing_mark <- function(ft, theme, body, header = body,
                              chrome_rows = integer(0)) {
  if (is.null(theme$lang_tags)) return(ft)
  resolve <- function(roles) {
    vapply(roles, function(role) {
      if (identical(role, "code")) return("!")
      tag <- lss_proofing_tag(theme, role)
      if (is.null(tag)) "-" else tag
    }, character(1), USE.NAMES = FALSE)
  }
  head_tags <- resolve(header)
  body_tags <- resolve(body)
  chrome <- lss_proofing_tag(theme, "chrome")
  if (is.null(chrome)) chrome_rows <- integer(0)
  if (all(c(head_tags, body_tags) == "-") && length(chrome_rows) == 0L) {
    return(ft)
  }
  ft$properties$word_description <- paste(
    "lssdoc-lang", flextable::nrow_part(ft, "header"),
    paste(head_tags, collapse = ","), paste(body_tags, collapse = ","),
    if (length(chrome_rows)) paste(chrome_rows, collapse = ",") else "-",
    if (is.null(chrome)) "-" else chrome,
    sep = "|"
  )
  ft
}

#' Mark a table with the language of each of its cells, row by row
#'
#' For a table whose language changes from row to row within a column, as
#' the blocks of the Word form (`write_form_docx()`), where the value cell
#' of a row holds one content language, a code or a word of the chrome.
#' `roles` is a list with one element per row of the table, header rows
#' first, each a vector giving the role of each column (see
#' `lss_proofing_mark()`: a language code, `"chrome"`, `"code"` or `""`).
#' The resolved tags go into the alternative text of the table with the
#' prefix `lssdoc-lang-rows`, which `lss_apply_proofing()` reads. A table
#' that needs no tag is left unmarked.
#'
#' @keywords internal
#' @noRd
lss_proofing_mark_rows <- function(ft, theme, roles) {
  if (is.null(theme$lang_tags)) return(ft)
  rows <- vapply(roles, function(row) {
    tags <- vapply(row, function(role) {
      if (identical(role, "code")) return("!")
      tag <- lss_proofing_tag(theme, role)
      if (is.null(tag)) "-" else tag
    }, character(1), USE.NAMES = FALSE)
    paste(tags, collapse = ",")
  }, character(1))
  if (all(grepl("^[-,]*$", rows))) return(ft)
  ft$properties$word_description <- paste0(
    "lssdoc-lang-rows|", paste(rows, collapse = "/")
  )
  ft
}

#' Declare the languages of the document on the runs of its body
#'
#' Reads the mark of each table (`lss_proofing_mark()`). Every run of a
#' cell takes the tag of the column where the cell starts: a cell that
#' spans several columns (`w:gridSpan`) takes the tag of its first column.
#' The cells of a chrome row take the tag of the chrome, and a column of
#' codes gets `w:noProof`. A table marked row by row
#' (`lss_proofing_mark_rows()`) gives the tags of each row itself. The mark
#' is then removed. Last, every run of the
#' body set in the code font (`theme$font_code`: the variable names, the
#' expressions) gets `w:noProof`, so that Word checks it in no language,
#' unless the code font is the body font. The body is changed in place.
#'
#' @keywords internal
#' @noRd
lss_apply_proofing <- function(doc, theme) {
  ns <- c(w = "http://schemas.openxmlformats.org/wordprocessingml/2006/main")
  body <- officer::docx_body_xml(doc)
  split <- function(x) strsplit(x, ",", fixed = TRUE)[[1]]
  marks <- xml2::xml_find_all(body, "//w:tbl/w:tblPr/w:tblDescription", ns)
  for (mark in marks) {
    value <- xml2::xml_attr(mark, "w:val", ns)
    if (is.na(value)) next
    by_row <- startsWith(value, "lssdoc-lang-rows|")
    if (!by_row && !startsWith(value, "lssdoc-lang|")) next
    f <- strsplit(value, "|", fixed = TRUE)[[1]]
    if (by_row) {
      row_tags <- lapply(strsplit(f[2], "/", fixed = TRUE)[[1]], split)
    } else {
      n_head <- as.integer(f[2])
      head_tags <- split(f[3])
      body_tags <- split(f[4])
      chrome_rows <- if (identical(f[5], "-")) integer(0) else {
        as.integer(split(f[5]))
      }
      chrome_tags <- rep(f[6], length(body_tags))
    }
    trs <- xml2::xml_find_all(xml2::xml_parent(xml2::xml_parent(mark)),
                              "w:tr", ns)
    for (r in seq_along(trs)) {
      tags <- if (by_row) {
        if (r <= length(row_tags)) row_tags[[r]] else character(0)
      } else if (r <= n_head) {
        head_tags
      } else if ((r - n_head) %in% chrome_rows) {
        chrome_tags
      } else {
        body_tags
      }
      tcs <- xml2::xml_find_all(trs[[r]], "w:tc", ns)
      before <- xml2::xml_attr(
        xml2::xml_find_first(trs[[r]], "w:trPr/w:gridBefore", ns), "w:val", ns
      )
      span <- xml2::xml_attr(
        xml2::xml_find_first(tcs, "w:tcPr/w:gridSpan", ns), "w:val", ns
      )
      span <- suppressWarnings(as.integer(span))
      span[is.na(span)] <- 1L
      # The grid column where each cell starts.
      col <- 1L + if (is.na(before)) 0L else as.integer(before)
      col <- col + cumsum(c(0L, span[-length(span)]))
      for (k in seq_along(tcs)) {
        tag <- if (col[k] <= length(tags)) tags[[col[k]]] else "-"
        if (!identical(tag, "-")) {
          lss_proofing_set(xml2::xml_find_all(tcs[[k]], ".//w:r", ns), tag, ns)
        }
      }
    }
    xml2::xml_remove(mark)
  }
  if (!identical(theme$font_code, theme$font_body)) {
    fonts <- xml2::xml_find_all(body, "//w:r/w:rPr/w:rFonts", ns)
    code <- xml2::xml_attr(fonts, "w:ascii", ns) %in% theme$font_code
    lss_proofing_set(xml2::xml_parent(xml2::xml_parent(fonts[code])), "!",
                     ns)
  }
  invisible(doc)
}

#' Give runs a language tag, or `w:noProof` for `"!"`
#'
#' `runs` is a node set of `w:r`. The element goes into the `w:rPr` of each
#' run, created when the run has none, before the first child that the
#' schema (`CT_RPr`) puts after it: `w:noProof` before `w:u`, `w:sz` and
#' `w:color`, `w:lang` after the elements officer writes. officer writes
#' those in an order of its own (`rFonts i b u strike sz szCs color`),
#' which Word opens; they are left as they are. A `w:lang` already there
#' is replaced; a `w:noProof` already there is kept.
#'
#' @keywords internal
#' @noRd
lss_proofing_set <- function(runs, tag, ns) {
  if (length(runs) == 0L) return(invisible(runs))
  node <- function(x) {
    xml2::read_xml(sprintf("<w:%s xmlns:w=\"%s\"/>", x, ns[["w"]]))
  }
  absent <- function(nodes) vapply(nodes, inherits, NA, "xml_missing")
  rpr <- xml2::xml_find_first(runs, "w:rPr", ns)
  none <- absent(rpr)
  if (any(none)) {
    empty <- node("rPr")
    for (k in which(none)) {
      xml2::xml_add_child(runs[[k]], empty, .where = 0L)
    }
    rpr <- xml2::xml_find_first(runs, "w:rPr", ns)
  }
  if (identical(tag, "!")) {
    rpr <- rpr[absent(xml2::xml_find_first(rpr, "w:noProof", ns))]
    name <- "noProof"
    add <- node(name)
  } else {
    xml2::xml_remove(xml2::xml_find_all(rpr, "w:lang", ns))
    name <- "lang"
    add <- node(sprintf("lang w:val=\"%s\"", tag))
  }
  rank <- match(name, lss_rpr_order)
  for (k in seq_along(rpr)) {
    kids <- xml2::xml_children(rpr[[k]])
    later <- which(match(xml2::xml_name(kids), lss_rpr_order) > rank)
    if (length(later)) {
      xml2::xml_add_sibling(kids[[later[1]]], add, .where = "before")
    } else {
      xml2::xml_add_child(rpr[[k]], add)
    }
  }
  invisible(runs)
}

#' The children of `w:rPr`, in the order of the schema (`CT_RPr`)
#'
#' @keywords internal
#' @noRd
lss_rpr_order <- c(
  "rStyle", "rFonts", "b", "bCs", "i", "iCs", "caps", "smallCaps", "strike",
  "dstrike", "outline", "shadow", "emboss", "imprint", "noProof",
  "snapToGrid", "vanish", "webHidden", "color", "spacing", "w", "kern",
  "position", "sz", "szCs", "highlight", "u", "effect", "bdr", "shd",
  "fitText", "vertAlign", "rtl", "cs", "em", "lang", "eastAsianLayout",
  "specVanish", "oMath"
)
