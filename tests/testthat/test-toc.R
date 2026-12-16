# The table of contents of render_documentation(): the question numbers after
# each group, and no internal link that leads nowhere.

toc_w <- c(w = "http://schemas.openxmlformats.org/wordprocessingml/2006/main")

# Render quietly (render_documentation() unless `fun` says otherwise) and
# return the body XML of the document. officer writes an
# internal link as a relationship whose target is "#<bookmark>": the target
# is copied onto the link as w:anchor, the attribute Word itself uses, so the
# checks below read one attribute.
toc_render <- function(lss, ..., fun = render_documentation) {
  out <- tempfile(fileext = ".docx")
  dir <- tempfile()
  on.exit(unlink(c(out, dir), recursive = TRUE), add = TRUE)
  suppressMessages(suppressWarnings(
    fun(lss, out, chrome_lang = "en", ...)
  ))
  utils::unzip(out, exdir = dir)
  doc <- xml2::read_xml(file.path(dir, "word", "document.xml"))
  rels <- xml2::xml_ns_strip(xml2::read_xml(
    file.path(dir, "word", "_rels", "document.xml.rels")
  ))
  rel <- xml2::xml_find_all(rels, "//Relationship")
  target <- stats::setNames(xml2::xml_attr(rel, "Target"),
                            xml2::xml_attr(rel, "Id"))
  for (h in xml2::xml_find_all(doc, "//w:hyperlink[@r:id]", toc_w_r)) {
    t <- target[[xml2::xml_attr(h, "r:id", toc_w_r)]]
    if (startsWith(t, "#")) {
      xml2::xml_set_attr(h, "w:anchor", substring(t, 2), ns = toc_w)
    }
  }
  doc
}

# The same, of the demo survey rendered once per set of arguments for the
# whole run (demo_docx(), helper-fixtures.R): the render is copied, so the
# copy is what toc_render() deletes.
toc_demo <- function(...) {
  toc_render(NULL, ..., fun = function(lss, out, ...) {
    file.copy(demo_docx(...), out)
  })
}

toc_w_r <- c(
  toc_w,
  r = "http://schemas.openxmlformats.org/officeDocument/2006/relationships"
)

# One row per group entry of the table of contents: its anchor, the text of
# the link and the text that follows the link in the same paragraph.
toc_groups <- function(doc) {
  links <- xml2::xml_find_all(
    doc, "//w:hyperlink[starts-with(@w:anchor, 'lssdoc_group_')]", toc_w
  )
  data.frame(
    anchor = xml2::xml_attr(links, "w:anchor", toc_w),
    name = xml2::xml_text(links),
    range = vapply(links, function(l) {
      paste(xml2::xml_text(xml2::xml_find_all(
        xml2::xml_parent(l), "w:r/w:t", toc_w
      )), collapse = "")
    }, ""),
    stringsAsFactors = FALSE
  )
}

# The small survey with its last question turned into a text display: the
# second group then holds no numbered question.
toc_small_lss <- function() {
  lss <- small_lss(c("en", "fr"))
  last <- lss_model(lss)$groups[[2]]$questions
  qids <- vapply(last, function(q) as.character(q$qid), "")
  lss$questions$type[lss$questions$qid %in% qids] <- "X"
  lss
}

test_that("the TOC gives the question numbers after each group, out of the link", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  lss <- demo_lss()
  for (tpl in c("cards", "table")) {
    doc <- toc_demo(template = tpl)
    g <- toc_groups(doc)
    expect_identical(nrow(g), 6L, info = tpl)
    expect_identical(g$anchor[1], "lssdoc_group_1", info = tpl)
    expect_identical(g$range[1], "questions 1 to 10", info = tpl)
    expect_false(any(grepl("question", g$name, fixed = TRUE)), info = tpl)
    # The range is a muted run after a tab, not part of the hyperlink.
    p <- xml2::xml_parent(xml2::xml_find_first(
      doc, "//w:hyperlink[@w:anchor='lssdoc_group_1']", toc_w
    ))
    expect_false(inherits(xml2::xml_find_first(p, "w:r/w:tab", toc_w),
                          "xml_missing"))
    expect_length(xml2::xml_find_all(p, "w:hyperlink//w:tab", toc_w), 0L)
  }
  # A group without a numbered question carries no range; one with a
  # single question says "question".
  doc <- toc_render(toc_small_lss(), template = "cards")
  g <- toc_groups(doc)
  expect_identical(g$range, c("questions 1 to 2", ""))
  p <- xml2::xml_parent(xml2::xml_find_first(
    doc, "//w:hyperlink[@w:anchor='lssdoc_group_2']", toc_w
  ))
  expect_length(xml2::xml_find_all(p, "w:r", toc_w), 0L)
})

test_that("every internal link points to one bookmark, in every layout", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  lss <- small_lss(c("en", "fr"))
  for (tpl in c("cards", "table")) {
    for (sg in c(TRUE, FALSE)) {
      info <- sprintf("template = %s, show_groups = %s", tpl, sg)
      doc <- toc_render(lss, template = tpl, show_groups = sg)
      anchors <- xml2::xml_attr(
        xml2::xml_find_all(doc, "//w:hyperlink[@w:anchor]", toc_w),
        "w:anchor", toc_w
      )
      marks <- xml2::xml_attr(
        xml2::xml_find_all(doc, "//w:bookmarkStart", toc_w), "w:name", toc_w
      )
      expect_gt(length(anchors), 0L)
      expect_identical(setdiff(anchors, marks), character(0), info = info)
      expect_identical(anyDuplicated(marks), 0L, info = info)
      ids <- xml2::xml_attr(
        xml2::xml_find_all(doc, "//w:bookmarkStart", toc_w), "w:id", toc_w
      )
      expect_identical(anyDuplicated(ids), 0L, info = info)
      expect_identical(any(grepl("^lssdoc_group_", anchors)), sg, info = info)
    }
  }
})

test_that("the table template bookmarks each group on its own row", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  lss <- demo_lss()
  doc <- toc_demo(template = "table")
  marks <- xml2::xml_find_all(
    doc, "//w:tbl//w:bookmarkStart[starts-with(@w:name, 'lssdoc_group_')]",
    toc_w
  )
  expect_length(marks, 6L)
  names <- toc_groups(doc)$name
  for (i in seq_along(marks)) {
    expect_identical(xml2::xml_attr(marks[[i]], "w:name", toc_w),
                     sprintf("lssdoc_group_%d", i))
    row <- xml2::xml_find_first(marks[[i]], "ancestor::w:tr[1]", toc_w)
    # The row prints the name as written, with no number in front.
    expect_true(startsWith(xml2::xml_text(row), paste0("Group", names[i])))
    # Start and end in the first paragraph of the row.
    p <- xml2::xml_find_first(row, ".//w:p", toc_w)
    id <- xml2::xml_attr(marks[[i]], "w:id", toc_w)
    expect_identical(xml2::xml_parent(marks[[i]]), p)
    expect_false(inherits(xml2::xml_find_first(
      p, sprintf("w:bookmarkEnd[@w:id='%s']", id), toc_w
    ), "xml_missing"))
  }
  # No bookmark in the header row.
  expect_length(xml2::xml_find_all(
    doc, "//w:tr[w:trPr/w:tblHeader]//w:bookmarkStart", toc_w
  ), 0L)
})

test_that("show_groups = FALSE lists no group in the table of contents", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  lss <- small_lss(c("en", "fr"))
  for (tpl in c("cards", "table")) {
    doc <- toc_render(lss, template = tpl, show_groups = FALSE)
    toc <- xml2::xml_find_all(doc, "//w:p[w:hyperlink]", toc_w)
    text <- vapply(toc, xml2::xml_text, "")
    expect_true("Questionnaire" %in% text, info = tpl)
    model <- lss_model(lss)
    gnames <- vapply(model$groups, function(g) g$names[["en"]], "")
    expect_false(any(text %in% gnames), info = tpl)
    expect_identical(nrow(toc_groups(doc)), 0L, info = tpl)
  }
})

test_that("lss_render_toc() computes the numbers when none are given", {
  skip_if_not_installed("officer")
  lss <- small_lss(c("en", "fr"))
  model <- lss_model(lss)
  theme <- lss_render_theme()
  theme$chrome <- lss_chrome_strings("en")
  body <- officer::docx_body_xml(
    lss_render_toc(officer::read_docx(), model, theme)
  )
  runs <- xml2::xml_text(xml2::xml_find_all(
    body, "//w:p[w:r/w:tab]/w:r[last()]/w:t", toc_w
  ))
  expect_identical(runs, c("questions 1 to 2", "question 3"))
  # A group without a name in the first language takes its name in the
  # next one, and is named after its id when no language has one.
  nameless <- model
  nameless$groups[[1]]$names[[model$languages[1]]] <- ""
  body <- officer::docx_body_xml(
    lss_render_toc(officer::read_docx(), nameless, theme)
  )
  links <- xml2::xml_text(xml2::xml_find_all(body, "//w:hyperlink", toc_w))
  expect_true(model$groups[[1]]$names[[model$languages[2]]] %in% links)
  nameless$groups[[1]]$names[[model$languages[2]]] <- ""
  body <- officer::docx_body_xml(
    lss_render_toc(officer::read_docx(), nameless, theme)
  )
  links <- xml2::xml_text(xml2::xml_find_all(body, "//w:hyperlink", toc_w))
  expect_true(paste0("Group ", model$groups[[1]]$gid) %in% links)
  # Without the groups, the questionnaire entry alone.
  body <- officer::docx_body_xml(
    lss_render_toc(officer::read_docx(), model, theme, show_groups = FALSE)
  )
  expect_length(xml2::xml_find_all(body, "//w:p[w:hyperlink]", toc_w), 1L)
})

# Each entry of the table of contents that ends with a page number: the
# anchor of its link, the bookmark of its PAGEREF field, whether the field
# follows a tab, whether its runs are out of proofing, and the right tab
# stops of the paragraph with their leader.
toc_pages <- function(doc) {
  instr <- xml2::xml_find_all(
    doc, "//w:instrText[starts-with(normalize-space(.), 'PAGEREF')]", toc_w
  )
  do.call(rbind, lapply(instr, function(it) {
    r <- xml2::xml_parent(it)
    p <- xml2::xml_parent(r)
    begin <- xml2::xml_find_first(r, "preceding-sibling::w:r[1]", toc_w)
    end <- xml2::xml_find_first(r, "following-sibling::w:r[1]", toc_w)
    runs <- list(begin, r, end)
    right <- xml2::xml_find_all(p, "w:pPr/w:tabs/w:tab[@w:val='right']", toc_w)
    data.frame(
      anchor = xml2::xml_attr(
        xml2::xml_find_first(p, "w:hyperlink", toc_w), "w:anchor", toc_w
      ),
      bookmark = sub("^\\s*PAGEREF (\\S+) \\\\h\\s*$", "\\1",
                     xml2::xml_text(it)),
      after_tab = !inherits(xml2::xml_find_first(
        begin, "preceding-sibling::w:r[1]/w:tab", toc_w
      ), "xml_missing"),
      field = identical(
        vapply(runs, function(x) {
          xml2::xml_attr(xml2::xml_find_first(x, "w:fldChar", toc_w),
                         "w:fldCharType", toc_w)
        }, ""),
        c("begin", NA, "end")
      ),
      noproof = all(vapply(runs, function(x) {
        !inherits(xml2::xml_find_first(x, "w:rPr/w:noProof", toc_w),
                  "xml_missing")
      }, NA)),
      right_tabs = length(right),
      leader = paste(xml2::xml_attr(right, "w:leader", toc_w), collapse = ","),
      pos = paste(xml2::xml_attr(right, "w:pos", toc_w), collapse = ","),
      stringsAsFactors = FALSE
    )
  }))
}

# The width of the text block, in twips, from the section of the body.
toc_text_width <- function(doc) {
  attr <- function(x, a) {
    as.numeric(xml2::xml_attr(xml2::xml_find_first(
      doc, paste0("//w:body/w:sectPr/", x), toc_w
    ), a, toc_w))
  }
  attr("w:pgSz", "w:w") - attr("w:pgMar", "w:left") - attr("w:pgMar", "w:right")
}

test_that("toc_page_numbers ends every entry with its page number", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  lss <- demo_lss()
  check <- function(doc, info) {
    pages <- toc_pages(doc)
    # One field per entry of the table of contents, which is every
    # paragraph with an internal link.
    entries <- xml2::xml_find_all(doc, "//w:p[w:hyperlink[@w:anchor]]", toc_w)
    expect_identical(nrow(pages), length(entries), info = info)
    expect_gt(nrow(pages), 6L)
    expect_identical(pages$bookmark, pages$anchor, info = info)
    marks <- xml2::xml_attr(
      xml2::xml_find_all(doc, "//w:bookmarkStart", toc_w), "w:name", toc_w
    )
    expect_true(all(pages$bookmark %in% marks), info = info)
    expect_true(all(pages$after_tab), info = info)
    expect_true(all(pages$field), info = info)
    expect_true(all(pages$noproof), info = info)
    expect_true(all(pages$right_tabs == 1L), info = info)
    expect_true(all(pages$leader == "dot"), info = info)
    # At the right edge of the text block: the theme's content width, which
    # rounds the page down by a few twips, as the right tab of the footer.
    gap <- toc_text_width(doc) - as.numeric(pages$pos)
    expect_true(all(gap >= 0 & gap <= 30), info = info)
    pages
  }
  for (tpl in c("cards", "table")) {
    doc <- toc_render(lss, template = tpl, toc_page_numbers = TRUE)
    pages <- check(doc, tpl)
    expect_true("lssdoc_group_1" %in% pages$bookmark, info = tpl)
    # The question numbers stay where they are, before the page number.
    expect_identical(toc_groups(doc)$range[1], "questions 1 to 10", info = tpl)
  }
  doc <- toc_render(lss, toc_page_numbers = TRUE, fun = render_questionnaire)
  check(doc, "questionnaire")
  # Without the option, no page number.
  for (fun in list(render_documentation, render_questionnaire)) {
    doc <- if (identical(fun, render_documentation)) {
      toc_demo()
    } else {
      toc_render(lss, fun = fun)
    }
    expect_length(xml2::xml_find_all(doc, "//w:instrText[contains(., 'PAGEREF')]",
                                     toc_w), 0L)
    expect_length(xml2::xml_find_all(doc, "//w:tab[@w:leader='dot']", toc_w),
                  0L)
  }
})

test_that("toc_page_numbers takes TRUE or FALSE", {
  lss <- small_lss("en")
  for (bad in list("yes", NA, c(TRUE, FALSE), 1L)) {
    expect_error(
      render_documentation(lss, tempfile(fileext = ".docx"),
                           toc_page_numbers = bad),
      class = "lssdoc_bad_flag"
    )
    expect_error(
      suppressMessages(render_questionnaire(
        lss, tempfile(fileext = ".docx"), toc_page_numbers = bad
      )),
      class = "lssdoc_bad_flag"
    )
  }
})

test_that("toc_page_numbers asks Word to update the fields on opening", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  lss <- small_lss()
  settings <- function(fun, ...) {
    out <- tempfile(fileext = ".docx")
    dir <- tempfile()
    on.exit(unlink(c(out, dir), recursive = TRUE), add = TRUE)
    suppressMessages(suppressWarnings(fun(lss, out, ...)))
    utils::unzip(out, files = "word/settings.xml", exdir = dir)
    paste(readLines(file.path(dir, "word", "settings.xml"), warn = FALSE),
          collapse = "")
  }
  asked <- "<w:updateFields w:val=\"true\"/>"
  for (fun in list(render_documentation, render_questionnaire)) {
    expect_match(settings(fun, toc_page_numbers = TRUE), asked, fixed = TRUE)
  }
  # The questionnaire has no field in its body without the option.
  expect_no_match(settings(render_questionnaire), "updateFields", fixed = TRUE)
})
