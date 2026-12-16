#' Render the documentation of a LimeSurvey questionnaire to Word or PDF
#'
#' Build a professional questionnaire document from a LimeSurvey survey,
#' displaying up to four languages side by side. Each question becomes a
#' compact `flextable` with a meta header (variable code, type, mandatory,
#' filter) shown once, a row that names the language of each column when
#' there are several, the question text per language, and the subquestion
#' or answer-option rows underneath -- codes on the left, labels per
#' language on the right. Headings, a metadata cover page, an optional
#' table of contents, and an optional audit summary tie the document
#' together. Rendering uses the suggested packages \pkg{officer} and
#' \pkg{flextable}; both must be installed.
#'
#' @param input Either a path to a `.lss` file (character string) or a
#'   pre-parsed `lss` object returned by [read_lss()]. Passing a path
#'   parses it on the fly. Passing an `lss` object avoids re-parsing
#'   when the same survey is rendered with different options (e.g.
#'   multiple language subsets) in the same session.
#' @param output Character. Path to the file to create. The extension
#'   determines the output format: `.docx` writes a Word document
#'   directly, `.pdf` writes a Word document into a temporary location
#'   and converts it locally via LibreOffice (or Word, on Windows).
#'   Any other extension is rejected with `lssdoc_bad_output_ext`.
#' @param languages Character vector of language codes to display,
#'   **in the order they will appear as columns**. `NULL` (default)
#'   keeps all languages found in the `.lss` file in the order of the
#'   `<languages>` section. Acts both as a subset filter and an
#'   ordering: e.g. `c("en", "fr")` puts English first, `c("fr", "en")`
#'   puts French first. The heading of a group in the cards layout and
#'   its entry in the table of contents print its name in the first of
#'   these languages that has one. Requesting a language absent from
#'   the survey is an error (`lssdoc_unknown_language`).
#' @param template Output style. One of `"cards"` (the default) or
#'   `"table"`.
#'   * `"cards"` renders one detached pair of tables per item (meta
#'     table + item table), stacked vertically, with content
#'     languages displayed side-by-side in the item table.
#'   * `"table"` renders a single dense table covering the whole
#'     document: every variable is one tinted Question row carrying
#'     `No | Variable | Type | Mand. | Filter`, followed by one or
#'     more white Value rows. Group banners (and a group's
#'     description, when the author wrote one) become section rows;
#'     the column header repeats on every page. The body font
#'     steps down for three or four languages so the columns stay
#'     within the portrait content width.
#' @param layout Reserved for future use. Currently `"auto"` only.
#' @param show_audit Logical. If `TRUE` (default), the document has an
#'   audit section near the top: the findings of [audit_lss()] in a table.
#'   The section is left out when the audit finds nothing. `FALSE` skips
#'   the audit.
#' @param show_help Logical. If `TRUE` (default), include question
#'   help texts under the question text. A help text stored on a
#'   subquestion is not printed: LimeSurvey 7.14.0 has no field for it
#'   in its question editor and does not show it to the respondent. It
#'   stays in the `question_l10ns` table of the `lss` object.
#' @param show_attrs Character vector: the question attributes to print
#'   under the question text, for the questions that have them. A name is
#'   an attribute as LimeSurvey stores it, or one of two families.
#'   * `"prefix"`, `"suffix"`: the text shown before and after an input
#'     field, in each language.
#'   * `"equation"`: the formula of a computed question.
#'   * `"validation"`: the rules LimeSurvey checks on an answer. They are
#'     the validation equations (`em_validation_q`, `em_validation_sq`),
#'     the regular expression (`preg`), the bounds of a number, of a
#'     typed cell of an array of numbers, of a sum, of the number of
#'     answers, of a date and of the files of an upload, the maximum
#'     length, and switches such as `num_value_int_only`. They
#'     share one row, with a line per rule. The message of a validation
#'     equation (`em_validation_q_tip`, `em_validation_sq_tip`) has its
#'     own row. It is printed only when the equation is set, because
#'     LimeSurvey does not show it otherwise.
#'   * `"time_limit"`: the time limit of a question, what happens when
#'     time is up, and the messages the respondent reads.
#'
#'   A rule can also be named by itself (`"max_answers"`). Any other name
#'   is read as an attribute, and its value is printed under that name.
#'   `"other_replace_text"` has no effect: the label of an "Other" option
#'   is always printed with that option. Pass `character(0)` to print no
#'   attribute.
#' @param show_technical_attrs Deprecated. The argument never had an
#'   effect. A call that passes it gets a warning of class
#'   `lssdoc_deprecated`, and the document is the same. The argument
#'   will be removed in a later version.
#' @param page_format Page format. One of `"auto"` (the default),
#'   `"A4-portrait"`, `"A4-landscape"`, or `"A3"`. `"auto"` is
#'   template-aware and never follows the language count (four languages
#'   fit on A4 portrait): the `"cards"` template gets A4 portrait, while
#'   the dense `"table"` template gets A4 landscape, which it needs to
#'   stay readable. Pass an explicit value to override; selecting a wider
#'   page makes every panel (meta table, item table, audit/quota tables
#'   and the dense table) expand automatically to fill the
#'   content width, in both templates.
#' @param show_toc Logical. If `TRUE` (default), include a table of
#'   contents: the sections of the document and the groups, each group
#'   with the numbers of its questions. It is skipped when the survey has
#'   fewer than two groups and lists no group when `show_groups` is
#'   `FALSE`. For per-variable navigation, use `show_index`.
#' @param show_index Logical. If `TRUE` (default), append a variable
#'   index at the end of the document listing every variable with the
#'   number of the card or row that holds it, sorted alphabetically.
#' @param show_quotas Logical. If `TRUE` (default), append a quotas
#'   section (after the end text, before the variable index) listing
#'   each sampling quota: its localized name, status (active, limit and
#'   action when full), the membership condition resolved to question
#'   codes and answer labels, and the localized "quota full" message.
#'   Skipped when the survey defines no quotas.
#' @param show_header_title Logical. If `TRUE` (default), show the
#'   survey title at the top right of every page (one line per
#'   displayed language, truncated to 80 characters). `FALSE` keeps
#'   only the `X/Y` page counter at the bottom right.
#' @param show_source Logical. If `TRUE` (default), show the
#'   **Source file** name and **Survey ID** rows in the cover
#'   metadata table. Pass `FALSE` to hide both (e.g. when sharing
#'   without exposing the LimeSurvey internals).
#' @param show_item_heading Logical. If `FALSE` (the default), the
#'   meta table starts each item directly, for a compact layout. If
#'   `TRUE`, a bold `"N. variable"` heading (`"28. variable"`, or
#'   `"28.1. variable"` for a subquestion) is added above each item
#'   for scroll-time navigation. An unnumbered item shows its variable
#'   alone.
#' @param show_language_header Logical or `NULL`. Whether each card of the
#'   `"cards"` template, each text block and the data protection and
#'   consent block open with a row that names the language of each
#'   column. `NULL`, the default, shows it when the document has more
#'   than one language.
#' @param show_raw_filter Logical. If `FALSE` (the default), the
#'   Filter cell shows only the human-readable form (e.g.
#'   `Q1 = 1`) -- editorial style, matching ESS / MOSAiCH /
#'   GESIS conventions. Set to `TRUE` to also surface the raw
#'   LimeSurvey relevance expression underneath in small italic
#'   gray (e.g. `!is_empty(Q1.NAOK) && (Q1.NAOK == 1)`), useful for
#'   QA cross-checks. The raw form is always shown when the plain
#'   form could not be simplified.
#' @param show_groups Logical. If `TRUE` (default), show the group
#'   banners (cards layout) or group rows (table layout). The name of
#'   a group is printed as written in LimeSurvey. In the cards layout,
#'   a document in several languages gives the name in each language
#'   under the banner. Pass `FALSE` to flatten the document into a
#'   single sequence of items with no section breaks (useful when
#'   groups exist only as internal organization). The table of
#'   contents then lists no group.
#' @param show_group_description Logical. If `TRUE` (default), the
#'   description of a group is printed under its heading: it is the text
#'   LimeSurvey shows respondents under the group title. `FALSE` leaves
#'   it out. In the `"table"` template the description belongs to the
#'   group rows, so `show_groups = FALSE` leaves it out as well.
#' @param show_welcome Logical. If `TRUE` (default), include the
#'   survey's multilingual welcome text (`surveyls_welcometext`) as
#'   a side-by-side block (cards) or embedded row (table).
#' @param show_endtext Logical. If `TRUE` (default), include the
#'   survey's multilingual end text (`surveyls_endtext`). Same
#'   treatment as `show_welcome`.
#' @param show_description Logical. If `TRUE` (default), include the
#'   survey's multilingual description (`surveyls_description`) --
#'   the "what this survey is about" intro that LimeSurvey shows
#'   above the welcome text on the landing page.
#' @param show_consent Logical. If `TRUE` (default), render a data
#'   protection and consent block in the front matter (before the
#'   welcome text): the survey's privacy policy notice
#'   (`surveyls_policy_notice`) and its consent checkbox label
#'   (`surveyls_policy_notice_label`), side by side across languages,
#'   with the checkbox drawn as an empty box. The message shown when
#'   the box is not ticked (`surveyls_policy_error`) follows when the
#'   survey has one. In a language without a label, LimeSurvey shows a
#'   sentence of its own, and the document reads "LimeSurvey's default
#'   text" after the box. The same goes for a language without a
#'   message when another language has one. The block is printed
#'   whenever the survey asks for consent (`showsurveypolicynotice` at 1
#'   or 2), even without a text of its own, and skipped when the survey
#'   turns the policy notice off.
#' @param show_privacy_settings Logical. If `FALSE` (the default),
#'   omit the survey-level privacy / tracking flags from the cover.
#'   Set to `TRUE` to print a row for each of `anonymized`,
#'   `allowsave`, `datestamp`, `ipaddr` and `refurl`, as an ethics
#'   committee submission may require. A setting the survey inherits
#'   (`I`) has no row, since the file does not say what applies.
#' @param show_admin_settings Logical. If `FALSE` (the default),
#'   omit the survey-level administrative settings. Set to `TRUE`
#'   to print the alias of the survey, its end URL and the description
#'   of that URL, each when the survey has it.
#' @param title Optional override of the survey title shown on the
#'   cover and the top-right header. `NULL` (default) uses the
#'   per-language titles from the `.lss` survey settings. Pass a
#'   single string to use the same title in every displayed
#'   language, or a named character vector keyed by language code
#'   (e.g. `c(fr = "Mon titre", de = "Mein Titel")`) for per-language
#'   overrides.
#' @param logo Optional path (character) to a PNG or JPEG image
#'   displayed at the top of the cover page. `NULL` (default) keeps
#'   the cover logo-free, matching the neutral style of
#'   survey-methodology references (ESS, MOSAiCH, Panel). The `.lss`
#'   file does not embed a logo, so this image must be supplied by
#'   the caller.
#' @param logo_width,logo_height Image dimensions in inches.
#'   Defaults `1.5` and `0.75`, tuned to a 2:1 logo. Resize or
#'   pre-crop your image to fit a different aspect ratio.
#' @param font Optional body font name (character). `NULL` (default)
#'   keeps Calibri, which is pre-installed on every recent Windows
#'   Office and metric-substituted with Carlito (OFL) on Mac and
#'   Linux LibreOffice, so column widths stay stable across
#'   platforms. Pass any string to override (e.g. `"Source Sans 3"`,
#'   `"IBM Plex Sans"`, or a corporate brand font); install the font
#'   on the machine that opens the document, otherwise the reader's
#'   application substitutes its own fallback face.
#' @param font_code Optional monospace font name (character) used
#'   for code-like content: the variable column in each meta table,
#'   the raw relevance expression under each filter cell, and the
#'   variable index entries. `NULL` (default) keeps Consolas; pass
#'   `"JetBrains Mono"` or `"IBM Plex Mono"` for sharper code style.
#' @param colors Optional named list of hex color overrides for the
#'   editorial petrol-blue palette. `NULL` (default) keeps the
#'   package palette intact. Accepted names: `"primary"` (group
#'   filets, headers text and item top borders), `"accent"`
#'   (hyperlinks, ORCID iD, URL auto-links, group under-line in
#'   cards), `"band"` (light header backgrounds), `"band_dark"`
#'   (the meta-table dark header in cards), `"zebra"` (the
#'   very-light tint on Question rows in the `table` template),
#'   `"grid"` (the 0.5 pt border color), `"text"`, `"muted"`. Each
#'   value must be a hex string (`"#XXXXXX"` or `"#XXX"`). Unknown
#'   keys are rejected (`lssdoc_bad_colors`). Useful for honoring an
#'   institutional brand: e.g.
#'   `colors = list(primary = "#5C9F1A", accent = "#7FA82E")`
#'   produces a LimeSurvey-green document.
#' @param authors Optional credit block for the questionnaire's
#'   designers, displayed on the cover page below the subtitle.
#'   Each author is shown centered on its own line as
#'   `Name -- Affiliation`; when an ORCID iD is provided, a smaller
#'   monospace line below shows `ORCID 0000-0000-0000-0000` as a
#'   hyperlink to `https://orcid.org/<id>`. Accepts:
#'   * `NULL` (default): no authorship block.
#'   * An **unnamed character vector** (`c("Jane Doe", "John Doe")`):
#'     each entry becomes a line with no affiliation.
#'   * A **named character vector**
#'     (`c("Jane Doe" = "HESAV")`): names are authors,
#'     values are affiliations. Use `""` to render an author without
#'     affiliation.
#'   * A **list of named lists** for the full form, e.g.
#'     `list(list(name = "Jane Doe", affiliation = "HESAV",
#'     orcid = "0009-0001-2345-6789"), list(name = "John Doe",
#'     affiliation = "HESAV"))`. The `name` field is required;
#'     `affiliation` and `orcid` are optional.
#' @param description Optional free-form text (single string) shown
#'   on the cover page below the authors block. `NULL` (default)
#'   omits the block. Useful for a citation hint, a funding
#'   acknowledgement, a methodology note, or a link to a related
#'   publication. Line breaks (`\n`) split the block into separate
#'   centered lines; `http://` and `https://` tokens are rendered
#'   as clickable hyperlinks.
#' @param chrome_lang Language used for the **chrome** of the document
#'   (column headers, row labels, navigation titles, type labels,
#'   Value descriptors, audit section). One of `"en"`, `"fr"`,
#'   `"de"`, `"es"`, `"it"`. `NULL` (default) follows `languages[1]`
#'   when supported, otherwise falls back to `"en"`. Independent
#'   from `languages`, which controls the survey's content columns:
#'   e.g. `chrome_lang = "en"` with `languages = c("fr", "en")`
#'   produces an English-labelled document with French and English
#'   content. The labels LimeSurvey builds in (Yes, No, Uncertain,
#'   Increase, Same, Decrease, Female, Male) and its default "Other:"
#'   prompt count as content: each column prints them in its own
#'   language, or in `chrome_lang` when lssdoc has no strings for that
#'   language. Spanish and Italian translations should be reviewed
#'   by a native speaker before publishing an official document.
#' @param proofing_lang `NULL`, or the language tags that the languages of
#'   the document declare to Word, so that its spelling checker follows the
#'   text of each column: a vector named by language code,
#'   `c(fr = "fr-CH", de = "de-CH")`, or a single tag for a document in one
#'   language. The first language goes to the whole document, the others
#'   to their columns. A language without a tag of its own derives it from
#'   its code (`"fr"` gives `"fr-FR"`, `"de-CH"` stays as it is). Word does
#'   not check the codes and the expressions.
#' @param variable_names How response-variable names are written, so the
#'   document matches the data file the reader holds. One of:
#'   * `"brackets"` (default) -- the column names of the **CSV / Excel
#'     data export** of LimeSurvey 7.14.0, so the variable index
#'     reproduces the raw data file column for column: `parent[subq]`,
#'     `parent[subq][1]` (dual scale), `parent[CH]` / `parent[other]`
#'     (multiple choice), `parent[CHcomment]` / `parent[othercomment]`
#'     (the comments of a multiple choice with comments), `parent[1]`
#'     (ranking, by rank), `parent[other]` (the "Other" field of a list)
#'     and `parent[comment]` (list-with-comment). A subquestion code made
#'     of digits keeps its leading zeros (`parent[001]`).
#'   * `"underscore"` -- the sanitized code form used by the Expression
#'     Manager / relevance equations and the SPSS / Stata / R exports
#'     (`parent_subq`, `parent_subq_1`, `parent_CHcomment`, and
#'     `parent_comment` for the comment of a list-with-comment). The two
#'     scales of a dual-scale array are numbered 1 and 2, as in the SPSS
#'     export. The Expression Manager numbers them 0 and 1.
#'   The two-dimensional arrays (array of numbers / texts with a second
#'   axis) and ranking questions are expanded so every produced column
#'   appears as its own entry either way. Two columns LimeSurvey adds on
#'   its own are listed too: `parent[otherchecked]`, the "Other" box of a
#'   multiple choice, present in the data of a survey activated in
#'   LimeSurvey 7.10.0 or later, and `parent[filecount]`, the number of
#'   files of a file upload.
#' @param base_size Body type size in points (default `10`). One lever
#'   scales the whole document: question text, item tables, the meta band,
#'   the quotas table, the variable index, the cover metadata, the running
#'   header and the page counter all follow it, while headings and
#'   answer/help text keep their relative
#'   offsets. Useful for a roomier single-language render (e.g. `12`). The
#'   cover title and subtitle keep their fixed title-page sizes. Accepted
#'   range: 7 to 16.
#' @param toc_page_numbers Logical. If `TRUE`, each entry of the table of
#'   contents ends with its page number, after a dot leader. Word fills
#'   in the numbers when it updates the fields of the document, which it
#'   offers to do on opening. LibreOffice computes them when it lays out
#'   the document, so a PDF has them. Default `FALSE`.
#' @param show_assessments Logical. If `TRUE` (default), a survey with
#'   at least one assessment rule gets a section after the quotas, with
#'   the rules and the scores of the answer options. `FALSE` leaves the
#'   section out.
#'
#' @section Question numbers:
#' LimeSurvey stores no question numbers, only the order of the groups and
#' of the questions within each group. The document numbers the questions
#' put to the respondent from 1 to n in that order. Text displays,
#' equations and questions hidden from respondents (attribute `hidden`
#' set to 1) keep their place but get no number: their `No` cell shows an
#' en dash, and a hidden question says so on its card or row. When the
#' document gives a question several cards or rows, each one that stands
#' for a subquestion (an array row, one field of a multiple short text or
#' multiple numerical input, and in the `"table"` template an option or a
#' rank position) is numbered `28.1`, `28.2` and so on, while the "Other"
#' and comment fields carry the question's own number `28`. The numbers
#' depend on the survey alone: `languages`, `show_groups` and `template`
#' never change them. The cover counts the numbered questions, so the
#' count equals the last number, and lists the text displays, equations
#' and hidden questions next to it.
#'
#' @section Filters:
#' LimeSurvey can set a condition at three levels: on a group, on a
#' question and on a subquestion (the row of an array, the option of a
#' multiple choice, the item of a ranking, one field of a multiple
#' input). A question is put to the respondent when the condition of its
#' group and its own both hold, and a subquestion is shown when its own
#' holds as well. The Filter cell prints them all. When the question alone
#' has a condition, or when no level has one (`All`), the cell holds one
#' line. When the group or the subquestion has a condition, each one takes
#' its own line after the name of its level: `Group: Q1 = 1`, then
#' `Question: Q5 = 2`. A level without a condition gives no line.
#'
#' The condition of a group is also printed under the group heading, or
#' in a row under the group row in the `"table"` template. A multiple
#' choice has one card for all its options in the `"cards"` template: the
#' conditions of its options are listed in a `Filter` row under them, each
#' after the code of its option. In the `"table"` template each option has
#' its row, which carries its condition. A ranking prints the conditions
#' of its items in the same two ways. With `show_raw_filter = TRUE` every
#' condition is followed by its raw expression.
#'
#' An array filter (the attributes `array_filter` and
#' `array_filter_exclude`) shows a row or an option of a question only
#' when the one with the same code was chosen in another question, or
#' hides it in that case. The Filter cell gives each attribute a labelled
#' line after the line of the question:
#' `Array filter: shown if chosen in Q1`, or `hidden if chosen in Q1`.
#' With several source questions the row is shown when it was chosen in
#' every one of them (`Q1 AND Q2`) and hidden when it was chosen in one of
#' them (`Q1 OR Q2`). The other lines of the cell then take the name of
#' their level, and a question without a condition does not read `All`.
#' The codes of the source questions are printed as the file holds them,
#' even one that names no question of the survey. The line has no raw
#' expression, so `show_raw_filter` adds nothing to it.
#'
#' LimeSurvey applies an array filter to the arrays except the array by
#' column, to the multiple choice, multiple numerical and multiple short
#' text questions, to the ranking and to the radio list. On another type
#' the attribute has no effect, and nothing is printed.
#'
#' @section Order of presentation:
#' The document lists the answer options, the subquestions, the questions
#' and the groups in the order of the survey. It says where LimeSurvey
#' shows the respondent another order.
#'
#' A list (radio, dropdown, with comment), a multiple choice and a ranking
#' can show their labels in a random order, in alphabetical order, or in
#' alphabetical order with the direction, A to Z or Z to A, drawn at
#' random. An array, a multiple numerical and a multiple short text
#' question can show their subquestions in a random order. The codes the
#' author kept at their place (attribute `keep_codes_order`) follow in a
#' second sentence: `Codes kept at their original position: 1, 3`. The
#' `"cards"` template prints these sentences on the header of the Value
#' or Options rows, the `"table"` template in an `Order` row after the
#' rows of the question.
#'
#' LimeSurvey also shuffles the places of the questions that hold the same
#' randomization group (attribute `random_group`), and the places of the
#' groups of questions that hold the same one. Such a question says so in
#' an `Order` row:
#' `Shuffled with the other questions of the randomization group "A"`.
#' The `"cards"` template puts that row before the Value rows, and the
#' `"table"` template adds the sentence to its `Order` row. Such a group
#' has a line under its heading, or a row under the group row in the
#' `"table"` template. A name held by one question or by one group alone
#' moves nothing and is not printed.
#'
#' The order is read from the attribute LimeSurvey 7.14.0 gives each type:
#' `answer_order` for the lists, `subquestion_order` for the multiple
#' choice and the ranking, `random_order` for the arrays and the multiple
#' numerical and multiple short text questions. The older attributes of a
#' file of an earlier version are read too. On a list without
#' `answer_order`, `random_order` set to 1 gives a random order, else
#' `alphasort` set to 1 an alphabetical one. On a multiple choice and a
#' ranking, `random_order` set to 1 gives a random order whatever
#' `subquestion_order` says. An order attribute on a type that does not
#' have it prints nothing.
#'
#' @section Default values:
#' An answer field that LimeSurvey fills in advance has a `Default value`
#' row, after the attribute rows of its question and before the Value
#' rows. The value is printed as the file stores it: the code of an answer
#' option, a number, a text or an expression. When every language of the
#' document has the same value, the row spans the language columns. A
#' language without a value shows the empty marker.
#'
#' The row is printed where LimeSurvey 7.14.0 applies a default: on a
#' question without subquestions, on the "Other" field of a list, and on
#' each subquestion of a multiple numerical question, of a multiple short
#' text question and of an array with one answer per subquestion. A
#' multiple choice has one row for all its options, which names those
#' checked by default: `CH, DE: checked by default`. An option whose
#' default is another value has a line of its own in that row, with its
#' code: `IT: {age}`.
#'
#' A default the file stores elsewhere is not printed, since LimeSurvey
#' does not apply it: on an array of numbers or of texts, a dual scale, a
#' ranking, a file upload and the "Other" field of a multiple choice. A
#' text display, an equation and a language switch print none either: the
#' respondent finds no field there that a default would fill.
#'
#' A question can use the default of the base language of the survey for
#' every language (field `same_default` set to 1). The document then
#' prints that value in every language column.
#'
#' @section Arrays of numbers:
#' LimeSurvey shows a cell of an array of numbers as a list of numbers, as
#' a text input or as a checkbox. The document says which, in the Value
#' row of a card, in the Value cell of the table and in the Type cell.
#'
#' A list is described by the values it offers. A card reads
#' `Number from 0 to 10`, with the step when it is not 1:
#' `Number from 0 to 20, in steps of 5`. The table gives the range,
#' `0-10`, when the step is 1 and no value is negative. Otherwise it gives
#' the values: all of them up to four (`1, 5, 9`), else the first two and
#' the last (`0, 5, ..., 20`). The type is `Single choice`. The values are
#' those LimeSurvey offers: with a range of 1 to 10 and a step of 4 the
#' list holds 1, 5 and 9, and the card reads
#' `Number from 1 to 9, in steps of 4`.
#'
#' A text input reads `Numeric input` on a card and `[num]` in the table,
#' with the type `Number`. Its minimum and its maximum
#' (`multiflexible_min`, `multiflexible_max`), which LimeSurvey checks on
#' what the respondent types, are printed with the validation rules. A
#' checkbox reads `Checkbox: 1 = checked, blank = not checked` on a card
#' and `1/blank` in the table, with the type `Multiple choice`.
#'
#' @section Mandatory questions and the "No answer" option:
#' The Mandatory cell reads `Yes`, `No` or `Soft`, in the language of the
#' document. LimeSurvey asks for an answer to a soft mandatory question
#' (`mandatory` set to `S`) and lets the respondent go on without one, so
#' the answer can be missing in the data. When the survey has such a
#' question, a note under the heading "Questionnaire" gives the meaning
#' of the word.
#'
#' A note in the same place says when the optional single-choice
#' questions of the survey show a "No answer" option (survey setting
#' `shownoanswer` set to `Y`). When the survey inherits that setting
#' (`I`), the file does not say what the respondent sees, and no note is
#' printed.
#'
#' @section Encrypted answers:
#' A question whose answers LimeSurvey stores encrypted (its setting
#' "Encrypted", `encrypted` at `"Y"` in the file) says so on its card or
#' row. The setting covers every response column of the question: those
#' of its subquestions, of its "Other" text and of its comments.
#'
#' @section "LimeSurvey last save" date on the cover:
#' The cover metadata table carries a row labelled
#' *"LimeSurvey last save"* (or its localized equivalent). It is read
#' verbatim from the `surveys.lastmodified` column of the `.lss`,
#' which is the only timestamp LimeSurvey writes into the export --
#' no other table (`questions`, `question_l10ns`, `answer_l10ns`,
#' `groups`, etc.) carries a per-row modification date. The row is
#' named "last save" rather than "last modified" because LimeSurvey
#' only bumps that field reliably when the user clicks **Save** on a
#' survey-level form (Settings tab); editing a question text, an
#' answer label, or a translation through the Question Editor does
#' **not** consistently update it across LimeSurvey versions. If the
#' date looks stale relative to your most recent edits, the
#' workaround is to open *Survey settings* in LimeSurvey, click
#' **Save** (no other change needed), then re-export the `.lss`. The
#' next render will show the bumped timestamp.
#'
#' @section Field-update prompt in Word:
#' Opening the rendered `.docx` in Microsoft Word may surface a
#' security-style prompt: *"This document contains fields that may
#' refer to other files. Do you want to update the fields in this
#' document?"*. This is expected: the package marks the page-number
#' and bookmark-reference fields as needing a refresh so the footer
#' shows the correct page count and the table of contents links
#' resolve to the right pages on first open (this is also what makes
#' headless PDF conversion via LibreOffice produce correctly
#' paginated output without a manual F9). Clicking **Yes** is safe --
#' the document has no `INCLUDETEXT`, `INCLUDEPICTURE`-linked, or DDE
#' fields; the only external links are the ORCID and DOI URLs in the
#' cover credits, which are static `HYPERLINK` targets and not fetched
#' on update.
#'
#' @section PDF output:
#' When `output` ends in `.pdf`, the function first renders a `.docx`
#' to a temporary location and then converts it locally via
#' LibreOffice headless (or Word on Windows). LibreOffice
#' (`soffice` executable) must be installed and on `PATH`; otherwise
#' a classed error explains how to install it. Conversion stays on
#' the user's machine: no upload, no network call. LibreOffice
#' headless does not refresh Word field values (TOC, page counts)
#' during conversion, so the table of contents may appear empty in
#' the converted PDF. To obtain a PDF with a populated TOC, render to
#' `.docx` instead, open it in Word (the TOC refreshes automatically)
#' and use `File > Save As > PDF`.
#'
#' @return The `output` path, invisibly.
#'
#' @seealso [render_questionnaire()] for the questionnaire as it reads, in
#'   one language; [render_audit()] for the audit-only document;
#'   [audit_lss()] to inspect findings in the console without
#'   rendering; [read_lss()] to pre-parse a `.lss` file once and
#'   render multiple variants.
#'
#' @examples
#' \dontrun{
#' file <- system.file("extdata", "demo_survey.lss", package = "lssdoc")
#'
#' # One-shot: parse + render Word document
#' render_documentation(file, tempfile(fileext = ".docx"))
#'
#' # Same call, PDF output (format inferred from extension)
#' render_documentation(file, tempfile(fileext = ".pdf"))
#'
#' # Parse once, render several variants without re-parsing
#' lss <- read_lss(file)
#' render_documentation(lss, tempfile(fileext = ".docx"),
#'                      languages = "en")
#' render_documentation(lss, tempfile(fileext = ".docx"),
#'                      template = "table",
#'                      languages = c("en", "fr"))
#'
#' # Branded cover with authors block and palette override
#' render_documentation(
#'   lss,
#'   tempfile(fileext = ".docx"),
#'   template    = "table",
#'   chrome_lang = "en",
#'   colors      = list(primary = "#5C9F1A", accent = "#7FA82E"),
#'   authors     = list(
#'     list(name = "Jane Doe", affiliation = "HESAV",
#'          orcid = "0009-0001-2345-6789"),
#'     list(name = "John Doe", affiliation = "HESAV",
#'          orcid = "0009-0002-3456-7890")
#'   )
#' )
#' }
#' @export
render_documentation <- function(
  input,
  output,
  languages = NULL,
  template = c("cards", "table"),
  layout = c("auto", "side-by-side", "stacked"),
  show_audit = TRUE,
  show_help = TRUE,
  show_attrs = c("prefix", "suffix", "validation", "equation",
                 "time_limit"),
  show_technical_attrs = NULL,
  page_format = c("auto", "A4-portrait", "A4-landscape", "A3"),
  show_toc = TRUE,
  show_index = TRUE,
  show_quotas = TRUE,
  show_header_title = TRUE,
  show_source = TRUE,
  show_item_heading = FALSE,
  show_language_header = NULL,
  show_raw_filter = FALSE,
  show_groups = TRUE,
  show_group_description = TRUE,
  show_welcome = TRUE,
  show_endtext = TRUE,
  show_description = TRUE,
  show_consent = TRUE,
  show_privacy_settings = FALSE,
  show_admin_settings = FALSE,
  title = NULL,
  logo = NULL,
  logo_width = 1.5,
  logo_height = 0.75,
  font = NULL,
  font_code = NULL,
  colors = NULL,
  authors = NULL,
  description = NULL,
  chrome_lang = NULL,
  proofing_lang = NULL,
  variable_names = c("brackets", "underscore"),
  base_size = 10L,
  toc_page_numbers = FALSE,
  show_assessments = TRUE
) {
  lss <- lss_resolve_input(input)
  if (!is.character(output) || length(output) != 1L || is.na(output)) {
    lssdoc_abort(
      "{.arg output} must be a single file path.",
      class = "lssdoc_bad_output"
    )
  }
  # The argument never had an effect: an explicit value warns, and the
  # renderers no longer take it.
  if (!is.null(show_technical_attrs)) {
    lssdoc_warn(
      c(
        "{.arg show_technical_attrs} is deprecated: it never had an effect.",
        "i" = "Remove it from the call."
      ),
      class = "lssdoc_deprecated"
    )
  }
  args <- mget(setdiff(names(formals()), c("input", "show_technical_attrs")))
  args$lss <- lss
  do.call(
    if (identical(lss_detect_output_format(output), "pdf"))
      .render_documentation_pdf
    else
      .render_documentation_docx,
    args
  )
}

#' Detect the output format from the file extension
#'
#' @keywords internal
#' @noRd
lss_detect_output_format <- function(output) {
  ext <- tolower(tools::file_ext(output))
  if (identical(ext, "docx")) return("docx")
  if (identical(ext, "pdf")) return("pdf")
  lssdoc_abort(
    c(
      "Output path must end in {.file .docx} or {.file .pdf}.",
      "x" = "Got {.file {basename(output)}}."
    ),
    class = "lssdoc_bad_output_ext"
  )
}

#' Render a questionnaire as PDF via a temporary .docx
#'
#' @keywords internal
#' @noRd
.render_documentation_pdf <- function(lss, output, ...) {
  tmp <- tempfile(fileext = ".docx")
  on.exit(unlink(tmp), add = TRUE)
  .render_documentation_docx(lss, tmp, ...)
  .docx_to_pdf(tmp, output)
}
