#' Assemble a denormalized, render-ready model from an `lss` object
#'
#' Join the structural and localized sections of a parsed `.lss` into a
#' per-group, per-question model keyed by language. This is the backbone
#' consumed by [audit_lss()] and [render_documentation()]: it resolves the
#' display order, attaches each question's localized texts, answer options,
#' subquestions, and attributes, and labels the question type. Language
#' identifiers and all user text are preserved verbatim.
#'
#' @param lss An `lss` object from [read_lss()].
#' @param languages Character vector of language codes to include, in order.
#'   Defaults to all languages of the survey. Requesting a language absent
#'   from the survey is an error.
#'
#' @return An object of class `lss_model`: a list with `file`, `languages`,
#'   `base_language`, and `groups`. Each group has `gid`, `order`, localized
#'   `names`/`descriptions` (named by language), `questions`, `relevance`
#'   (the group's condition, `grelevance` in the `.lss`; `NA_character_`
#'   when the `groups` table has no such column), and `randomization_group`
#'   (the name as stored; `NA_character_` without the column). Each
#'   question has `qid`, `code`, `type`, `type_label`, `mandatory`,
#'   `relevance`, `preg`, `same_default`, `encrypted`, localized `texts`
#'   (each language a list of `question` and `help`), `answers`,
#'   `subquestions` (each with its own `relevance`), `scales`,
#'   `attributes`, `defaults` (the rows of
#'   `lss$defaultvalues` of the question and of its subquestions; `NULL`
#'   when the object has no such table), and `group_relevance` (the
#'   `relevance` of its group, so that a renderer finds the group's
#'   condition on the question). An answer option has its score,
#'   `assessment_value`, and so has a subquestion of a multiple choice
#'   (`lss_option_score()`). The element `assessments` holds the assessment
#'   rules (`lss_assessment_rules()`).
#'
#' @keywords internal
#' @noRd
lss_model <- function(lss, languages = NULL) {
  if (!inherits(lss, "lss")) {
    lssdoc_abort(
      "{.arg lss} must be an {.cls lss} object from {.fn read_lss}.",
      class = "lssdoc_bad_lss"
    )
  }
  # The survey in the form of LimeSurvey 7.14.0 before anything reads the
  # tables, the indexes of the texts included: the items of a ranking
  # stored as answer options become subquestions, and a short text with the
  # map option becomes a map question.
  lss <- lss_current_form(lss)
  langs <- lss_resolve_languages(lss, languages)

  groups <- lss$groups
  group_order <- order(suppressWarnings(as.integer(groups$group_order)))
  groups <- groups[group_order, , drop = FALSE]

  questions <- lss$questions
  q_order <- order(suppressWarnings(as.integer(questions$question_order)))
  questions <- questions[q_order, , drop = FALSE]

  # Pre-index every localized table once, by (key, language). The
  # lookup inside `lss_localized()` becomes O(1) instead of O(rows),
  # which matters for surveys with hundreds of questions or many
  # languages.
  g_idx <- lss_build_l10n_index(lss$group_l10ns,    "gid")
  q_idx <- lss_build_l10n_index(lss$question_l10ns, "qid")
  a_idx <- lss_build_l10n_index(lss$answer_l10ns,   "aid")

  group_models <- lapply(seq_len(nrow(groups)), function(i) {
    gid <- groups$gid[i]
    gtext <- lss_localized(
      lss$group_l10ns, "gid", gid, langs,
      c("group_name", "description"), index = g_idx
    )
    gquestions <- questions[questions$gid == gid, , drop = FALSE]
    grel <- if ("grelevance" %in% names(groups)) {
      as.character(groups$grelevance[i])
    } else {
      NA_character_
    }
    grand <- if ("randomization_group" %in% names(groups)) {
      as.character(groups$randomization_group[i])
    } else {
      NA_character_
    }
    list(
      gid = gid,
      order = groups$group_order[i],
      names = lapply(gtext, function(x) x$group_name),
      descriptions = lapply(gtext, function(x) x$description),
      questions = lapply(
        seq_len(nrow(gquestions)),
        function(j) {
          qm <- lss_question_model(lss, gquestions[j, , drop = FALSE], langs,
                                   q_idx = q_idx, a_idx = a_idx)
          qm$group_relevance <- grel
          qm
        }
      ),
      relevance = grel,
      randomization_group = grand
    )
  })

  structure(
    list(
      file = lss$file,
      languages = langs,
      base_language = lss$base_language,
      groups = group_models,
      # The assessment rules, one per id (lss_assessment_rules()).
      assessments = lss_assessment_rules(lss$assessments, langs)
    ),
    class = "lss_model"
  )
}

#' The items of a ranking as subquestions, the form of LimeSurvey 7.14.0
#'
#' LimeSurvey 7.14.0 stores the items of a ranking (type `R`) as
#' subquestions. LimeSurvey 6, the versions before it and the first beta of
#' 7.0.0 stored them as answer options, and the import of 7.14.0 converts
#' that form, whatever the DBVersion of the file
#' (`handleLegacyRankingAnswers()`). This function does the same on an `lss`
#' object. For each answer row of a ranking it adds
#' a subquestion row: `parent_qid` the question, `title` the answer code,
#' `question_order` its `sortorder`, its `scale_id`, `type` `R`, `relevance`
#' `1`, `mandatory` `N`, and the `sid` and `gid` of the question. For each
#' `answer_l10ns` row of that answer it adds a `question_l10ns` row, the
#' answer text as `question`, with an empty `help` and `script`. The answer
#' rows of the ranking and their texts are removed.
#'
#' A converted row gets the qid `-<aid>`. The ids of a file are positive and
#' the aid is unique in its table, so a converted row shares its id with no
#' other row. The import of LimeSurvey gives its converted rows a negative
#' id too. The id only joins an item to its texts and attributes; no
#' bookmark or index key of a document is made from it.
#'
#' The order of the items goes with them. A ranking stored as answer
#' options holds it in `answer_order`, a ranking stored as subquestions in
#' `subquestion_order`, the only one LimeSurvey 7.14.0 reads for a ranking.
#' The `answer_order` rows of a converted ranking are renamed
#' `subquestion_order`, as the database upgrade of LimeSurvey 7 does
#' (`updateRankingAnswerOrderAttribute()`), unless the question already
#' holds a `subquestion_order` with a value. No other attribute changes.
#'
#' The new rows take the columns of the tables of the object: a column the
#' table has and the converter does not fill is empty (`NA`) on them, a
#' column the converter fills and the table lacks is added, empty on the
#' rows already there. A missing `subquestions` table is created. Items
#' already stored as subquestions are kept, and the converted ones follow
#' them. An object without a ranking stored
#' as answer options comes back identical, so a second call changes
#' nothing.
#'
#' @param lss An `lss` object from [read_lss()].
#' @return The `lss` object, its rankings in the form of LimeSurvey 7.14.0.
#' @keywords internal
#' @noRd
lss_ranking_as_subquestions <- function(lss) {
  qs <- lss$questions
  ans <- lss$answers
  if (
    is.null(qs) || is.null(ans) || nrow(ans) == 0L ||
      !all(c("qid", "type") %in% names(qs)) || !("qid" %in% names(ans))
  ) {
    return(lss)
  }
  rk <- qs[qs$type %in% "R", , drop = FALSE]
  move <- ans$qid %in% rk$qid
  if (!any(move)) {
    return(lss)
  }
  col <- function(df, name) {
    if (name %in% names(df)) as.character(df[[name]]) else rep(NA_character_, nrow(df))
  }
  a <- ans[move, , drop = FALSE]
  parent <- rk[match(a$qid, rk$qid), , drop = FALSE]
  aid <- col(a, "aid")
  new_qid <- make.unique(paste0("-", aid))
  lss$subquestions <- lss_bind_rows(lss$subquestions, data.frame(
    qid = new_qid, parent_qid = col(a, "qid"), sid = col(parent, "sid"),
    gid = col(parent, "gid"), type = "R", title = col(a, "code"),
    mandatory = "N", question_order = col(a, "sortorder"),
    scale_id = col(a, "scale_id"), relevance = "1",
    stringsAsFactors = FALSE
  ))
  al <- lss$answer_l10ns
  if (!is.null(al) && "aid" %in% names(al)) {
    hit <- !is.na(al$aid) & al$aid %in% aid
    l <- al[hit, , drop = FALSE]
    if (nrow(l) > 0L) {
      lss$question_l10ns <- lss_bind_rows(lss$question_l10ns, data.frame(
        qid = new_qid[match(l$aid, aid)], question = col(l, "answer"),
        help = "", script = "", language = col(l, "language"),
        stringsAsFactors = FALSE
      ))
    }
    lss$answer_l10ns <- al[!hit, , drop = FALSE]
  }
  lss$answers <- ans[!move, , drop = FALSE]
  # The order of the items goes with them: answer_order becomes
  # subquestion_order, unless the question already holds one with a value.
  qa <- lss$question_attributes
  if (!is.null(qa) && all(c("qid", "attribute", "value") %in% names(qa))) {
    ids <- unique(col(a, "qid"))
    set <- qa$qid %in% ids & qa$attribute %in% "subquestion_order" &
      !is.na(qa$value) & nzchar(trimws(qa$value))
    ren <- qa$qid %in% setdiff(ids, qa$qid[set]) &
      qa$attribute %in% "answer_order"
    qa$attribute[ren] <- "subquestion_order"
    lss$question_attributes <- qa
  }
  lss
}

#' A short text with the map option, as a map question
#'
#' In a file written before LimeSurvey 7.12.0 a map question is a short
#' text (type `S`) with the attribute `location_mapservice`. LimeSurvey
#' 7.14.0 turns it into a question of type `J` on the theme `map` at the
#' import of any file (`convertLegacyMapQuestions()`,
#' `application/helpers/admin/import_helper.php` l. 5604-5642) and at the
#' database upgrade (`Update_720.php`); the column of the answers holds the
#' same value in both forms. This function does the same, on the rows of
#' `lss$questions` that meet the four conditions of the import:
#'
#' 1. the type is `S`;
#' 2. the `question_theme_name` is missing (`NA`, or the table has no such
#'    column), empty, `core`, `shortfreetext` or `browserdetect`: a
#'    question on another theme keeps its type;
#' 3. `question_attributes` holds a row for the question with the attribute
#'    `location_mapservice` and the value `1` or `100` (`0` means no map);
#' 4. `question_attributes` holds no row for the question with the
#'    attribute `display_rows` and a value that is not empty once trimmed:
#'    with `display_rows` set, the short text showed a text area and no
#'    map. The short text trims the value (`RenderShortFreeText.php`
#'    l. 126). The import compares it with `''`, which differs only for
#'    a value made of spaces.
#'
#' Only `type` and `question_theme_name` change, the second only when the
#' table has the column; the attributes stay. A subquestion row is never
#' concerned. An object without such a question, or without the tables and
#' columns this reads, comes back identical, so a second call changes
#' nothing.
#'
#' @param lss An `lss` object from [read_lss()].
#' @return The `lss` object, its map questions of type `J`.
#' @keywords internal
#' @noRd
lss_map_as_question_type <- function(lss) {
  qs <- lss$questions
  qa <- lss$question_attributes
  if (
    is.null(qs) || is.null(qa) ||
      !all(c("qid", "type") %in% names(qs)) ||
      !all(c("qid", "attribute", "value") %in% names(qa))
  ) {
    return(lss)
  }
  theme <- if ("question_theme_name" %in% names(qs)) {
    qs$question_theme_name
  } else {
    rep(NA_character_, nrow(qs))
  }
  plain_theme <- is.na(theme) |
    theme %in% c("", "core", "shortfreetext", "browserdetect")
  map_on <- qa$qid[qa$attribute %in% "location_mapservice" &
                     qa$value %in% c("1", "100")]
  rows_set <- qa$qid[qa$attribute %in% "display_rows" &
                       !is.na(qa$value) & nzchar(trimws(qa$value))]
  hit <- qs$type %in% "S" & plain_theme &
    qs$qid %in% map_on & !(qs$qid %in% rows_set)
  if (!any(hit)) {
    return(lss)
  }
  qs$type[hit] <- "J"
  if ("question_theme_name" %in% names(qs)) {
    qs$question_theme_name[hit] <- "map"
  }
  lss$questions <- qs
  lss
}

#' The survey in the form of LimeSurvey 7.14.0
#'
#' The one entry point of the readers of an `lss` object (the model, the
#' audit, the cover): the items of a ranking stored as answer options
#' become subquestions (`lss_ranking_as_subquestions()`), then a short text
#' with the map option becomes a map question
#' (`lss_map_as_question_type()`). `read_lss()` keeps the file as written.
#'
#' @param lss An `lss` object from [read_lss()].
#' @return The `lss` object in the form of LimeSurvey 7.14.0.
#' @keywords internal
#' @noRd
lss_current_form <- function(lss) {
  lss_map_as_question_type(lss_ranking_as_subquestions(lss))
}

#' Append the rows of `new` to the table `old`, on the columns of both
#'
#' The columns of `old` come first, in their order, then those only `new`
#' has. A column one of the two lacks is `NA` on its rows. `old` may be
#' `NULL`.
#'
#' @keywords internal
#' @noRd
lss_bind_rows <- function(old, new) {
  if (is.null(old)) {
    return(new)
  }
  cols <- union(names(old), names(new))
  for (cc in setdiff(cols, names(old))) old[[cc]] <- rep(NA_character_, nrow(old))
  for (cc in setdiff(cols, names(new))) new[[cc]] <- rep(NA_character_, nrow(new))
  out <- rbind(old[, cols, drop = FALSE], new[, cols, drop = FALSE])
  rownames(out) <- NULL
  out
}

#' The number of rank columns of a ranking
#'
#' One column per item, at most `max_subquestions` when that attribute is a
#' whole number above 0, as LimeSurvey 7.14.0 builds the columns of a
#' ranking (`createFieldMap()`) and shows its ranks (`RenderRanking`). Both
#' layouts of the documentation, their numbers and their variable indexes
#' read it here.
#'
#' @param q A question of `lss_model()`.
#' @return An integer, 0 for a ranking without items.
#' @keywords internal
#' @noRd
lss_ranking_positions <- function(q) {
  n <- length(q$subquestions)
  cap <- lss_question_attr_value(q, "max_subquestions")
  if (!is.null(cap) && grepl("^[0-9]+$", trimws(cap))) {
    cap <- as.integer(trimws(cap))
    if (cap > 0L) n <- min(n, cap)
  }
  as.integer(n)
}

#' The items of a ranking, as the rows of a value list
#'
#' Each item (a subquestion) as `code` and `labels`, its text by language,
#' the form of an answer option, so that both layouts list the items as the
#' values a rank column takes.
#'
#' @param q A question of `lss_model()`.
#' @param langs The languages of the document.
#' @keywords internal
#' @noRd
lss_ranking_items <- function(q, langs) {
  lapply(q$subquestions, function(s) {
    list(
      code = s$code,
      labels = stats::setNames(
        lapply(langs, function(lg) s$texts[[lg]]$question), langs
      )
    )
  })
}

#' Resolve and validate the requested languages
#' @keywords internal
#' @noRd
lss_resolve_languages <- function(lss, languages) {
  available <- lss$languages
  if (is.null(languages)) {
    return(available)
  }
  missing <- setdiff(languages, available)
  if (length(missing) > 0) {
    lssdoc_abort(
      c(
        "Requested language{?s} not in the survey: {.val {missing}}.",
        "i" = "Available: {.val {available}}."
      ),
      class = "lssdoc_unknown_language"
    )
  }
  languages
}

#' Build the model for a single (main) question
#' @keywords internal
#' @noRd
lss_question_model <- function(lss, qrow, langs,
                               q_idx = NULL, a_idx = NULL) {
  qid <- qrow$qid
  info <- lss_type_info(qrow$type)

  answers <- NULL
  scales <- NULL
  if (isTRUE(info$has_answers) && !is.null(lss$answers)) {
    answers <- lss_answer_models(lss, qid, langs, a_idx = a_idx)
    if (isTRUE(info$has_scales)) {
      scales <- split(answers, vapply(answers, function(a) a$scale_id, character(1)))
    }
  }

  subquestions <- NULL
  if (isTRUE(info$has_subquestions) && !is.null(lss$subquestions)) {
    subquestions <- lss_subquestion_models(lss, qid, langs, q_idx = q_idx)
    # The score of each option of a multiple choice (lss_option_score()).
    if (qrow$type %in% c("M", "P")) {
      subquestions <- lapply(subquestions, function(s) {
        s$assessment_value <- lss_option_score(s$attributes)
        s
      })
    }
  }

  attrs <- NULL
  if (!is.null(lss$question_attributes)) {
    attrs <- lss$question_attributes[lss$question_attributes$qid == qid, , drop = FALSE]
  }

  # The default values of the question and of its subquestions, the rows of
  # `lss$defaultvalues` keyed by the qid of the question.
  defaults <- NULL
  if (!is.null(lss$defaultvalues)) {
    defaults <- lss$defaultvalues[lss$defaultvalues$qid %in% qid, , drop = FALSE]
  }

  texts <- lss_localized(
    lss$question_l10ns, "qid", qid, langs, c("question", "help"),
    index = q_idx
  )

  list(
    qid = qid,
    code = qrow$title,
    type = qrow$type,
    type_label = lss_methodological_label(qrow$type, qrow$question_theme_name),
    theme = qrow$question_theme_name,
    mandatory = qrow$mandatory,
    relevance = qrow$relevance,
    other = qrow$other,
    # The regular expression an answer must match, a field of the question
    # (NULL when the file has no such column).
    preg = qrow$preg,
    # "1" when the value of the base language serves every language (NULL
    # when the file has no such column).
    same_default = qrow$same_default,
    # "Y" when LimeSurvey stores the answers to the question encrypted (NULL
    # when the file has no such column); see lss_question_encrypted().
    encrypted = qrow$encrypted,
    texts = texts,
    answers = answers,
    scales = scales,
    subquestions = subquestions,
    attributes = attrs,
    defaults = defaults
  )
}

#' Build the per-language answer-option models for a question
#' @keywords internal
#' @noRd
lss_answer_models <- function(lss, qid, langs, a_idx = NULL) {
  ans <- lss$answers[lss$answers$qid == qid, , drop = FALSE]
  if (nrow(ans) == 0) {
    return(list())
  }
  ord <- order(
    suppressWarnings(as.integer(ans$scale_id)),
    suppressWarnings(as.integer(ans$sortorder))
  )
  ans <- ans[ord, , drop = FALSE]
  lapply(seq_len(nrow(ans)), function(i) {
    aid <- ans$aid[i]
    labels <- lss_localized(lss$answer_l10ns, "aid", aid, langs, "answer",
                            index = a_idx)
    list(
      aid = aid,
      code = ans$code[i],
      scale_id = ans$scale_id[i],
      sortorder = ans$sortorder[i],
      # The score of the option, as stored (NA without the column).
      assessment_value = if ("assessment_value" %in% names(ans)) {
        ans$assessment_value[i]
      } else {
        NA_character_
      },
      labels = lapply(labels, function(x) x$answer)
    )
  })
}

#' Build the per-language subquestion models for a question
#' @keywords internal
#' @noRd
lss_subquestion_models <- function(lss, qid, langs, q_idx = NULL) {
  sq <- lss$subquestions[lss$subquestions$parent_qid == qid, , drop = FALSE]
  if (nrow(sq) == 0) {
    return(list())
  }
  ord <- order(
    suppressWarnings(as.integer(sq$scale_id)),
    suppressWarnings(as.integer(sq$question_order))
  )
  sq <- sq[ord, , drop = FALSE]
  lapply(seq_len(nrow(sq)), function(i) {
    sqid <- sq$qid[i]
    texts <- lss_localized(lss$question_l10ns, "qid", sqid, langs,
                           c("question", "help"), index = q_idx)
    # LimeSurvey stores per-subquestion attributes (`exclude_all_others`,
    # display rules, ...) in the same `question_attributes` table keyed
    # by the subquestion's own qid. Surface them so renderers can show
    # subq-level flags alongside the inherited parent meta.
    attrs <- if (!is.null(lss$question_attributes)) {
      lss$question_attributes[
        lss$question_attributes$qid == sqid, ,
        drop = FALSE
      ]
    } else {
      NULL
    }
    list(
      qid = sqid,
      code = sq$title[i],
      scale_id = sq$scale_id[i],
      relevance = sq$relevance[i],
      texts = texts,
      attributes = attrs
    )
  })
}

#' Collect localized columns for one key across languages
#'
#' Returns a list named by language; each element is a named list of the
#' requested columns. A language with no matching row yields `NA` values, so
#' missing translations are visible to the audit rather than silently
#' dropped.
#'
#' @param index Optional environment produced by `lss_build_l10n_index()`.
#'   When supplied, the row lookup is O(1) instead of O(nrow(l10n)). When
#'   `NULL`, falls back to a full table scan so the helper remains usable
#'   standalone (e.g. in tests).
#'
#' @keywords internal
#' @noRd
lss_localized <- function(l10n, key_col, key, langs, cols, index = NULL) {
  out <- lapply(langs, function(lg) {
    values <- stats::setNames(as.list(rep(NA_character_, length(cols))), cols)
    if (is.null(l10n)) return(values)

    row_idx <- if (!is.null(index)) {
      index[[paste(key, lg, sep = "\r")]]
    } else {
      hit <- l10n[[key_col]] == key & l10n$language == lg
      hit[is.na(hit)] <- FALSE
      pos <- which(hit)
      if (length(pos) == 0L) NULL else pos[1]
    }
    if (is.null(row_idx)) return(values)

    row <- l10n[row_idx, , drop = FALSE]
    for (cc in cols) {
      if (cc %in% names(row)) values[[cc]] <- row[[cc]]
    }
    values
  })
  stats::setNames(out, langs)
}

#' Build a (key, language) -> row-index environment for an l10n table.
#'
#' The resulting environment has hash semantics; lookups are O(1). The
#' key is built as `paste(key_value, language, sep = "\r")` -- the
#' `\r` separator is safe because LimeSurvey identifiers and language
#' codes never contain it.
#'
#' @keywords internal
#' @noRd
lss_build_l10n_index <- function(l10n, key_col) {
  env <- new.env(hash = TRUE, parent = emptyenv())
  if (is.null(l10n) || nrow(l10n) == 0L) return(env)
  if (!(key_col %in% names(l10n)) || !("language" %in% names(l10n))) {
    return(env)
  }
  keys <- paste(l10n[[key_col]], l10n$language, sep = "\r")
  for (i in seq_along(keys)) {
    k <- keys[i]
    if (is.null(env[[k]])) env[[k]] <- i
  }
  env
}
