# A minimal synthetic two-language survey (English the base language,
# French) whose questions hold default values, written as a `.lss` file in
# one of the two forms a file can hold them in, and read back:
# - "two_tables" (LimeSurvey 4 and later): `defaultvalues` (dvid, qid,
#   scale_id, sqid, specialtype) and `defaultvalue_l10ns` (id, dvid,
#   language, defaultvalue);
# - "one_table" (LimeSurvey 3, a form the importer of LimeSurvey 7.14.0
#   still reads): `defaultvalues` (qid, scale_id, sqid, language,
#   specialtype, defaultvalue);
# - "none": no default value, and no section for them.
# The questions: a short text `name` (the same value in both languages), a
# list `colour` with "Other" (a code per language, and a text for "Other"),
# a multiple choice `pets` (options A1 and A3 checked by default) and a
# number `count` with `same_default = 1` (a value stored in each language).

dv_section <- function(name, rows) {
  fields <- unique(unlist(lapply(rows, names)))
  out <- c(paste0(" <", name, ">"), "  <fields>",
           paste0("   <fieldname>", fields, "</fieldname>"), "  </fields>",
           "  <rows>")
  for (r in rows) {
    cells <- vapply(names(r), function(f) {
      if (nzchar(r[[f]])) {
        sprintf("    <%s><![CDATA[%s]]></%s>", f, r[[f]], f)
      } else {
        sprintf("    <%s/>", f)
      }
    }, "")
    out <- c(out, "   <row>", unname(cells), "   </row>")
  }
  c(out, "  </rows>", paste0(" </", name, ">"))
}

# The default values of the survey: qid, sqid, specialtype, then the value
# in English and in French.
dv_values <- function() {
  list(
    c("10", "0", "", "Alice", "Alice"),
    c("11", "0", "", "B", "C"),
    c("11", "0", "other", "Sky", "Ciel"),
    c("12", "21", "", "Y", "Y"),
    c("12", "23", "", "Y", "Y"),
    c("13", "0", "", "3", "7")
  )
}

dv_xml <- function(form = "two_tables") {
  langs <- c("en", "fr")
  q <- function(qid, type, title, order, other = "N", same = "0") {
    list(qid = qid, parent_qid = "0", sid = "123456", gid = "1", type = type,
         title = title, other = other, mandatory = "N",
         question_order = order, scale_id = "0", same_default = same,
         relevance = "1")
  }
  l10n <- function(id, qid, en, fr) {
    list(
      list(id = id, qid = qid, question = en, help = "", language = "en"),
      list(id = paste0(id, "1"), qid = qid, question = fr, help = "",
           language = "fr")
    )
  }
  sq <- function(qid, title, order) {
    list(qid = qid, parent_qid = "12", sid = "123456", gid = "1", type = "M",
         title = title, other = "N", mandatory = "N", question_order = order,
         scale_id = "0", same_default = "0", relevance = "1")
  }
  ans <- function(aid, code, order) {
    list(aid = aid, qid = "11", code = code, sortorder = order,
         assessment_value = "0", scale_id = "0")
  }
  al10n <- function(id, aid, en, fr) {
    list(list(id = id, aid = aid, answer = en, language = "en"),
         list(id = paste0(id, "1"), aid = aid, answer = fr, language = "fr"))
  }
  values <- dv_values()
  defaults <- switch(
    form,
    two_tables = c(
      dv_section("defaultvalues", lapply(seq_along(values), function(i) {
        v <- values[[i]]
        list(dvid = as.character(i), qid = v[1], scale_id = "0", sqid = v[2],
             specialtype = v[3])
      })),
      dv_section("defaultvalue_l10ns", unlist(lapply(seq_along(values), function(i) {
        lapply(seq_along(langs), function(k) {
          list(id = as.character(10 * i + k), dvid = as.character(i),
               language = langs[k], defaultvalue = values[[i]][3 + k])
        })
      }), recursive = FALSE))
    ),
    one_table = dv_section("defaultvalues", unlist(lapply(values, function(v) {
      lapply(seq_along(langs), function(k) {
        list(qid = v[1], scale_id = "0", sqid = v[2], language = langs[k],
             specialtype = v[3], defaultvalue = v[3 + k])
      })
    }), recursive = FALSE)),
    character(0)
  )
  c(
    '<?xml version="1.0" encoding="UTF-8"?>',
    "<document>",
    " <LimeSurveyDocType>Survey</LimeSurveyDocType>",
    " <DBVersion>722</DBVersion>",
    " <languages>", "  <language>en</language>", "  <language>fr</language>",
    " </languages>",
    dv_section("surveys", list(list(
      sid = "123456", language = "en", additional_languages = "fr"
    ))),
    dv_section("surveys_languagesettings", list(
      list(surveyls_survey_id = "123456", surveyls_language = "en",
           surveyls_title = "Defaults"),
      list(surveyls_survey_id = "123456", surveyls_language = "fr",
           surveyls_title = "Valeurs")
    )),
    dv_section("groups", list(list(
      gid = "1", sid = "123456", group_order = "1", randomization_group = "",
      grelevance = "1"
    ))),
    dv_section("group_l10ns", list(
      list(id = "1", gid = "1", group_name = "Group", description = "",
           language = "en"),
      list(id = "2", gid = "1", group_name = "Groupe", description = "",
           language = "fr")
    )),
    dv_section("questions", list(
      q("10", "S", "name", "1"),
      q("11", "L", "colour", "2", other = "Y"),
      q("12", "M", "pets", "3"),
      q("13", "N", "count", "4", same = "1")
    )),
    dv_section("question_l10ns", c(
      l10n("1", "10", "Your name?", "Votre nom ?"),
      l10n("2", "11", "Your colour?", "Votre couleur ?"),
      l10n("3", "12", "Your pets?", "Vos animaux ?"),
      l10n("4", "13", "How many?", "Combien ?"),
      l10n("5", "21", "Cat", "Chat"),
      l10n("6", "22", "Dog", "Chien"),
      l10n("7", "23", "Fish", "Poisson")
    )),
    dv_section("subquestions", list(
      sq("21", "A1", "1"), sq("22", "A2", "2"), sq("23", "A3", "3")
    )),
    dv_section("answers", list(
      ans("31", "A", "1"), ans("32", "B", "2"), ans("33", "C", "3")
    )),
    dv_section("answer_l10ns", c(
      al10n("4", "31", "Red", "Rouge"),
      al10n("5", "32", "Blue", "Bleu"),
      al10n("6", "33", "Green", "Vert")
    )),
    defaults,
    "</document>"
  )
}

# The survey of dv_xml(), read back.
dv_lss <- function(form = "two_tables") {
  f <- tempfile(fileext = ".lss")
  on.exit(unlink(f), add = TRUE)
  writeLines(dv_xml(form), f)
  read_lss(f)
}
