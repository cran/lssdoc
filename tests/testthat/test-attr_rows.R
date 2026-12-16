# The attribute rows of render_documentation(). A name of `show_attrs` is an
# attribute as stored in the .lss or a family ("validation", "time_limit").
# lss_attr_items() gives one item per printed attribute, with its label in
# the chrome and the kind of its attribute (text, expression, value, switch,
# keyword); lss_attr_rows() turns the items into the rows both layouts
# draw: a text of the author has its own row, the rules of a family share
# one row, a line per rule. Helpers ta_*() in helper-table-rows.R,
# parity_*() in helper-parity.R.

# The labels and the sentences of the attributes, in the five packs.
AR_CHROME <- list(
  attr_family_validation = c(
    en = "Validation",
    fr = "Validation",
    de = "Validierung",
    es = "Validaci\u00F3n",
    it = "Validazione"),
  attr_family_time_limit = c(
    en = "Time limit",
    fr = "Limite de temps",
    de = "Zeitlimit",
    es = "L\u00EDmite de tiempo",
    it = "Limite di tempo"),
  attr_prefix = c(
    en = "Prefix",
    fr = "Pr\u00E9fixe",
    de = "Pr\u00E4fix",
    es = "Prefijo",
    it = "Prefisso"),
  attr_suffix = c(
    en = "Suffix",
    fr = "Suffixe",
    de = "Suffix",
    es = "Sufijo",
    it = "Suffisso"),
  attr_em_validation_q = c(
    en = "Condition",
    fr = "Condition",
    de = "Bedingung",
    es = "Condici\u00F3n",
    it = "Condizione"),
  attr_em_validation_q_tip = c(
    en = "Validation message",
    fr = "Message de validation",
    de = "Hinweis zur Validierung",
    es = "Mensaje de validaci\u00F3n",
    it = "Messaggio di validazione"),
  attr_em_validation_sq = c(
    en = "Condition on each subquestion",
    fr = "Condition sur chaque sous-question",
    de = "Bedingung f\u00FCr jede Teilfrage",
    es = "Condici\u00F3n para cada subpregunta",
    it = "Condizione per ogni sotto-domanda"),
  attr_em_validation_sq_tip = c(
    en = "Validation message of each subquestion",
    fr = "Message de validation de chaque sous-question",
    de = "Hinweis zur Validierung jeder Teilfrage",
    es = "Mensaje de validaci\u00F3n de cada subpregunta",
    it = "Messaggio di validazione di ogni sotto-domanda"),
  attr_preg = c(
    en = "Regular expression",
    fr = "Expression r\u00E9guli\u00E8re",
    de = "Regul\u00E4rer Ausdruck",
    es = "Expresi\u00F3n regular",
    it = "Espressione regolare"),
  attr_min_num_value_n = c(
    en = "Minimum value",
    fr = "Valeur minimale",
    de = "Mindestwert",
    es = "Valor m\u00EDnimo",
    it = "Valore minimo"),
  attr_max_num_value_n = c(
    en = "Maximum value",
    fr = "Valeur maximale",
    de = "H\u00F6chstwert",
    es = "Valor m\u00E1ximo",
    it = "Valore massimo"),
  attr_multiflexible_min = c(
    en = "Minimum value",
    fr = "Valeur minimale",
    de = "Mindestwert",
    es = "Valor m\u00EDnimo",
    it = "Valore minimo"),
  attr_multiflexible_max = c(
    en = "Maximum value",
    fr = "Valeur maximale",
    de = "H\u00F6chstwert",
    es = "Valor m\u00E1ximo",
    it = "Valore massimo"),
  attr_num_value_int_only = c(
    en = "Integers only",
    fr = "Nombres entiers seulement",
    de = "Nur ganze Zahlen",
    es = "Solo n\u00FAmeros enteros",
    it = "Solo numeri interi"),
  attr_min_num_value = c(
    en = "Minimum sum",
    fr = "Somme minimale",
    de = "Mindestsumme",
    es = "Suma m\u00EDnima",
    it = "Somma minima"),
  attr_max_num_value = c(
    en = "Maximum sum",
    fr = "Somme maximale",
    de = "H\u00F6chstsumme",
    es = "Suma m\u00E1xima",
    it = "Somma massima"),
  attr_equals_num_value = c(
    en = "Required sum",
    fr = "Somme exig\u00E9e",
    de = "Erforderliche Summe",
    es = "Suma exigida",
    it = "Somma richiesta"),
  attr_maximum_chars = c(
    en = "Maximum characters",
    fr = "Nombre maximal de caract\u00E8res",
    de = "Maximale Zeichenzahl",
    es = "M\u00E1ximo de caracteres",
    it = "Numero massimo di caratteri"),
  attr_numbers_only = c(
    en = "Numbers only",
    fr = "Nombres seulement",
    de = "Nur Zahlen",
    es = "Solo n\u00FAmeros",
    it = "Solo numeri"),
  attr_min_answers = c(
    en = "Minimum answers",
    fr = "Nombre minimal de r\u00E9ponses",
    de = "Mindestanzahl Antworten",
    es = "M\u00EDnimo de respuestas",
    it = "Numero minimo di risposte"),
  attr_max_answers = c(
    en = "Maximum answers",
    fr = "Nombre maximal de r\u00E9ponses",
    de = "H\u00F6chstzahl Antworten",
    es = "M\u00E1ximo de respuestas",
    it = "Numero massimo di risposte"),
  attr_other_numbers_only = c(
    en = "\"Other\": numbers only",
    fr = "\u00AB\u00A0Autre\u00A0\u00BB\u00A0: nombres seulement",
    de = "\u201ESonstiges\u201C: nur Zahlen",
    es = "\u00ABOtro\u00BB: solo n\u00FAmeros",
    it = "\u00ABAltro\u00BB: solo numeri"),
  attr_other_comment_mandatory = c(
    en = "\"Other\": text required",
    fr = "\u00AB\u00A0Autre\u00A0\u00BB\u00A0: texte obligatoire",
    de = "\u201ESonstiges\u201C: Text erforderlich",
    es = "\u00ABOtro\u00BB: texto obligatorio",
    it = "\u00ABAltro\u00BB: testo obbligatorio"),
  attr_commented_checkbox = c(
    en = "Comment",
    fr = "Commentaire",
    de = "Kommentar",
    es = "Comentario",
    it = "Commento"),
  attr_date_min = c(
    en = "Earliest date",
    fr = "Date minimale",
    de = "Fr\u00FChestes Datum",
    es = "Fecha m\u00EDnima",
    it = "Data minima"),
  attr_date_max = c(
    en = "Latest date",
    fr = "Date maximale",
    de = "Sp\u00E4testes Datum",
    es = "Fecha m\u00E1xima",
    it = "Data massima"),
  attr_min_num_of_files = c(
    en = "Minimum number of files",
    fr = "Nombre minimal de fichiers",
    de = "Mindestanzahl Dateien",
    es = "M\u00EDnimo de archivos",
    it = "Numero minimo di file"),
  attr_max_num_of_files = c(
    en = "Maximum number of files",
    fr = "Nombre maximal de fichiers",
    de = "H\u00F6chstzahl Dateien",
    es = "M\u00E1ximo de archivos",
    it = "Numero massimo di file"),
  attr_max_filesize = c(
    en = "Maximum file size (KB)",
    fr = "Taille maximale d\u2019un fichier (Ko)",
    de = "Maximale Dateigr\u00F6\u00DFe (KB)",
    es = "Tama\u00F1o m\u00E1ximo de archivo (KB)",
    it = "Dimensione massima del file (KB)"),
  attr_allowed_filetypes = c(
    en = "Allowed file types",
    fr = "Types de fichiers accept\u00E9s",
    de = "Zul\u00E4ssige Dateitypen",
    es = "Tipos de archivo permitidos",
    it = "Tipi di file consentiti"),
  attr_time_limit = c(
    en = "Seconds",
    fr = "Secondes",
    de = "Sekunden",
    es = "Segundos",
    it = "Secondi"),
  attr_time_limit_action = c(
    en = "When time is up",
    fr = "\u00C0 l\u2019expiration du temps",
    de = "Nach Ablauf der Zeit",
    es = "Al agotarse el tiempo",
    it = "Allo scadere del tempo"),
  attr_time_limit_countdown_message = c(
    en = "Countdown message",
    fr = "Message du compte \u00E0 rebours",
    de = "Countdown-Meldung",
    es = "Mensaje de la cuenta atr\u00E1s",
    it = "Messaggio del conto alla rovescia"),
  attr_time_limit_message = c(
    en = "Message when time is up",
    fr = "Message \u00E0 l\u2019expiration du temps",
    de = "Meldung nach Ablauf der Zeit",
    es = "Mensaje al agotarse el tiempo",
    it = "Messaggio allo scadere del tempo"),
  attr_time_limit_warning_message = c(
    en = "First warning",
    fr = "Premier avertissement",
    de = "Erste Warnung",
    es = "Primer aviso",
    it = "Primo avviso"),
  attr_time_limit_warning_2_message = c(
    en = "Second warning",
    fr = "Second avertissement",
    de = "Zweite Warnung",
    es = "Segundo aviso",
    it = "Secondo avviso"),
  attr_time_limit_action_1 = c(
    en = "Warn and move on",
    fr = "Avertir puis passer \u00E0 la suite",
    de = "Warnen und weitergehen",
    es = "Avisar y continuar",
    it = "Avvisare e proseguire"),
  attr_time_limit_action_2 = c(
    en = "Move on without warning",
    fr = "Passer \u00E0 la suite sans avertir",
    de = "Ohne Warnung weitergehen",
    es = "Continuar sin avisar",
    it = "Proseguire senza avvisare"),
  attr_time_limit_action_3 = c(
    en = "Disable the input only",
    fr = "D\u00E9sactiver seulement la saisie",
    de = "Nur die Eingabe sperren",
    es = "Solo desactivar la entrada",
    it = "Solo disattivare l\u2019inserimento"),
  attr_commented_checkbox_checked = c(
    en = "Only when the option is selected",
    fr = "Seulement si l\u2019option est coch\u00E9e",
    de = "Nur wenn die Option gew\u00E4hlt ist",
    es = "Solo si la opci\u00F3n est\u00E1 marcada",
    it = "Solo se l\u2019opzione \u00E8 selezionata"),
  attr_commented_checkbox_unchecked = c(
    en = "Only when the option is not selected",
    fr = "Seulement si l\u2019option n\u2019est pas coch\u00E9e",
    de = "Nur wenn die Option nicht gew\u00E4hlt ist",
    es = "Solo si la opci\u00F3n no est\u00E1 marcada",
    it = "Solo se l\u2019opzione non \u00E8 selezionata")
)

AR_VALIDATION <- c(
  "em_validation_q", "em_validation_q_tip", "em_validation_sq",
  "em_validation_sq_tip", "preg", "min_num_value_n", "max_num_value_n",
  "multiflexible_min", "multiflexible_max", "num_value_int_only",
  "min_num_value", "max_num_value", "equals_num_value",
  "maximum_chars", "numbers_only", "min_answers", "max_answers",
  "other_numbers_only", "other_comment_mandatory", "commented_checkbox",
  "date_min", "date_max", "min_num_of_files", "max_num_of_files",
  "max_filesize", "allowed_filetypes"
)
AR_TIME <- c(
  "time_limit", "time_limit_action", "time_limit_countdown_message",
  "time_limit_message", "time_limit_warning_message",
  "time_limit_warning_2_message"
)
AR_TEXT <- c("prefix", "suffix", "em_validation_q_tip", "em_validation_sq_tip",
             "time_limit_countdown_message", "time_limit_message",
             "time_limit_warning_message", "time_limit_warning_2_message")
AR_EXPRESSION <- c("em_validation_q", "em_validation_sq", "preg")
AR_SWITCH <- c("num_value_int_only", "numbers_only", "other_numbers_only",
               "other_comment_mandatory")
AR_KEYWORD <- c("time_limit_action", "commented_checkbox")
AR_VALUE <- setdiff(c(AR_VALIDATION, AR_TIME),
                    c(AR_TEXT, AR_EXPRESSION, AR_SWITCH, AR_KEYWORD))
AR_RULES <- c(AR_EXPRESSION, AR_VALUE, AR_SWITCH, AR_KEYWORD)

ar_theme <- function(lang = "en") {
  th <- lss_render_theme()
  th$chrome <- lss_chrome_strings(lang)
  th
}
# A question with the attributes `values` (a named character vector; each
# one a row without a language), the rows of `extra` and the field `preg`
# when given. It is an array of numbers whose cells are number fields
# (`input_boxes` 1 unless `values` sets it), the one kind of question on
# which every attribute of the two families prints: the bounds
# `multiflexible_min` and `multiflexible_max` print only there.
ar_q <- function(values = character(0), preg = NULL, extra = list()) {
  a <- c(lapply(names(values), function(n) list(n, values[[n]], "")), extra)
  if (!"input_boxes" %in% names(values)) {
    a <- c(a, list(list("input_boxes", "1", "")))
  }
  q <- ta_q(":", "q1", do.call(ta_attrs, a))
  q$preg <- preg
  q
}
ar_names <- function(items) vapply(items, function(r) r$attribute, "")
ar_items <- function(q, show_attrs, lang = "en") {
  lss_attr_items(q, TA_LANGS, ar_theme(lang), show_attrs)
}
ar_rows <- function(q, show_attrs, lang = "en") {
  lss_attr_rows(q, TA_LANGS, ar_theme(lang), show_attrs)
}
ar_kinds <- function(rows) vapply(rows, function(r) r$kind, "")
ar_labels <- function(rows) vapply(rows, function(r) r$label, "")
# A value that prints for each attribute of the two families.
ar_on <- function() {
  v <- stats::setNames(rep("5", length(c(AR_VALIDATION, AR_TIME))),
                       c(AR_VALIDATION, AR_TIME))
  v[c(AR_TEXT[-(1:2)], AR_EXPRESSION)] <- "x > 0"
  v[AR_SWITCH] <- "1"
  v["commented_checkbox"] <- "checked"
  v["time_limit_action"] <- "1"
  v[names(v) != "preg"]
}

# ---- the strings ------------------------------------------------------------

test_that("the labels and the sentences of the attributes, in the five packs", {
  for (lg in c("en", "fr", "de", "es", "it")) {
    pack <- lss_chrome_strings(lg)
    for (key in names(AR_CHROME)) {
      expect_identical(pack[[key]], AR_CHROME[[key]][[lg]],
                       info = paste(lg, key))
    }
  }
  # Every attribute of the two families has one kind.
  expect_setequal(c(AR_TEXT, AR_EXPRESSION, AR_SWITCH, AR_KEYWORD, AR_VALUE),
                  c("prefix", "suffix", AR_VALIDATION, AR_TIME))
  known <- lss_attr_known()
  for (a in names(known)) {
    want <- if (a %in% AR_TEXT) "text" else if (a %in% AR_EXPRESSION) {
      "expression"
    } else if (a %in% AR_SWITCH) "switch" else if (a %in% AR_KEYWORD) {
      "keyword"
    } else if (a == "equation") "formula" else "value"
    expect_identical(known[[a]]$kind, want, info = a)
  }
})

test_that("the labels of the label column fit a word of the column", {
  # The label column of the cards is 1.0 in, 4 pt of padding on each side:
  # 64 pt for a word, in the bold body font at the size of the card. A
  # label may break at a space and after a hyphen.
  skip_if_not(requireNamespace("gdtools", quietly = TRUE) &&
                isTRUE(gdtools::font_family_exists("Calibri")),
              "Calibri, the body font, is not installed")
  th <- lss_render_theme()
  text_keys <- paste0("attr_", AR_TEXT)
  for (lg in c("en", "fr", "de", "es", "it")) {
    pack <- lss_chrome_strings(lg)
    keys <- c(grep("^item_", names(pack), value = TRUE), "attr_equation",
              "attr_family_validation", "attr_family_time_limit", text_keys)
    for (k in keys) {
      parts <- unlist(strsplit(pack[[k]], "(?<=-)| ", perl = TRUE))
      parts <- parts[nzchar(parts)]
      w <- vapply(parts, function(p) {
        lss_q_text_width(p, th$font_body, th$size_question, bold = TRUE)
      }, numeric(1))
      expect_true(max(w) <= 64, info = paste(lg, k, pack[[k]]))
    }
  }
})

# ---- the names: families, order, a name given twice ---------------------------

test_that("a family gives its attributes in the order of the family", {
  on <- ar_on()
  # Stored in the reverse order: the items follow the family.
  q <- ar_q(rev(on), preg = "/^[A-Z]+$/")
  expect_identical(ar_names(ar_items(q, "validation")), AR_VALIDATION)
  expect_identical(ar_names(ar_items(q, "time_limit")), AR_TIME)
  # The items come in the order of show_attrs.
  expect_identical(ar_names(ar_items(q, c("time_limit", "validation"))),
                   c(AR_TIME, AR_VALIDATION))
  # The default of both functions.
  def <- c("prefix", "suffix", "validation", "equation", "time_limit")
  expect_identical(eval(formals(render_documentation)$show_attrs), def)
  expect_identical(eval(formals(.render_documentation_docx)$show_attrs), def)
  q <- ar_q(c(prefix = "p", suffix = "s", rev(on), equation = "{a}",
              other_replace_text = "o"), preg = "/a/")
  expect_identical(ar_names(ar_items(q, def)),
                   c("prefix", "suffix", AR_VALIDATION, "equation", AR_TIME))
  # Naming other_replace_text adds nothing.
  expect_identical(
    ar_names(ar_items(q, c("prefix", "suffix", "other_replace_text",
                           "validation", "equation", "time_limit"))),
    c("prefix", "suffix", AR_VALIDATION, "equation", AR_TIME)
  )
})

test_that("a name given twice, or through a family and by itself, prints once", {
  q <- ar_q(c(ar_on(), prefix = "p"), preg = "/a/")
  expect_identical(
    ar_names(ar_items(q, c("max_answers", "validation", "max_answers",
                           "prefix", "prefix"))),
    c("max_answers", setdiff(AR_VALIDATION, "max_answers"), "prefix")
  )
  expect_identical(
    ar_names(ar_items(q, c("time_limit_message", "time_limit", "time_limit"))),
    c("time_limit_message", setdiff(AR_TIME, "time_limit_message"))
  )
  expect_identical(ar_names(ar_items(q, c("validation", "validation"))),
                   AR_VALIDATION)
})

test_that("a missing or an empty name in show_attrs is dropped", {
  expect_identical(lss_attr_names(NA), character(0))
  expect_identical(lss_attr_names(NA_character_), character(0))
  expect_identical(lss_attr_names(""), character(0))
  expect_identical(lss_attr_names(c("prefix", NA, "")), "prefix")
  expect_identical(lss_attr_names(NULL), character(0))
  q <- ar_q(c(prefix = "p", suffix = "s", equation = "{a}"))
  expect_length(ar_rows(q, NA), 0L)
  expect_identical(ar_labels(ar_rows(q, c("prefix", NA))), "Prefix")
})

test_that("another name is a row for that attribute, labelled as stored", {
  q <- ar_q(c(cssclass = "big", em_validation_q = "a > 1"))
  for (lg in c("en", "fr", "de", "es", "it")) {
    r <- ar_rows(q, "cssclass", lang = lg)
    expect_length(r, 1L)
    expect_identical(r[[1]]$label, "cssclass", info = lg)
    expect_identical(r[[1]]$texts, list(en = "big", fr = "big"))
    expect_identical(r[[1]]$attribute, "cssclass")
    expect_identical(r[[1]]$kind, "text")
  }
  # A name that is neither an attribute of the question nor a family.
  expect_length(ar_rows(q, "validations"), 0L)
  # The exclusive options keep their own path.
  q <- ar_q(c(exclude_all_others = "S1", exclude_all_others_auto = "1"))
  expect_length(ar_items(q, c("exclude_all_others", "exclude_all_others_auto")),
                0L)
})

# ---- the "off" values, the gate of the time limit, the conditions ------------

test_that("an empty value prints no item, for every attribute of the families", {
  all <- c("prefix", "suffix", AR_VALIDATION, AR_TIME)
  for (v in c("", "  ")) {
    q <- ar_q(stats::setNames(rep(v, length(all)), all), preg = v)
    expect_length(ar_items(q, c("prefix", "suffix", "validation", "time_limit")),
                  0L)
    expect_length(ar_rows(q, c("prefix", "suffix", "validation", "time_limit")),
                  0L)
  }
  # The field preg missing (a file without the column) or NA.
  expect_length(ar_items(ar_q(), "preg"), 0L)
  expect_length(ar_items(ar_q(preg = NA_character_), "preg"), 0L)
})

test_that("a switch prints only when on, as a line made of its label", {
  for (a in AR_SWITCH) {
    for (v in c("0", "N", "2", "n")) {
      expect_length(ar_items(ar_q(stats::setNames(v, a)), a), 0L)
    }
    for (v in c("1", "Y", " 1 ")) {
      it <- ar_items(ar_q(stats::setNames(v, a)), a, lang = "fr")
      expect_length(it, 1L)
      expect_identical(it[[1]]$kind, "switch")
      expect_null(it[[1]]$text)
      expect_identical(it[[1]]$label, AR_CHROME[[paste0("attr_", a)]][["fr"]])
    }
  }
})

test_that("the off values of min_answers, min_num_of_files and commented_checkbox", {
  for (a in c("min_answers", "min_num_of_files")) {
    expect_length(ar_items(ar_q(stats::setNames("0", a)), a), 0L)
    it <- ar_items(ar_q(stats::setNames("1", a)), a)
    expect_identical(it[[1]]$text, "1", info = a)
  }
  expect_length(ar_items(ar_q(c(commented_checkbox = "allways")),
                         "commented_checkbox"), 0L)
  # max_answers prints whenever it is not empty, 0 included; so do the
  # other values at 0.
  for (a in c("max_answers", "max_num_of_files", "min_num_value_n",
              "maximum_chars")) {
    it <- ar_items(ar_q(stats::setNames("0", a)), a)
    expect_identical(it[[1]]$text, "0", info = a)
  }
})

test_that("the time limit family prints nothing unless time_limit is above 0", {
  msgs <- c(time_limit_action = "2", time_limit_countdown_message = "Hurry",
            time_limit_message = "Time is up", time_limit_warning_message = "W1",
            time_limit_warning_2_message = "W2")
  for (v in c("0", "", " ", "-5", "abc", "0.0", "{x}+30")) {
    q <- ar_q(c(time_limit = v, msgs))
    expect_length(ar_items(q, "time_limit"), 0L)
    # Named one by one too.
    expect_length(ar_items(q, AR_TIME), 0L)
  }
  # Without the attribute.
  expect_length(ar_items(ar_q(msgs), AR_TIME), 0L)
  for (v in c("30", "2.5")) {
    it <- ar_items(ar_q(c(time_limit = v, msgs)), "time_limit_message")
    expect_identical(ar_names(it), "time_limit_message")
  }
  it <- ar_items(ar_q(c(time_limit = "30", msgs)), "time_limit")
  expect_identical(ar_names(it), AR_TIME)
  expect_identical(it[[1]]$text, "30")
})

test_that("a validation message prints only with its condition", {
  tips <- c(em_validation_q_tip = "em_validation_q",
            em_validation_sq_tip = "em_validation_sq")
  for (tip in names(tips)) {
    cond <- tips[[tip]]
    expect_identical(lss_attr_known()[[tip]]$needs, cond)
    # Without its condition, or with an empty one: no item.
    expect_length(ar_items(ar_q(stats::setNames("Tip", tip)), "validation"), 0L)
    q <- ar_q(stats::setNames(c("Tip", " "), c(tip, cond)))
    expect_length(ar_items(q, tip), 0L)
    # With it: the message and the condition.
    q <- ar_q(stats::setNames(c("Tip", "x > 1"), c(tip, cond)))
    expect_identical(ar_names(ar_items(q, tip)), tip)
    expect_identical(sort(ar_names(ar_items(q, "validation"))),
                     sort(c(cond, tip)))
  }
  # No attribute at all: no condition. A name that needs nothing.
  expect_false(lss_attr_needs_met(NULL, "em_validation_q_tip"))
  expect_false(lss_attr_needs_met(ta_attrs(), "em_validation_q_tip"))
  expect_true(lss_attr_needs_met(NULL, "prefix"))
  expect_true(lss_attr_needs_met(NULL, "cssclass"))
  # The condition of the question does not show the message of the
  # subquestions, nor the reverse.
  q <- ar_q(c(em_validation_sq_tip = "Tip", em_validation_q = "x > 1"))
  expect_identical(ar_names(ar_items(q, "validation")), "em_validation_q")
})

# ---- the kinds ----------------------------------------------------------------

test_that("a text: one per language, composed like the other texts", {
  q <- ar_q(extra = list(
    list("em_validation_q_tip", "Use <strong>digits</strong>", "en"),
    list("em_validation_q_tip", "Pour toutes", ""),
    list("em_validation_q", "a > 1", "")
  ))
  it <- ar_items(q, "em_validation_q_tip")
  expect_length(it, 1L)
  expect_identical(it[[1]]$label, "Validation message")
  expect_identical(it[[1]]$kind, "text")
  # The row of the language, else the row without a language; as stored,
  # the layout composes it.
  expect_identical(it[[1]]$texts,
                   list(en = "Use <strong>digits</strong>", fr = "Pour toutes"))
  r <- ar_rows(q, "em_validation_q_tip")
  expect_length(r, 1L)
  expect_identical(r[[1]]$texts, it[[1]]$texts)
  expect_identical(r[[1]]$attribute, "em_validation_q_tip")
  expect_null(r[[1]]$raw)
  expect_null(r[[1]]$span_note)
  expect_null(r[[1]]$lines)
  expect_true(r[[1]]$italic)
  for (a in AR_TEXT) {
    q <- ar_q(c(time_limit = "9", em_validation_q = "1", em_validation_sq = "1",
                stats::setNames("t", a)))
    expect_identical(ar_kinds(ar_rows(q, a)), "text", info = a)
  }
})

test_that("an expression, a value, a keyword: one value, its face", {
  x <- "if(a<b, 1, 2) && strlen(this) > 0"
  for (a in AR_EXPRESSION) {
    q <- if (a == "preg") ar_q(preg = x) else ar_q(stats::setNames(x, a))
    it <- ar_items(q, a)
    expect_length(it, 1L)
    expect_identical(it[[1]]$text, x, info = a)
    expect_identical(it[[1]]$kind, "expression")
    expect_identical(it[[1]]$face, "code")
    expect_null(it[[1]]$texts)
  }
  expect_identical(ar_items(ar_q(preg = "/^[0-9]+$/"), "preg")[[1]]$label,
                   "Regular expression")
  for (a in setdiff(AR_VALUE, "time_limit")) {
    q <- ar_q(c(time_limit = "30", stats::setNames("{min(a<b, 3)}", a)))
    it <- ar_items(q, a)
    expect_identical(it[[1]]$text, "{min(a<b, 3)}", info = a)
    expect_identical(it[[1]]$kind, "value", info = a)
    expect_identical(it[[1]]$face, "plain", info = a)
  }
  # A value stored with a language: the first one in the order of the
  # languages.
  q <- ar_q(extra = list(list("max_answers", "4", "fr"),
                         list("max_answers", "3", "en")))
  expect_identical(ar_items(q, "max_answers")[[1]]$text, "3")
  for (lg in c("en", "de")) {
    for (v in c("1", "2", "3")) {
      it <- ar_items(ar_q(c(time_limit = "10", time_limit_action = v)),
                     "time_limit_action", lang = lg)
      expect_identical(it[[1]]$text,
                       AR_CHROME[[paste0("attr_time_limit_action_", v)]][[lg]])
      expect_identical(it[[1]]$label, AR_CHROME$attr_time_limit_action[[lg]])
      expect_identical(it[[1]]$kind, "keyword")
      expect_identical(it[[1]]$face, "chrome")
    }
    for (v in c("checked", "unchecked")) {
      it <- ar_items(ar_q(c(commented_checkbox = v)), "commented_checkbox",
                     lang = lg)
      expect_identical(it[[1]]$text,
                       AR_CHROME[[paste0("attr_commented_checkbox_", v)]][[lg]])
    }
  }
  # A keyword whose value has no sentence: the value as stored.
  for (x in list(c(time_limit = "10", time_limit_action = "7"),
                 c(commented_checkbox = "sometimes"))) {
    a <- names(x)[length(x)]
    it <- ar_items(ar_q(x), a)
    expect_identical(it[[1]]$text, x[[a]], info = a)
    expect_identical(it[[1]]$face, "plain")
    expect_identical(it[[1]]$kind, "keyword")
  }
})

test_that("the label of a known attribute in the five languages", {
  q <- ar_q(c(ar_on(), prefix = "p", suffix = "s"), preg = "/a/")
  for (lg in c("en", "fr", "de", "es", "it")) {
    it <- ar_items(q, c("prefix", "suffix", "validation", "time_limit"),
                   lang = lg)
    got <- stats::setNames(vapply(it, function(x) x$label, ""), ar_names(it))
    want <- vapply(names(got), function(a) AR_CHROME[[paste0("attr_", a)]][[lg]],
                   "")
    expect_identical(got, want, info = lg)
  }
})

# ---- the rows: a text alone, the rules of a family together --------------------

test_that("the rules of a family share one row, a line per rule", {
  q <- ar_q(c(prefix = "p", em_validation_q = "a<b", em_validation_q_tip = "Tip",
              min_num_value_n = "18", num_value_int_only = "1",
              time_limit = "30", time_limit_action = "2",
              time_limit_message = "Up", cssclass = "big"))
  r <- ar_rows(q, c("prefix", "suffix", "validation", "equation", "time_limit",
                    "cssclass"))
  expect_identical(ar_kinds(r), c("text", "rules", "text", "rules", "text",
                                  "text"))
  expect_identical(ar_labels(r), c("Prefix", "Validation", "Validation message",
                                   "Time limit", "Message when time is up",
                                   "cssclass"))
  v <- r[[2]]
  expect_identical(v$family, "validation")
  expect_true(v$span_note)
  expect_identical(ar_names(v$lines),
                   c("em_validation_q", "min_num_value_n", "num_value_int_only"))
  expect_identical(vapply(v$lines, function(l) l$label, ""),
                   c("Condition", "Minimum value", "Integers only"))
  faces <- vapply(v$lines, function(l) {
    if (is.null(l$face)) "" else l$face
  }, "")
  expect_identical(faces, c("code", "plain", ""))
  expect_null(v$lines[[3]]$text)
  # A plain text in each language: the lines joined by a line break.
  expect_identical(v$texts, list(
    en = "Condition: a<b\nMinimum value: 18\nIntegers only",
    fr = "Condition: a<b\nMinimum value: 18\nIntegers only"
  ))
  t <- r[[4]]
  expect_identical(t$family, "time_limit")
  expect_identical(t$texts$en,
                   "Seconds: 30\nWhen time is up: Move on without warning")
  expect_identical(vapply(t$lines, function(l) l$face, ""), c("plain", "chrome"))
  # The separator of the chrome language: a no-break space in French.
  r <- ar_rows(q, "validation", lang = "fr")
  expect_identical(r[[1]]$texts$fr, paste0(
    "Condition\u00A0: a<b\nValeur minimale\u00A0: 18\nNombres entiers seulement"
  ))
  expect_identical(r[[1]]$label, "Validation")
})

test_that("the rules row stands where the first rule of its family stood", {
  q <- ar_q(c(prefix = "p", em_validation_q = "a<b", em_validation_q_tip = "Tip",
              min_num_value_n = "18"))
  # Named one by one.
  r <- ar_rows(q, c("em_validation_q_tip", "min_num_value_n", "prefix",
                    "em_validation_q"))
  expect_identical(ar_kinds(r), c("text", "rules", "text"))
  expect_identical(ar_names(r[[2]]$lines), c("min_num_value_n", "em_validation_q"))
  # A text attribute of the family first.
  r <- ar_rows(q, c("em_validation_q_tip", "validation"))
  expect_identical(ar_kinds(r), c("text", "rules"))
  # The family by its name: the rules first, then the message.
  r <- ar_rows(q, "validation")
  expect_identical(ar_labels(r), c("Validation", "Validation message"))
  # No rule: no rules row.
  r <- ar_rows(ar_q(c(prefix = "p", time_limit = "0", min_num_value_n = "")),
               c("prefix", "validation", "time_limit"))
  expect_identical(ar_kinds(r), "text")
  # The two families on one question, each its row.
  q <- ar_q(c(maximum_chars = "3", time_limit = "9", numbers_only = "Y"))
  r <- ar_rows(q, c("time_limit", "validation"))
  expect_identical(vapply(r, function(x) x$family, ""),
                   c("time_limit", "validation"))
  expect_identical(r[[2]]$texts$en, "Maximum characters: 3\nNumbers only")
})

test_that("the formula row spans the language columns, as written", {
  q <- ta_q("*", "q3", ta_attrs(list("equation", "{if(a<b, 1, 2)}", "")))
  r <- ar_rows(q, "equation")
  expect_length(r, 1L)
  expect_identical(r[[1]]$kind, "formula")
  expect_identical(r[[1]]$texts, list(en = "if(a<b, 1, 2)", fr = "if(a<b, 1, 2)"))
  expect_true(r[[1]]$raw)
  expect_true(r[[1]]$span_note)
})

# ---- preg in the model -----------------------------------------------------------

test_that("the model keeps preg, a field of the question", {
  lss <- demo_lss()
  lss$questions$preg[lss$questions$title == "age"] <- "/^[0-9]{1,3}$/"
  m <- lss_model(lss, c("en", "fr"))
  qs <- unlist(lapply(m$groups, function(g) g$questions), recursive = FALSE)
  names(qs) <- vapply(qs, function(q) q$code, "")
  expect_identical(qs$age$preg, "/^[0-9]{1,3}$/")
  expect_identical(qs$height$preg, "")
  it <- lss_attr_items(qs$age, c("en", "fr"), ar_theme(), "validation")
  expect_identical(ar_names(it)[1], "preg")
  expect_identical(it[[1]]$text, "/^[0-9]{1,3}$/")
  # A file whose questions have no preg column.
  lss$questions$preg <- NULL
  m <- lss_model(lss, "en")
  q <- m$groups[[1]]$questions[[1]]
  expect_null(q$preg)
  expect_length(lss_attr_items(q, "en", ar_theme(), "preg"), 0L)
})

# ---- the validation message of the readable questionnaire ------------------------

test_that("render_questionnaire() prints the validation message with its condition only", {
  skip_on_cran()
  skip_if_not_installed("officer")
  lss <- demo_lss()
  age <- lss$questions$qid[lss$questions$title == "age"]
  qa <- lss$question_attributes
  qa <- qa[!(qa$qid == age & qa$attribute %in% c("em_validation_q",
                                                   "em_validation_q_tip")), ,
           drop = FALSE]
  tip <- data.frame(qid = age, attribute = "em_validation_q_tip",
                    value = "Age in whole years", language = "en",
                    stringsAsFactors = FALSE)
  cond <- data.frame(qid = age, attribute = "em_validation_q",
                     value = "age > 17", language = "",
                     stringsAsFactors = FALSE)
  lss$questions <- lss$questions[lss$questions$qid == age, , drop = FALSE]
  text_of <- function(attrs) {
    lss$question_attributes <- attrs
    out <- tempfile(fileext = ".docx")
    on.exit(unlink(out), add = TRUE)
    suppressMessages(suppressWarnings(render_questionnaire(lss, out,
                                                           language = "en")))
    s <- officer::docx_summary(officer::read_docx(out))
    paste(s$text[!is.na(s$text)], collapse = " | ")
  }
  expect_false(grepl("Age in whole years", text_of(rbind(qa, tip[, names(qa)])),
                     fixed = TRUE))
  blank <- cond
  blank$value <- " "
  expect_false(grepl("Age in whole years",
                     text_of(rbind(qa, tip[, names(qa)], blank[, names(qa)])),
                     fixed = TRUE))
  expect_true(grepl("Age in whole years",
                    text_of(rbind(qa, tip[, names(qa)], cond[, names(qa)])),
                    fixed = TRUE))
})

# ---- both layouts, on the document ---------------------------------------------

# The demo survey reduced to two questions: age carries a rule of each kind
# but the keyword, and its validation message (formatted, in English and in
# French); workstatus the time limit family (its message missing in French).
ar_lss <- function() {
  hit <- lss_fixture_cache[["attr_rows"]]
  if (!is.null(hit)) return(hit)
  lss <- demo_lss()
  qid <- function(code) lss$questions$qid[lss$questions$title %in% code]
  qa <- lss$question_attributes
  qa <- qa[!(qa$qid %in% qid(c("age", "workstatus")) &
               qa$attribute %in% c(AR_VALIDATION, AR_TIME)), , drop = FALSE]
  add <- function(code, attribute, value, language = "") {
    qa <<- rbind(qa, data.frame(qid = qid(code), attribute = attribute,
                                value = value, language = language,
                                stringsAsFactors = FALSE))
  }
  add("age", "em_validation_q", "age<b || age > 17")
  add("age", "em_validation_q_tip", "Your age in <strong>years</strong>", "en")
  add("age", "em_validation_q_tip", "Votre \u00E2ge en <strong>ann\u00E9es</strong>", "fr")
  add("age", "min_num_value_n", "18")
  add("age", "max_num_value_n", "100")
  add("age", "maximum_chars", "3")
  add("age", "num_value_int_only", "1")
  add("age", "max_answers", "0")
  add("workstatus", "time_limit", "30")
  add("workstatus", "time_limit_action", "2")
  add("workstatus", "time_limit_message", "Time is <em>up</em>", "en")
  lss$question_attributes <- qa
  lss$questions$preg[lss$questions$title == "age"] <- "/^[0-9]+$/"
  lss$questions <- lss$questions[lss$questions$title %in% c("age", "workstatus"), ,
                                 drop = FALSE]
  lss_fixture_cache[["attr_rows"]] <- lss
  lss
}

# The rows of the item table of the card of `variable` (the table after its
# meta band), or of the dense table, each its w:tc nodes and the texts of
# its cells.
ar_card_trs <- function(doc, variable) {
  tbls <- xml2::xml_find_all(doc$xml, "/w:document/w:body/w:tbl", parity_w)
  hit <- which(vapply(tbls, function(t) {
    variable %in% vapply(xml2::xml_find_all(t, ".//w:tc", parity_w),
                         parity_node_text, "")
  }, logical(1)))[1]
  trs <- xml2::xml_find_all(tbls[[hit + 1L]], "w:tr", parity_w)
  lapply(trs, function(tr) {
    tcs <- xml2::xml_find_all(tr, "w:tc", parity_w)
    list(tcs = tcs, cells = vapply(tcs, parity_node_text, ""))
  })
}
ar_by_label <- function(trs, label) {
  Filter(function(r) identical(r$cells[1], label), trs)
}
# The runs of a cell: text, italic, font, colour; a break as "\n".
ar_runs <- function(tc) {
  rs <- xml2::xml_find_all(tc, ".//w:r", parity_w)
  do.call(rbind, lapply(rs, function(r) {
    k <- xml2::xml_find_all(r, "w:t | w:br", parity_w)
    rpr <- xml2::xml_find_first(r, "w:rPr", parity_w)
    i <- xml2::xml_find_first(rpr, "w:i", parity_w)
    data.frame(
      text = paste(ifelse(xml2::xml_name(k) == "br", "\n", xml2::xml_text(k)),
                   collapse = ""),
      italic = !inherits(i, "xml_missing") &&
        xml2::xml_attr(i, "val") %in% c(NA, "true", "1", "on"),
      font = xml2::xml_attr(xml2::xml_find_first(rpr, "w:rFonts", parity_w),
                            "ascii"),
      color = toupper(xml2::xml_attr(
        xml2::xml_find_first(rpr, "w:color", parity_w), "val")),
      size = as.numeric(xml2::xml_attr(
        xml2::xml_find_first(rpr, "w:sz", parity_w), "val")) / 2,
      stringsAsFactors = FALSE
    )
  }))
}

AR_AGE <- c("Question", "Suffix", "Validation", "Validation message")
AR_AGE_RULES <- paste(
  "Condition: age<b || age > 17", "Regular expression: /^[0-9]+$/",
  "Minimum value: 18", "Maximum value: 100", "Integers only",
  "Maximum characters: 3", "Maximum answers: 0", sep = "\n"
)
AR_WORK_RULES <- "Seconds: 30\nWhen time is up: Move on without warning"

test_that("both layouts print the rules row and the message rows", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  th <- ar_theme()
  mk <- th$empty_marker
  cards <- parity_render(ar_lss(), "cards", key = "attr_rows")
  table <- parity_render(ar_lss(), "table", key = "attr_rows")
  grid <- parity_table_grid(table)

  # The labels.
  rows <- parity_card_rows(cards, "age")
  expect_identical(vapply(rows, function(r) r[[1]], ""),
                   c("Language", AR_AGE, "Value"))
  expect_identical(unname(parity_grid_block(grid, "age")[, "Field"]), AR_AGE)
  rows_w <- parity_card_rows(cards, "workstatus")
  expect_identical(vapply(rows_w, function(r) r[[1]], "")[3:4],
                   c("Time limit", "Message when time is up"))
  bw <- parity_grid_block(grid, "workstatus")
  expect_identical(unname(bw[2:3, "Field"]),
                   c("Time limit", "Message when time is up"))

  # The same content in the cards and in the table, language by language.
  want <- list(
    "Validation" = rep(AR_AGE_RULES, 2L),
    "Validation message" = c("Your age in years", "Votre \u00E2ge en ann\u00E9es"),
    "Time limit" = rep(AR_WORK_RULES, 2L),
    "Message when time is up" = c("Time is up", mk)
  )
  card_rows <- c(rows, rows_w)
  for (lab in names(want)) {
    cr <- Filter(function(r) identical(r[[1]], lab), card_rows)
    expect_length(cr, 1L)
    expect_identical(unname(cr[[1]][2:3]), want[[lab]], info = paste("cards", lab))
    k <- which(grid[, "Field"] == lab)
    expect_length(k, 1L)
    expect_identical(unname(grid[k, c("en", "fr")]), want[[lab]],
                     info = paste("table", lab))
  }

  # The faces of the lines of a rules row, in one merged cell: the label
  # and its separator muted italic; an expression in the code font,
  # upright, in the text colour; a value upright in the body font, in the
  # text colour; a switch its label alone; a keyword sentence muted italic.
  muted <- toupper(sub("^#", "", th$color_muted))
  text <- toupper(sub("^#", "", th$color_text))
  ctr <- ar_card_trs(cards, "age")
  ctw <- ar_card_trs(cards, "workstatus")
  dense <- ta_xml_rows(table)
  for (lay in c("cards", "table")) {
    for (lab in c("Validation", "Time limit")) {
      trs <- if (lay == "table") dense else if (lab == "Validation") ctr else ctw
      r <- ar_by_label(trs, lab)
      expect_length(r, 1L)
      tc <- r[[1]]$tcs[[length(r[[1]]$tcs)]]
      expect_identical(ta_span(tc), 2L, info = paste(lay, lab))
      runs <- ar_runs(tc)
      runs <- runs[runs$text != "\n", , drop = FALSE]
      got <- function(x) runs[runs$text == x, , drop = FALSE]
      if (lab == "Validation") {
        for (l in c("Condition: ", "Minimum value: ", "Integers only")) {
          expect_true(got(l)$italic, info = paste(lay, l))
          expect_identical(got(l)$color, muted, info = paste(lay, l))
          expect_identical(got(l)$font, th$font_body, info = paste(lay, l))
        }
        e <- got("age<b || age > 17")
        expect_identical(e$font, th$font_code, info = lay)
        expect_false(e$italic)
        expect_identical(e$color, text)
        # The code font is wider than the body font: an expression is set
        # at the size of the raw expressions of its layout, below the size
        # of its label, so that the two read level on one line.
        expect_equal(got("Condition: ")$size,
                     if (lay == "cards") th$size_question else th$size_meta,
                     info = lay)
        expect_equal(e$size,
                     if (lay == "cards") th$size_question - 2 else
                       th$size_meta - 1,
                     info = lay)
        for (v in c("18", "100", "3", "0")) {
          expect_identical(got(v)$font, th$font_body, info = paste(lay, v))
          expect_false(got(v)$italic, info = paste(lay, v))
          expect_identical(got(v)$color, text, info = paste(lay, v))
        }
        expect_identical(got("/^[0-9]+$/")$font, th$font_code)
      } else {
        s <- got("Move on without warning")
        expect_true(s$italic, info = lay)
        expect_identical(s$color, muted, info = lay)
        expect_identical(got("30")$font, th$font_body, info = lay)
      }
    }
    # The message: a cell per language.
    r <- ar_by_label(if (lay == "cards") ctr else dense, "Validation message")
    n <- length(r[[1]]$tcs)
    expect_identical(vapply(r[[1]]$tcs[(n - 1L):n], ta_span, 1L), c(1L, 1L))
  }
})

test_that("both layouts print the rules in the chrome language", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  out <- tempfile(fileext = ".docx")
  on.exit(unlink(out), add = TRUE)
  render <- function(tpl, cl) {
    suppressMessages(suppressWarnings(render_documentation(
      ar_lss(), out, languages = c("en", "fr"), template = tpl,
      chrome_lang = cl, show_audit = FALSE
    )))
    parity_read_docx(out)
  }
  for (tpl in c("cards", "table")) {
    doc <- render(tpl, "fr")
    rules <- paste(
      "Condition\u00A0: age<b || age > 17",
      "Expression r\u00E9guli\u00E8re\u00A0: /^[0-9]+$/",
      "Valeur minimale\u00A0: 18", "Valeur maximale\u00A0: 100",
      "Nombres entiers seulement",
      "Nombre maximal de caract\u00E8res\u00A0: 3",
      "Nombre maximal de r\u00E9ponses\u00A0: 0", sep = "\n"
    )
    expect_true(rules %in% doc$content, info = tpl)
    expect_true("Validation" %in% doc$content, info = tpl)
    expect_true("Message de validation" %in% doc$content, info = tpl)
    expect_true(paste0("Secondes\u00A0: 30\n\u00C0 l\u2019expiration du temps",
                       "\u00A0: Passer \u00E0 la suite sans avertir") %in%
                  doc$content, info = tpl)
    doc <- render(tpl, "de")
    for (s in c("Validierung", "Hinweis zur Validierung", "Zeitlimit",
                "Meldung nach Ablauf der Zeit")) {
      expect_true(s %in% doc$content, info = paste(tpl, s))
    }
    expect_false("Validation message" %in% doc$content)
  }
})
