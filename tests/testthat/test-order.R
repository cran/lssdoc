# The order in which the respondent meets the answers, the subquestions,
# the questions and the groups of a survey: random, alphabetical, codes kept
# at their place, randomization groups. One reader of the attributes
# (lss_item_order(), lss_keep_codes()), the sentences built from it, and
# what both layouts of render_documentation() print.

od_q <- function(type, ...) {
  a <- c(...)
  list(
    type = type,
    attributes = if (length(a)) {
      data.frame(attribute = names(a), value = unname(a), language = "",
                 stringsAsFactors = FALSE)
    } else {
      NULL
    }
  )
}
od_theme <- function(lang = "en") {
  th <- lss_render_theme()
  th$chrome <- lss_chrome_strings(lang)
  th
}

# ---- The rule ----------------------------------------------------------------

test_that("a list reads answer_order, else random_order, else alphasort", {
  for (type in c("L", "!", "O")) {
    expect_null(lss_item_order(od_q(type)), info = type)
    expect_null(lss_item_order(od_q(type, answer_order = "normal")), info = type)
    expect_identical(lss_item_order(od_q(type, answer_order = "random")),
                     "random", info = type)
    expect_identical(lss_item_order(od_q(type, answer_order = "alphabetical")),
                     "alphabetical", info = type)
    expect_identical(
      lss_item_order(od_q(type, answer_order = "random_alphabetical")),
      "random_alphabetical", info = type
    )
  }
  # The older attributes, merged into answer_order by the import of
  # LimeSurvey: a value neither empty nor 0 is on, random wins.
  expect_identical(lss_item_order(od_q("L", random_order = "1")), "random")
  expect_null(lss_item_order(od_q("L", random_order = "0")))
  expect_identical(lss_item_order(od_q("L", alphasort = "1")), "alphabetical")
  expect_null(lss_item_order(od_q("L", alphasort = "0")))
  expect_identical(lss_item_order(od_q("!", random_order = "1", alphasort = "1")),
                   "random")
  expect_identical(lss_item_order(od_q("O", random_order = "0", alphasort = "1")),
                   "alphabetical")
  # An answer_order that is set is the one read.
  expect_null(lss_item_order(od_q("L", answer_order = "normal",
                                  random_order = "1")))
  expect_identical(lss_item_order(od_q("L", answer_order = "alphabetical",
                                       random_order = "1")), "alphabetical")
  # An empty answer_order is not set.
  expect_identical(lss_item_order(od_q("L", answer_order = "",
                                       alphasort = "1")), "alphabetical")
})

test_that("a multiple choice and a ranking read subquestion_order, random_order wins", {
  for (type in c("M", "P", "R")) {
    expect_null(lss_item_order(od_q(type)), info = type)
    expect_null(lss_item_order(od_q(type, subquestion_order = "normal")),
                info = type)
    expect_identical(lss_item_order(od_q(type, subquestion_order = "random")),
                     "random", info = type)
    expect_identical(
      lss_item_order(od_q(type, subquestion_order = "alphabetical")),
      "alphabetical", info = type
    )
    expect_identical(
      lss_item_order(od_q(type, subquestion_order = "random_alphabetical")),
      "random_alphabetical", info = type
    )
    expect_identical(lss_item_order(od_q(type, random_order = "1")),
                     "random", info = type)
    expect_null(lss_item_order(od_q(type, random_order = "0")), info = type)
    expect_identical(
      lss_item_order(od_q(type, subquestion_order = "alphabetical",
                          random_order = "1")),
      "random", info = type
    )
    expect_identical(
      lss_item_order(od_q(type, subquestion_order = "normal",
                          random_order = "1")),
      "random", info = type
    )
  }
})

test_that("an array, a multiple numeric and a multiple short text read random_order", {
  for (type in c("A", "B", "C", "E", "F", "H", "1", ":", ";", "K", "Q")) {
    expect_null(lss_item_order(od_q(type)), info = type)
    expect_identical(lss_item_order(od_q(type, random_order = "1")),
                     "random", info = type)
    expect_null(lss_item_order(od_q(type, random_order = "0")), info = type)
  }
})

test_that("an order attribute on a type that does not have it is not read", {
  # The lists have no subquestion_order, the multiple choice and the
  # ranking no answer_order nor alphasort, the arrays only random_order.
  expect_null(lss_item_order(od_q("L", subquestion_order = "random")))
  expect_null(lss_item_order(od_q("M", answer_order = "random")))
  expect_null(lss_item_order(od_q("M", alphasort = "1")))
  expect_null(lss_item_order(od_q("R", answer_order = "random")))
  expect_null(lss_item_order(od_q("R", answer_order = "alphabetical",
                                  subquestion_order = "normal")))
  expect_null(lss_item_order(od_q("F", subquestion_order = "random")))
  expect_null(lss_item_order(od_q("A", answer_order = "random")))
  expect_null(lss_item_order(od_q("K", alphasort = "1")))
  # No type, or types without items to order.
  expect_null(lss_item_order(list()))
  expect_null(lss_item_order(list(type = NA_character_)))
  for (type in c("N", "S", "T", "U", "D", "Y", "G", "5", "X", "*", "|", "J")) {
    expect_null(lss_item_order(od_q(type, random_order = "1",
                                    answer_order = "random",
                                    subquestion_order = "random")),
                info = type)
  }
})

test_that("the codes kept at their place are split at ;, trimmed, the empty ones dropped", {
  expect_identical(lss_keep_codes(od_q("L")), character(0))
  expect_identical(lss_keep_codes(od_q("L", keep_codes_order = "")), character(0))
  expect_identical(lss_keep_codes(od_q("L", keep_codes_order = "A1")), "A1")
  expect_identical(lss_keep_codes(od_q("M", keep_codes_order = " A1; ;A3;")),
                   c("A1", "A3"))
  expect_identical(lss_keep_codes(od_q("M", keep_codes_order = ";;")),
                   character(0))
})

# ---- The sentences -----------------------------------------------------------

test_that("the note of a question names its order, then the codes kept at their place", {
  th <- od_theme()
  ch <- th$chrome
  expect_null(lss_order_note(od_q("L"), th))
  expect_identical(lss_order_note(od_q("L", answer_order = "random"), th),
                   ch$value_order_random)
  expect_identical(lss_order_note(od_q("M", subquestion_order = "alphabetical"), th),
                   ch$value_order_alphabetical)
  expect_identical(lss_order_note(od_q("O", answer_order = "random_alphabetical"), th),
                   ch$value_order_random_alphabetical)
  expect_identical(lss_order_note(od_q("R", random_order = "1"), th),
                   ch$value_order_random)
  for (type in c("F", "K", "Q", ":")) {
    expect_identical(lss_order_note(od_q(type, random_order = "1"), th),
                     ch$value_order_subquestions_random, info = type)
  }
  expect_identical(
    lss_order_note(od_q("L", answer_order = "random",
                        keep_codes_order = "A1; ;A3;"), th),
    "Labels shown in random order. Codes kept at their original position: A1, A3"
  )
  expect_identical(
    lss_order_note(od_q("K", random_order = "1", keep_codes_order = "WKND"), th),
    "Subquestions shown in random order. Codes kept at their original position: WKND"
  )
  # Without an order, the codes kept at their place print nothing.
  expect_null(lss_order_note(od_q("L", keep_codes_order = "A1"), th))
  expect_null(lss_order_note(od_q("L", answer_order = "normal",
                                  keep_codes_order = "A1"), th))
  # Empty entries only: the order alone.
  expect_identical(lss_order_note(od_q("L", answer_order = "random",
                                       keep_codes_order = " ; "), th),
                   ch$value_order_random)
})

test_that("a randomization group counts when two questions or more share its name", {
  mk <- function(code, type, group) {
    q <- od_q(type, random_group = group)
    q$code <- code
    q
  }
  model <- list(groups = list(
    list(randomization_group = "G1", questions = list(
      mk("a", "N", "rg1"), mk("b", "S", "rg1"), mk("c", "N", "alone"),
      mk("d", "*", "eq"), mk("e", "N", "")
    )),
    list(randomization_group = "", questions = list(
      mk("f", "*", "eq"), mk("g", "L", "rg2"), mk("h", "X", "rg2"),
      mk("i", "N", "RG1")
    )),
    list(randomization_group = "G1", questions = list()),
    list(randomization_group = "G2", questions = list()),
    list(randomization_group = NA_character_, questions = list())
  ))
  shared <- lss_random_group_names(model)
  # Names compared as stored; an equation has no randomization group.
  expect_identical(shared$questions, c("rg1", "rg2"))
  expect_identical(shared$groups, "G1")
  empty <- lss_random_group_names(NULL)
  expect_identical(empty$questions, character(0))
  expect_identical(empty$groups, character(0))

  th <- od_theme()
  expect_identical(
    lss_random_group_note(model$groups[[1]]$questions[[1]], th, shared$questions),
    "Shuffled with the other questions of the randomization group \"rg1\""
  )
  expect_null(lss_random_group_note(model$groups[[1]]$questions[[3]], th,
                                    shared$questions))
  expect_null(lss_random_group_note(model$groups[[1]]$questions[[5]], th,
                                    shared$questions))
  expect_null(lss_random_group_note(od_q("N"), th, shared$questions))
  # An equation never, whatever the file holds.
  eq <- od_q("*", random_group = "rg1")
  expect_null(lss_random_group_note(eq, th, "rg1"))
  expect_identical(
    lss_group_random_note(model$groups[[1]], th, shared$groups),
    "Shuffled with the other question groups of the randomization group \"G1\""
  )
  expect_null(lss_group_random_note(model$groups[[2]], th, shared$groups))
  expect_null(lss_group_random_note(model$groups[[4]], th, shared$groups))
  expect_null(lss_group_random_note(model$groups[[5]], th, shared$groups))
  expect_null(lss_group_random_note(list(), th, shared$groups))
})

test_that("the strings of the order are those of the five packs", {
  want <- list(
    value_order_random_alphabetical = c(
      en = "Labels shown in alphabetical order, from A to Z or from Z to A at random",
      fr = "Libell\u00E9s pr\u00E9sent\u00E9s par ordre alphab\u00E9tique, de A \u00E0 Z ou de Z \u00E0 A au hasard",
      de = "Beschriftungen in alphabetischer Reihenfolge, zuf\u00E4llig von A bis Z oder von Z bis A",
      es = "Etiquetas en orden alfab\u00E9tico, de la A a la Z o de la Z a la A al azar",
      it = "Etichette in ordine alfabetico, dalla A alla Z o dalla Z alla A a caso"
    ),
    value_order_subquestions_random = c(
      en = "Subquestions shown in random order",
      fr = "Sous-questions pr\u00E9sent\u00E9es dans un ordre al\u00E9atoire",
      de = "Teilfragen in zuf\u00E4lliger Reihenfolge",
      es = "Subpreguntas en orden aleatorio",
      it = "Sotto-domande in ordine casuale"
    ),
    value_order_keep_fmt = c(
      en = "Codes kept at their original position: %s",
      fr = "Codes conserv\u00E9s \u00E0 leur position d\u2019origine\u00A0: %s",
      de = "Codes, die ihre urspr\u00FCngliche Position behalten: %s",
      es = "C\u00F3digos que mantienen su posici\u00F3n original: %s",
      it = "Codici mantenuti nella posizione originale: %s"
    ),
    value_order_random_group_fmt = c(
      en = "Shuffled with the other questions of the randomization group \"%s\"",
      fr = "M\u00E9lang\u00E9e avec les autres questions du groupe al\u00E9atoire \u00AB\u00A0%s\u00A0\u00BB",
      de = "Wird mit den anderen Fragen der Randomisierungsgruppe \u201E%s\u201C gemischt",
      es = "Se mezcla con las dem\u00E1s preguntas del grupo de aleatorizaci\u00F3n \u00AB%s\u00BB",
      it = "Mescolata con le altre domande del gruppo di randomizzazione \u00AB%s\u00BB"
    ),
    group_random_fmt = c(
      en = "Shuffled with the other question groups of the randomization group \"%s\"",
      fr = "M\u00E9lang\u00E9 avec les autres groupes de questions du groupe al\u00E9atoire \u00AB\u00A0%s\u00A0\u00BB",
      de = "Wird mit den anderen Fragengruppen der Randomisierungsgruppe \u201E%s\u201C gemischt",
      es = "Se mezcla con los dem\u00E1s grupos de preguntas del grupo de aleatorizaci\u00F3n \u00AB%s\u00BB",
      it = "Mescolato con gli altri gruppi di domande del gruppo di randomizzazione \u00AB%s\u00BB"
    )
  )
  for (key in names(want)) {
    for (lg in names(want[[key]])) {
      expect_identical(lss_chrome_strings(lg)[[key]], want[[key]][[lg]],
                       info = paste(key, lg))
    }
  }
})

# ---- The documents -----------------------------------------------------------

od_set <- function(lss, code, attr, value) {
  qa <- lss$question_attributes
  id <- lss$questions$qid[lss$questions$title == code]
  hit <- qa$qid == id & qa$attribute == attr
  if (any(hit)) {
    qa$value[hit] <- value
  } else {
    qa <- rbind(qa, data.frame(qid = id, attribute = attr, value = value,
                               language = "", stringsAsFactors = FALSE))
  }
  lss$question_attributes <- qa
  lss
}

# The demo cut to the questions the tests read, with an order on each kind
# of item and codes kept at their place. Five questions share the
# randomization group rg1 (two numbers, a ranking, a multiple choice and an
# array) and one question alone holds solo. Three groups share G1 (the
# group 2359 has a condition) and one group alone holds G2.
od_lss <- function() {
  lss <- demo_lss()
  lss <- od_set(lss, "healthself", "answer_order", "random_alphabetical")
  lss <- od_set(lss, "smoking", "random_order", "1")
  lss <- od_set(lss, "smoking", "alphasort", "1")
  lss <- od_set(lss, "education", "alphasort", "1")
  lss <- od_set(lss, "workstatus", "keep_codes_order", "1; ;3;")
  lss <- od_set(lss, "supportsources", "random_order", "1")
  lss <- od_set(lss, "socialmedia", "answer_order", "alphabetical")
  lss <- od_set(lss, "loneliness", "random_order", "1")
  lss <- od_set(lss, "sleephours", "random_order", "1")
  lss <- od_set(lss, "sleephours", "keep_codes_order", "WKND")
  lss <- od_set(lss, "weeklyhours", "subquestion_order", "random")
  lss <- od_set(lss, "height", "random_group", "rg1")
  lss <- od_set(lss, "weight", "random_group", "rg1")
  lss <- od_set(lss, "devicerank", "random_group", "rg1")
  lss <- od_set(lss, "socialmedia", "random_group", "rg1")
  lss <- od_set(lss, "loneliness", "random_group", "rg1")
  lss <- od_set(lss, "age", "random_group", "solo")
  lss$groups$randomization_group[lss$groups$gid %in% c("2358", "2359", "2360")] <- "G1"
  lss$groups$randomization_group[lss$groups$gid == "2357"] <- "G2"
  keep <- c("age", "height", "weight", "education", "langhome", "healthself",
            "smoking", "sleephours", "loneliness", "incomefeel",
            "supportsources", "workstatus", "weeklyhours", "socialmedia",
            "devicerank")
  lss$questions <- lss$questions[lss$questions$title %in% keep, , drop = FALSE]
  lss
}

od_render <- function(template) parity_render(od_lss(), template, key = "order")
od_card <- function(var) parity_card_rows(od_render("cards"), var)
od_value <- function(rows, label = "Value") {
  Filter(function(r) identical(r[1], label), rows)[[1]]
}
# The text of the "Order" row of the table among the rows of the question
# `code`: from its first row (the row that carries its number) to the next
# group or the next row that carries another number, "" when there is none.
od_table_order <- function(code) {
  grid <- parity_table_grid(od_render("table"))
  hit <- grep(paste0("^", code, "(\\[|$)"), grid[, "Variable"])
  no <- sub("\\..*$", "", grid[hit[1], "No"])
  i <- which(grid[, "No"] == no | startsWith(grid[, "No"], paste0(no, ".")))[1]
  last <- i
  while (last < nrow(grid)) {
    nx <- grid[last + 1L, ]
    if (nx[["Field"]] == "Group") break
    if (!(nx[["No"]] %in% c("", no) || startsWith(nx[["No"]], paste0(no, ".")))) break
    last <- last + 1L
  }
  blk <- grid[i:last, , drop = FALSE]
  o <- which(blk[, "Field"] == "Order")
  if (!length(o)) return("")
  expect_length(o, 1L)
  unname(blk[o, "en"])
}

test_that("the cards print the order on the header of the answers or the options", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  ch <- lss_chrome_strings("en")
  rnd <- ch$value_order_random
  alpha <- ch$value_order_alphabetical
  ralpha <- ch$value_order_random_alphabetical
  sub <- ch$value_order_subquestions_random
  # Lists.
  expect_identical(od_value(od_card("healthself")), c("Value", ralpha, ralpha))
  # langhome keeps the code 5 of the demo at its place.
  lh <- paste0(ralpha, ". Codes kept at their original position: 5")
  expect_identical(od_value(od_card("langhome")), c("Value", lh, lh))
  expect_identical(od_value(od_card("smoking")), c("Value", rnd, rnd))
  expect_identical(od_value(od_card("education")), c("Value", alpha, alpha))
  expect_identical(od_value(od_card("incomefeel")), c("Value", "", ""))
  keep <- paste0(rnd, ". Codes kept at their original position: 1, 3")
  expect_identical(od_value(od_card("workstatus")), c("Value", keep, keep))
  # Multiple choice: random_order wins over subquestion_order = normal; an
  # answer_order is not read.
  expect_identical(od_value(od_card("supportsources[*]"), "Options (4)"),
                   c("Options (4)", rnd, rnd))
  expect_identical(od_value(od_card("socialmedia[*]"), "Options (5)"),
                   c("Options (5)", rnd, rnd))
  # Ranking.
  expect_identical(od_value(od_card("devicerank[*]")), c("Value", alpha, alpha))
  # Each card of an array, of a multiple numeric: after the descriptor.
  for (v in c("loneliness[COMP]", "loneliness[ISOL]")) {
    n <- paste0("5-point scale (1 to 5). ", sub)
    expect_identical(od_value(od_card(v)), c("Value", n, n), info = v)
  }
  k <- paste0("Numeric input. ", sub, ". Codes kept at their original position: WKND")
  expect_identical(od_value(od_card("sleephours[WEEK]")), c("Value", k, k))
  # A multiple short text with a subquestion_order: not read.
  expect_identical(od_value(od_card("weeklyhours[WORK]")),
                   c("Value", "Free text (single line)", "Free text (single line)"))
})

test_that("the table prints the order in the Order row of each question", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  ch <- lss_chrome_strings("en")
  rnd <- ch$value_order_random
  alpha <- ch$value_order_alphabetical
  ralpha <- ch$value_order_random_alphabetical
  sub <- ch$value_order_subquestions_random
  grp <- "Shuffled with the other questions of the randomization group \"rg1\""
  expect_identical(od_table_order("healthself"), ralpha)
  expect_identical(od_table_order("langhome"),
                   paste0(ralpha, ". Codes kept at their original position: 5"))
  expect_identical(od_table_order("smoking"), rnd)
  expect_identical(od_table_order("education"), alpha)
  expect_identical(od_table_order("incomefeel"), "")
  expect_identical(od_table_order("workstatus"),
                   paste0(rnd, ". Codes kept at their original position: 1, 3"))
  expect_identical(od_table_order("supportsources"), rnd)
  expect_identical(od_table_order("socialmedia"), paste0(rnd, ". ", grp))
  expect_identical(od_table_order("loneliness"), paste0(sub, ". ", grp))
  expect_identical(od_table_order("sleephours"),
                   paste0(sub, ". Codes kept at their original position: WKND"))
  expect_identical(od_table_order("weeklyhours"), "")
  # The order of the items, then the randomization group.
  expect_identical(od_table_order("devicerank"), paste0(alpha, ". ", grp))
  # A question without answers in a shared randomization group; a name held
  # by one question alone moves nothing.
  expect_identical(od_table_order("height"), grp)
  expect_identical(od_table_order("weight"), grp)
  expect_identical(od_table_order("age"), "")
})

test_that("the Order row of an array comes once, after its last subquestion", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  grid <- parity_table_grid(od_render("table"))
  rows <- grep("^loneliness\\[", grid[, "Variable"])
  o <- which(grid[, "Field"] == "Order")
  after <- o[o > max(rows)][1]
  expect_true(all(o[o < max(rows)] < min(rows)))
  # Right after the row of the last subquestion (an array of type A has
  # no value rows: its scale is the token of the Value cell).
  expect_identical(after, max(rows) + 1L)
  expect_identical(unname(grid[after, "Value"]), "")
})

test_that("the cards print the randomization group in an Order row before the Value rows", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  grp <- "Shuffled with the other questions of the randomization group \"rg1\""
  labels <- function(rows) vapply(rows, function(r) r[1], "")
  rows <- od_card("height")
  expect_identical(labels(rows),
                   c("Language", "Question", "Help", "Suffix", "Validation",
                     "Order", "Value"))
  expect_identical(rows[[6]], c("Order", grp, grp))
  rows <- od_card("weight")
  expect_identical(Filter(function(r) identical(r[1], "Order"), rows),
                   list(c("Order", grp, grp)))
  # The ranking: its items keep their note, the Order row comes before the
  # positions.
  rows <- od_card("devicerank[*]")
  lb <- labels(rows)
  expect_identical(lb[1:4], c("Language", "Question", "Order", "Positions (4)"))
  expect_identical(rows[[3]], c("Order", grp, grp))
  # A multiple choice: before its options; each card of an array: before
  # its Value rows.
  lb <- labels(od_card("socialmedia[*]"))
  expect_identical(lb[which(lb == "Order") + 1L], "Options (5)")
  for (v in c("loneliness[COMP]", "loneliness[LEFT]")) {
    rows <- od_card(v)
    lb <- labels(rows)
    expect_identical(lb[which(lb == "Order") + 1L], "Value", info = v)
    expect_identical(rows[[which(lb == "Order")]], c("Order", grp, grp), info = v)
  }
  # A name held by one question alone, then a question without a name.
  expect_false("Order" %in% labels(od_card("age")))
  expect_false("Order" %in% labels(od_card("healthself")))
})

test_that("a group in a shared randomization group gets a line where its condition goes", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  line <- "Shuffled with the other question groups of the randomization group \"G1\""
  # Cards: the paragraph right under the heading, after the condition.
  ct <- od_render("cards")$content
  at <- function(name) which(ct == name)[1]
  expect_identical(ct[at("Health, well-being and habits") + 1L], line)
  expect_identical(ct[at("Studies, work and social environment") + 1L], line)
  i <- at("Resources, constraints and daily life")
  expect_identical(ct[i + 1L], "Filter: age \u2265 18")
  expect_identical(ct[i + 2L], line)
  expect_identical(sum(ct == line), 3L)
  expect_false(any(grepl("\"G2\"", ct, fixed = TRUE)))
  # Table: a row under the group row, after the row of its condition.
  grid <- parity_table_grid(od_render("table"))
  g <- function(name) which(grid[, "Field"] == "Group" & grid[, "en"] == name)
  expect_identical(unname(grid[g("Health, well-being and habits") + 1L, "en"]), line)
  expect_identical(unname(grid[g("Studies, work and social environment") + 1L, "en"]), line)
  i <- g("Resources, constraints and daily life")
  expect_identical(unname(grid[i + 1L, "en"]), "Filter: age \u2265 18")
  expect_identical(unname(grid[i + 2L, c("Field", "en", "fr")]), c("", line, line))
  expect_identical(sum(grid[, "en"] == line), 3L)
  expect_false(any(grepl("\"G2\"", grid, fixed = TRUE)))
})

test_that("the sentences of the order follow the chrome language in both layouts", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  lss <- od_lss()
  lss$questions <- lss$questions[lss$questions$title %in%
                                   c("height", "weight", "sleephours",
                                     "healthself"), , drop = FALSE]
  for (lg in c("en", "fr", "de", "es", "it")) {
    ch <- lss_chrome_strings(lg)
    want <- c(
      sprintf(ch$value_order_random_group_fmt, "rg1"),
      sprintf(ch$group_random_fmt, "G1"),
      ch$value_order_random_alphabetical,
      paste0(ch$value_order_subquestions_random, ". ",
             sprintf(ch$value_order_keep_fmt, "WKND"))
    )
    for (template in c("cards", "table")) {
      out <- tempfile(fileext = ".docx")
      suppressMessages(suppressWarnings(render_documentation(
        lss, out, languages = "en", template = template, chrome_lang = lg,
        show_audit = FALSE
      )))
      doc <- parity_read_docx(out)
      unlink(out)
      for (w in want) {
        expect_true(any(vapply(doc$content, function(x) grepl(w, x, fixed = TRUE),
                               logical(1))),
                    info = paste(lg, template, w))
      }
    }
  }
})
