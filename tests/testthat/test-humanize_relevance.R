test_that("trivial relevance values map to 'All'", {
  expect_identical(lssdoc:::lss_humanize_relevance("1"), "All")
  expect_identical(lssdoc:::lss_humanize_relevance(""), "All")
  expect_identical(lssdoc:::lss_humanize_relevance(NA_character_), "All")
  expect_identical(lssdoc:::lss_humanize_relevance(NULL), "All")
})

test_that("LimeSurvey is_empty / !is_empty idioms become plain text", {
  expect_identical(
    lssdoc:::lss_humanize_relevance("is_empty(foo.NAOK)"),
    "foo is empty"
  )
  expect_identical(
    lssdoc:::lss_humanize_relevance("!is_empty(foo.NAOK)"),
    "foo is answered"
  )
})

test_that("is_noanswer(X.NAOK, X.sgqa) reads like is_empty(X.NAOK)", {
  # LimeSurvey 7.14.0 compiles the condition "No answer" on a question of
  # type L, O, G, Y or 5 to is_noanswer(); earlier releases wrote
  # is_empty(). Both get the same wording, in every chrome language.
  expect_identical(
    lssdoc:::lss_humanize_relevance("((is_noanswer(Q1.NAOK, Q1.sgqa)))"),
    "Q1 is empty"
  )
  for (lg in c("en", "fr", "de", "es", "it")) {
    th <- list(chrome = lssdoc:::lss_chrome_strings(lg))
    expect_identical(
      lssdoc:::lss_humanize_relevance(
        "is_noanswer(Q1.NAOK, Q1.sgqa) || Q2.NAOK == 1", theme = th),
      lssdoc:::lss_humanize_relevance(
        "is_empty(Q1.NAOK) || Q2.NAOK == 1", theme = th)
    )
    # The readable questionnaire prints it simplified, not as "filtered".
    expect_identical(
      lssdoc:::lss_q_filter("((is_noanswer(Q1.NAOK, Q1.sgqa)))", th),
      lssdoc:::lss_q_filter("((is_empty(Q1.NAOK)))", th)
    )
  }
  expect_false(lssdoc:::lss_q_filter_unsimplified(
    lssdoc:::lss_humanize_relevance("is_noanswer(Q1.NAOK, Q1.sgqa)")))
  # The negated form and a call on two different questions stay raw.
  expect_match(
    lssdoc:::lss_humanize_relevance("!is_noanswer(Q1.NAOK, Q1.sgqa)"),
    "is_noanswer(", fixed = TRUE
  )
  expect_match(
    lssdoc:::lss_humanize_relevance("is_noanswer(Q1.NAOK, Q2.sgqa)"),
    "is_noanswer(", fixed = TRUE
  )
})

test_that("the !is_empty(X.NAOK) && (X.NAOK == N) idiom is collapsed", {
  # The exact pattern the LimeSurvey conditional designer emits.
  expect_identical(
    lssdoc:::lss_humanize_relevance(
      "(((!is_empty(filiere.NAOK) && (filiere.NAOK == 2))))"
    ),
    "filiere = 2"
  )
  # Right-side variant.
  expect_identical(
    lssdoc:::lss_humanize_relevance(
      "(filiere.NAOK == 2) && !is_empty(filiere.NAOK)"
    ),
    "filiere = 2"
  )
  # Other comparison operators. `>=` is rendered with the Unicode
  # math symbol U+2265 so the cell reads at a glance.
  expect_identical(
    lssdoc:::lss_humanize_relevance(
      "!is_empty(age.NAOK) && (age.NAOK >= 18)"
    ),
    "age \u2265 18"
  )
})

test_that("the idiom is collapsed per variable, not across variables", {
  # Two different variables: not the LimeSurvey self-guard, must stay.
  expect_identical(
    lssdoc:::lss_humanize_relevance("!is_empty(a.NAOK) && (b.NAOK == 1)"),
    "a is answered AND (b = 1)"
  )
  # Chained guards: each variable's guard collapses with its own comparison.
  expect_identical(
    lssdoc:::lss_humanize_relevance(
      "!is_empty(a.NAOK) && (a.NAOK == 1) && !is_empty(b.NAOK) && (b.NAOK > 0)"
    ),
    "a = 1 AND b > 0"
  )
})

test_that("operators are normalized to plain English / unicode", {
  expect_match(
    lssdoc:::lss_humanize_relevance("foo.NAOK != 1"),
    "foo \u2260 1"
  )
  expect_match(
    lssdoc:::lss_humanize_relevance("foo.NAOK == 1 || bar.NAOK == 2"),
    "foo = 1 OR bar = 2"
  )
})

test_that("unparseable expressions are returned trimmed but otherwise intact", {
  # Function we do not know stays in place; .NAOK is still stripped.
  expect_identical(
    lssdoc:::lss_humanize_relevance("count(a.NAOK, b.NAOK) > 0"),
    "count(a, b) > 0"
  )
})

test_that("repeated `X == v` clauses on the same variable collapse to a set", {
  expect_identical(
    lssdoc:::lss_humanize_relevance("a.NAOK == 1 || a.NAOK == 2"),
    "a \u2208 {1, 2}"
  )
  expect_identical(
    lssdoc:::lss_humanize_relevance("a.NAOK == 1 || a.NAOK == 2 || a.NAOK == 3"),
    "a \u2208 {1, 2, 3}"
  )
  # Negation form: `&&` and `!=` collapse to `X \u2209 {...}`.
  expect_identical(
    lssdoc:::lss_humanize_relevance("a.NAOK != 1 && a.NAOK != 2"),
    "a \u2209 {1, 2}"
  )
})

test_that("set collapse only fires on the SAME variable", {
  # Different variables stay disjoined.
  expect_identical(
    lssdoc:::lss_humanize_relevance("a.NAOK == 1 || b.NAOK == 2"),
    "a = 1 OR b = 2"
  )
})

test_that("paired bounds collapse to an encased range", {
  expect_identical(
    lssdoc:::lss_humanize_relevance("age.NAOK >= 18 && age.NAOK <= 65"),
    "18 \u2264 age \u2264 65"
  )
  # Strict variant.
  expect_identical(
    lssdoc:::lss_humanize_relevance("age.NAOK > 0 && age.NAOK < 100"),
    "0 < age < 100"
  )
  # Mixed strictness.
  expect_identical(
    lssdoc:::lss_humanize_relevance("age.NAOK >= 18 && age.NAOK < 100"),
    "18 \u2264 age < 100"
  )
})

test_that("range collapse only fires on the SAME variable", {
  expect_identical(
    lssdoc:::lss_humanize_relevance("a.NAOK >= 1 && b.NAOK <= 5"),
    "a \u2265 1 AND b \u2264 5"
  )
})

test_that("intval(X.NAOK) is unwrapped to X", {
  expect_identical(
    lssdoc:::lss_humanize_relevance("intval(age.NAOK) > 18"),
    "age > 18"
  )
  # Spaces inside the function are tolerated.
  expect_identical(
    lssdoc:::lss_humanize_relevance("intval( age.NAOK ) == 0"),
    "age = 0"
  )
})

test_that("strlen(X.NAOK) > 0 maps to the same chrome as !is_empty(X.NAOK)", {
  expect_identical(
    lssdoc:::lss_humanize_relevance("strlen(comment.NAOK) > 0"),
    "comment is answered"
  )
  expect_identical(
    lssdoc:::lss_humanize_relevance("strlen(comment.NAOK) == 0"),
    "comment is empty"
  )
})

test_that("regexMatch(\"pat\", X.NAOK) becomes a predicate", {
  expect_identical(
    lssdoc:::lss_humanize_relevance(
      'regexMatch("^[A-Z]+$", code.NAOK)'
    ),
    'code matches "^[A-Z]+$"'
  )
})

test_that("quotes around scalar answer codes are dropped", {
  # A bare code reads cleaner than a string literal; the Value section
  # already documents what the code means.
  expect_identical(
    lssdoc:::lss_humanize_relevance('workstatus.NAOK == "1"'),
    "workstatus = 1"
  )
  expect_identical(
    lssdoc:::lss_humanize_relevance('role.NAOK == "ST2"'),
    "role = ST2"
  )
  # Set notation and ranges drop the quotes too.
  expect_identical(
    lssdoc:::lss_humanize_relevance('a.NAOK == "1" || a.NAOK == "2"'),
    "a ∈ {1, 2}"
  )
  # Quotes are kept when the value contains whitespace, and around regex
  # patterns (a multi-word string and a pattern stay delimited).
  expect_identical(
    lssdoc:::lss_humanize_relevance('region.NAOK == "New York"'),
    'region = "New York"'
  )
  expect_identical(
    lssdoc:::lss_humanize_relevance('regexMatch("a b", code.NAOK)'),
    'code matches "a b"'
  )
})

test_that("that.X group references lose the structural prefix", {
  expect_identical(
    lssdoc:::lss_humanize_relevance("that.q1.NAOK == 1"),
    "q1 = 1"
  )
})

test_that("count(...) stays but its .NAOK markers are stripped", {
  # The "at least N of {...}" rewrite is intentionally not performed
  # (low frequency, requires careful chrome). The function name stays
  # but the .NAOK noise inside the args is cleaned up so the cell
  # reads as `count(a, b, c) \u2265 2`.
  expect_identical(
    lssdoc:::lss_humanize_relevance("count(a.NAOK, b.NAOK, c.NAOK) >= 2"),
    "count(a, b, c) \u2265 2"
  )
})

test_that("AND, OR, is answered, is empty localize via theme$chrome", {
  fr_theme <- list(chrome = lssdoc:::lss_chrome_strings("fr"))
  expect_identical(
    lssdoc:::lss_humanize_relevance(
      "!is_empty(a.NAOK) && b.NAOK == 1",
      theme = fr_theme
    ),
    "a est renseign\u00E9 ET b = 1"
  )
  expect_identical(
    lssdoc:::lss_humanize_relevance(
      "is_empty(a.NAOK) || b.NAOK == 1",
      theme = fr_theme
    ),
    "a est vide OU b = 1"
  )
  de_theme <- list(chrome = lssdoc:::lss_chrome_strings("de"))
  expect_identical(
    lssdoc:::lss_humanize_relevance(
      "a.NAOK == 1 || a.NAOK == 2",
      theme = de_theme
    ),
    "a \u2208 {1, 2}"
  )
  # Trivial expressions localize the `All` token.
  expect_identical(
    lssdoc:::lss_humanize_relevance("1", theme = fr_theme),
    "Toutes"
  )
})

test_that("a condition typed without .NAOK reads like its .NAOK form", {
  en <- list(chrome = lssdoc:::lss_chrome_strings("en"))
  fr <- list(chrome = lssdoc:::lss_chrome_strings("fr"))
  h <- function(x, theme = en) lssdoc:::lss_humanize_relevance(x, theme)
  expect_identical(h('workstatus == "1"'), "workstatus = 1")
  expect_identical(h("age >= 18"), "age \u2265 18")
  # The words and / or are read like && / ||: the chrome prints them.
  expect_identical(h('gender == "F" and age > 25'), "gender = F AND age > 25")
  expect_identical(h('gender == "F" and age > 25'),
                   h('gender.NAOK == "F" && age.NAOK > 25'))
  expect_identical(h('gender == "F" AND age > 25', fr),
                   "gender = F ET age > 25")
  expect_identical(h('workstatus == "1" or workstatus == "2"'),
                   h('workstatus.NAOK == "1" || workstatus.NAOK == "2"'))
  expect_identical(h('a == "x y"'), "a = \"x y\"")
  expect_identical(h('a.NAOK == "x y"'), "a = \"x y\"")
  # Every operator; a name glued to the operator.
  expect_identical(h("a!=1 Or b < 2 or c<=3 or d > 4"),
                   "a \u2260 1 OR b < 2 OR c \u2264 3 OR d > 4")
  # Nothing inside a string is read, a quote next to a name included.
  expect_identical(h('note == "black and white"'),
                   "note = \"black and white\"")
  expect_identical(h('note == "x or y > 2" and n > 1'),
                   "note = \"x or y > 2\" AND n > 1")
  expect_identical(lssdoc:::lss_canonical_relevance('"a" == b'),
                   '"a" == b')
  expect_identical(
    lssdoc:::lss_canonical_relevance('a == "\\"q\\" and" or b == 1'),
    'a.NAOK == "\\"q\\" and" || b.NAOK == 1'
  )
  # Not a name in a function call, a literal on the left, a textual
  # operator, a name already in its .NAOK form.
  expect_identical(lssdoc:::lss_canonical_relevance("count(a, b) > 1"),
                   "count(a, b) > 1")
  expect_identical(lssdoc:::lss_canonical_relevance("1 == a"), "1 == a")
  expect_identical(lssdoc:::lss_canonical_relevance("a eq 1"), "a eq 1")
  expect_identical(lssdoc:::lss_canonical_relevance("a.NAOK == 1"),
                   "a.NAOK == 1")
  expect_identical(lssdoc:::lss_canonical_relevance("Q1_SQ001 > 2"),
                   "Q1_SQ001.NAOK > 2")
  expect_identical(h("count(a.NAOK, b.NAOK) > 1"), "count(a, b) > 1")
  # The readable questionnaire prints it, simplified.
  expect_identical(lssdoc:::lss_q_filter('((workstatus == "1"))', en),
                   "if workstatus = 1")
  expect_identical(
    lssdoc:::lss_q_filter('gender == "F" and age > 25', en),
    "if gender = F AND age > 25"
  )
})
