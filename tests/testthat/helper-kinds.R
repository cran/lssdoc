# A specification modelled on issues #4 and #5: an array of texts holding
# one amount per row with a column total, an array of numbers, and a hidden
# equation summing two cells of the first. One language, or two.
kinds_spec <- function(languages = "fr") {
  two <- length(languages) > 1L
  tr <- function(fr, en) {
    if (!two) return(fr)
    stats::setNames(as.list(c(fr, en)[seq_along(languages)]), languages)
  }
  same <- function(x) {
    if (!two) return(x)
    stats::setNames(as.list(rep(x, length(languages))), languages)
  }
  items <- function(codes, fr, en) {
    lapply(seq_along(codes), function(k) {
      list(code = codes[[k]], text = tr(fr[[k]], en[[k]]))
    })
  }
  expr <- paste0("{if(is_empty(Q1_a_1.NAOK), 0, Q1_a_1.NAOK) + ",
                 "if(is_empty(Q1_b_1.NAOK), 0, Q1_b_1.NAOK)}")
  lss_spec(
    title = tr("Montants", "Amounts"),
    languages = languages,
    groups = list(list(
      title = tr("Budget", "Budget"),
      questions = list(
        list(code = "Q1", kind = "arraytext",
             text = tr("Vos d\u00E9penses", "Your expenses"),
             rows = items(c("a", "b", "c", "d", "e"),
                          c("Loyer", "Repas", "Transport", "Sant\u00E9",
                            "Autres"),
                          c("Rent", "Meals", "Transport", "Health",
                            "Other")),
             columns = items("1", "Montant", "Amount"),
             attributes = list(numbers_only = "1", show_totals = "C",
                               input_size = "5", maximum_chars = "5",
                               answer_width = "70", input_boxes = "1")),
        list(code = "Q2", kind = "arraynumeric",
             text = tr("Jours par semaine", "Days a week"),
             rows = items(c("off", "home"), c("Bureau", "Domicile"),
                          c("Office", "Home")),
             columns = items(c("y1", "y2", "y3"),
                             c("2024", "2025", "2026"),
                             c("2024", "2025", "2026"))),
        list(code = "Q3", kind = "equation", text = same(expr),
             attributes = list(equation = "", hidden = "1",
                               numbers_only = "1", scale_export = "3"))
      )
    ))
  )
}

# The specification written by write_lss() and read back.
kinds_lss <- function(languages = "fr") {
  file <- tempfile(fileext = ".lss")
  on.exit(unlink(file))
  suppressMessages(write_lss(kinds_spec(languages), file))
  read_lss(file)
}
