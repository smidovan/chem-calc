# Count atoms of each element in a chemical formula.
#
# Supports:
#   simple formulas   "C6H12O6"
#   brackets          "Ca(OH)2", "Mg3(PO4)2", nested "K4[Fe(CN)6]"
#   hydrates          "CuSO4·5H2O" (separator ·, * or .)
#
# Returns a named numeric vector, e.g. count_atoms("H2O") -> c(H = 2, O = 1)
count_atoms <- function(formula) {

  # 1. check the input
  if (!is.character(formula) || length(formula) != 1 || is.na(formula)) {
    stop("`formula` must be a single text string, e.g. \"H2O\".", call. = FALSE)
  }
  formula <- gsub("\\s", "", formula)   # ignore spaces
  if (formula == "") {
    stop("`formula` is empty.", call. = FALSE)
  }

  # 2. split a hydrate "CuSO4·5H2O" into parts "CuSO4" and "5H2O"
  separator <- "[·*.]"             # · is the middle dot ·
  parts <- strsplit(formula, separator)[[1]]
  n_separators <- lengths(regmatches(formula, gregexpr(separator, formula)))
  if (length(parts) != n_separators + 1 || any(parts == "")) {
    stop("Invalid formula \"", formula, "\": misplaced hydrate separator.",
         call. = FALSE)
  }

  # 3. count atoms in each part and add them together
  counts <- numeric(0)
  for (part in parts) {
    counts <- add_counts(counts, count_part(part, formula))
  }
  counts
}


# Count atoms in one part of a formula (no hydrate separator), e.g. "5H2O".
# `formula` is the full original formula, used only in error messages.
count_part <- function(part, formula) {

  # 1. split into tokens: element symbols, numbers and brackets
  #    "Ca(OH)2" -> "Ca" "(" "O" "H" ")" "2"
  tokens <- regmatches(part, gregexpr("[A-Z][a-z]?|[0-9]+|[][()]", part))[[1]]

  # if the tokens do not add up to the whole text, something was not recognised
  if (paste(tokens, collapse = "") != part) {
    stop("Invalid formula \"", formula, "\": unexpected characters. ",
         "Element symbols start with a capital letter, e.g. \"H2O\", not \"h2o\".",
         call. = FALSE)
  }

  is_number <- function(x) grepl("^[0-9]+$", x)

  # 2. a leading number multiplies the whole part, e.g. the 5 in "5H2O"
  multiplier <- 1
  if (length(tokens) > 0 && is_number(tokens[1])) {
    multiplier <- as.numeric(tokens[1])
    tokens <- tokens[-1]
  }
  if (length(tokens) == 0) {
    stop("Invalid formula \"", formula, "\": no elements found.", call. = FALSE)
  }

  # 3. walk through the tokens
  #    `stack` holds one counts-vector per open bracket; the last one is the
  #    innermost bracket we are currently in. `openers` remembers "(" or "[".
  stack <- list(numeric(0))
  openers <- character(0)
  i <- 1

  while (i <= length(tokens)) {
    token <- tokens[i]

    # number right after this token (if there is one), otherwise 1
    has_number <- i < length(tokens) && is_number(tokens[i + 1])
    n <- if (has_number) as.numeric(tokens[i + 1]) else 1

    if (grepl("^[A-Z]", token)) {
      # element: add n atoms to the innermost bracket
      top <- length(stack)
      stack[[top]] <- add_counts(stack[[top]], setNames(n, token))
      i <- i + 1 + has_number

    } else if (token %in% c("(", "[")) {
      # opening bracket: start a new, empty group
      stack <- c(stack, list(numeric(0)))
      openers <- c(openers, token)
      i <- i + 1

    } else if (token %in% c(")", "]")) {
      # closing bracket: multiply the group by n and add it to the outer one
      expected <- if (token == ")") "(" else "["
      if (length(openers) == 0 || openers[length(openers)] != expected) {
        stop("Invalid formula \"", formula, "\": unmatched \"", token, "\".",
             call. = FALSE)
      }
      group <- stack[[length(stack)]]
      if (length(group) == 0) {
        stop("Invalid formula \"", formula, "\": empty brackets.", call. = FALSE)
      }
      stack <- stack[-length(stack)]
      openers <- openers[-length(openers)]
      top <- length(stack)
      stack[[top]] <- add_counts(stack[[top]], group * n)
      i <- i + 1 + has_number

    } else {
      # a number that does not follow an element or a bracket, e.g. "(2H)"
      stop("Invalid formula \"", formula, "\": misplaced number \"", token, "\".",
           call. = FALSE)
    }
  }

  if (length(openers) > 0) {
    stop("Invalid formula \"", formula, "\": unclosed \"",
         openers[length(openers)], "\".", call. = FALSE)
  }

  stack[[1]] * multiplier
}


# Add two named count-vectors, e.g.
# add_counts(c(H = 2, O = 1), c(O = 1, S = 1)) -> c(H = 2, O = 2, S = 1)
add_counts <- function(a, b) {
  for (element in names(b)) {
    if (element %in% names(a)) {
      a[[element]] <- a[[element]] + b[[element]]
    } else {
      a[element] <- b[[element]]
    }
  }
  a
}
