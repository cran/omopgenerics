# Copyright 2023 DARWIN EU (C)
#
# This file is part of omopgenerics
#
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
#     http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and
# limitations under the License.

#' Assert that an object is a character and satisfies certain conditions.
#'
#' @inheritParams assertDoc
#' @param minNumCharacter Minimum number of characters that all elements must
#' have.
#'
#' @export
#'
assertCharacter <- function(x,
                            length = NULL,
                            na = FALSE,
                            null = FALSE,
                            empty = TRUE,
                            unique = FALSE,
                            named = FALSE,
                            minNumCharacter = 0,
                            nm = deparse1(substitute(x), backtick = TRUE),
                            call = parent.frame(),
                            msg = NULL) {
  length <- normalizeSize(length, empty, "length")

  # perform checks
  report <- createCheckObject(x) |>
    checkNull(null) |>
    checkFunction(is.character, "is not character") |>
    checkEmpty(empty, skip = is.null(length)) |>
    checkLength(length) |>
    checkNa(na) |>
    checkNamed(named) |>
    checkUnique(unique) |>
    checkMinCharacter(minNumCharacter)

  # return if no error
  if (is.null(report$error)) {
    return(invisible(report$value))
  }

  # report error message
  errorMessage(
    nm = nm,
    report = report,
    msg = msg,
    call = call,
    object = "a character",
    length = length,
    na = na,
    null = null,
    empty = empty,
    unique = unique,
    named = named,
    minNumCharacter = minNumCharacter
  )
}

#' Assert that an object is one of a set of options.
#'
#' @inheritParams assertDoc
#' @param choices Options that x is allowed to be.
#'
#' @export
#'
assertChoice <- function(x,
                         choices,
                         length = NULL,
                         na = FALSE,
                         null = FALSE,
                         empty = TRUE,
                         unique = FALSE,
                         named = FALSE,
                         nm = deparse1(substitute(x), backtick = TRUE),
                         call = parent.frame(),
                         msg = NULL) {
  length <- normalizeSize(length, empty, "length")

  # perform checks
  report <- createCheckObject(x) |>
    checkNull(null) |>
    checkEmpty(empty, skip = is.null(length)) |>
    checkLength(length) |>
    checkNa(na) |>
    checkNamed(named) |>
    checkUnique(unique) |>
    checkChoices(choices)

  # return if no error
  if (is.null(report$error)) {
    return(invisible(report$value))
  }

  # report error message
  errorMessage(
    nm = nm,
    report = report,
    msg = msg,
    call = call,
    object = "a choice between: {choices}" |>
      cli::cli_text() |>
      cli::cli_fmt() |>
      paste0(collapse = " "),
    length = length,
    na = na,
    null = null,
    empty = empty,
    unique = unique,
    named = named
  )
}

#' Assert that an object has a certain class.
#'
#' @inheritParams assertDoc
#' @param class Expected class or classes.
#' @param all Whether it should have all the classes or only at least one of
#' them.
#' @param extra Whether the object can have extra classes.
#'
#' @export
#'
assertClass <- function(x,
                        class,
                        length = NULL,
                        null = FALSE,
                        empty = TRUE,
                        all = FALSE,
                        extra = TRUE,
                        nm = deparse1(substitute(x), backtick = TRUE),
                        call = parent.frame(),
                        msg = NULL) {
  length <- normalizeSize(length, empty, "length")

  # perform checks
  report <- createCheckObject(x) |>
    checkNull(null) |>
    checkClass(class = class, all = all, extra = extra) |>
    checkEmpty(empty, skip = is.null(length)) |>
    checkLength(length)

  # return if no error
  if (is.null(report$error)) {
    return(invisible(report$value))
  }

  # report error message
  if (all) {
    obj <- "an object with class: {.cls {class}}"
  } else {
    obj <- "an object with at least one of these classes: {.cls {class}}"
  }
  obj <- obj |>
    paste0("; it can {ifelse(extra, '', 'not ')}contain extra classes") |>
    cli::cli_text() |>
    cli::cli_fmt() |>
    paste0(collapse = " ") |>
    as.character()
  errorMessage(
    nm = nm,
    report = report,
    msg = msg,
    call = call,
    object = obj,
    length = length,
    null = null,
    empty = empty
  )
}

#' Assert that an object is a list.
#'
#' @inheritParams assertDoc
#' @param class Class that the elements must have.
#'
#' @export
#'
assertList <- function(x,
                       length = NULL,
                       na = FALSE,
                       null = FALSE,
                       empty = TRUE,
                       unique = FALSE,
                       named = FALSE,
                       class = NULL,
                       nm = deparse1(substitute(x), backtick = TRUE),
                       call = parent.frame(),
                       msg = NULL) {
  length <- normalizeSize(length, empty, "length")

  # perform checks
  report <- createCheckObject(x) |>
    checkNull(null) |>
    checkFunction(is.list, "is not a list") |>
    checkEmpty(empty, skip = is.null(length)) |>
    checkLength(length) |>
    checkNa(na) |>
    checkUnique(unique) |>
    checkNamed(named) |>
    checkListClass(class)

  # return if no error
  if (is.null(report$error)) {
    return(invisible(report$value))
  }

  # report error message
  if (!is.null(class)) {
    obj <- "a list with objects of class {class}" |>
      cli::cli_text() |>
      cli::cli_fmt() |>
      paste0(collapse = " ")
  } else {
    obj <- "a list"
  }
  errorMessage(
    nm = nm,
    report = report,
    msg = msg,
    call = call,
    object = obj,
    length = length,
    unique = unique,
    na = na,
    null = null,
    empty = empty,
    named = named
  )
}

#' Assert that an object is a logical.
#'
#' @inheritParams assertDoc
#'
#' @export
#'
assertLogical <- function(x,
                          length = NULL,
                          na = FALSE,
                          null = FALSE,
                          empty = TRUE,
                          unique = FALSE,
                          named = FALSE,
                          nm = deparse1(substitute(x), backtick = TRUE),
                          call = parent.frame(),
                          msg = NULL) {
  length <- normalizeSize(length, empty, "length")

  # perform checks
  report <- createCheckObject(x) |>
    checkNull(null) |>
    checkFunction(is.logical, "is not logical") |>
    checkEmpty(empty, skip = is.null(length)) |>
    checkLength(length) |>
    checkNa(na) |>
    checkUnique(unique) |>
    checkNamed(named)

  # return if no error
  if (is.null(report$error)) {
    return(invisible(report$value))
  }

  # report error message
  errorMessage(
    nm = nm,
    report = report,
    msg = msg,
    call = call,
    object = "a logical",
    length = length,
    na = na,
    null = null,
    empty = empty,
    unique = unique,
    named = named
  )
}

#' Assert that an object is a numeric.
#'
#' @inheritParams assertDoc
#' @param integerish Whether it has to be an integer
#' @param min Minimum value that the object can be.
#' @param max Maximum value that the object can be.
#'
#' @export
#'
assertNumeric <- function(x,
                          integerish = FALSE,
                          min = -Inf,
                          max = Inf,
                          length = NULL,
                          na = FALSE,
                          null = FALSE,
                          empty = TRUE,
                          unique = FALSE,
                          named = FALSE,
                          nm = deparse1(substitute(x), backtick = TRUE),
                          call = parent.frame(),
                          msg = NULL) {
  length <- normalizeSize(length, empty, "length")

  # perform checks
  report <- createCheckObject(x) |>
    checkNull(null) |>
    appendNoNa() |>
    checkFunction(is.numeric, "is not numeric") |>
    checkEmpty(empty, skip = is.null(length)) |>
    checkIntegerish(integerish) |>
    checkMin(min) |>
    checkMax(max) |>
    checkLength(length) |>
    checkNa(na) |>
    checkUnique(unique) |>
    checkNamed(named)

  # return if no error
  if (is.null(report$error)) {
    return(invisible(report$value))
  }

  # report error message
  errorMessage(
    nm = nm,
    report = report,
    msg = msg,
    call = call,
    object = ifelse(integerish, "an integerish numeric", "a numeric"),
    min = min,
    max = max,
    length = length,
    na = na,
    null = null,
    empty = empty,
    unique = unique,
    named = named
  )
}

#' Assert that an object is a table.
#'
#' @param x Variable to check.
#' @param null Whether it can be `NULL`.
#' @inheritParams emptyDoc
#' @param unique Whether it has to contain unique rows.
#' @param nm Name to use in error messages. Defaults to the expression supplied
#' to `x`.
#' @inheritParams cliCallDoc
#' @param msg Custom error message.
#' @param class A class that the table must have: "tbl", "data.frame", "tbl_sql",
#' ...
#' @param numberColumns A single value for the exact number of columns, or two
#' values for the inclusive minimum and maximum number of columns.
#' @param numberRows A single value for the exact number of rows, or two values
#' for the inclusive minimum and maximum number of rows.
#' @param columns Name of the columns required.
#' @param allowExtraColumns Whether extra columns are allowed.
#' @param unique Whether it has to contain unique rows.
#'
#' @export
#'
assertTable <- function(x,
                        class = NULL, # "data.frame" can not be added currently due to PatientProfiles
                        numberColumns = NULL,
                        numberRows = NULL,
                        columns = character(),
                        allowExtraColumns = TRUE,
                        null = FALSE,
                        empty = TRUE,
                        unique = FALSE,
                        nm = deparse1(substitute(x), backtick = TRUE),
                        call = parent.frame(),
                        msg = NULL) {
  numberColumns <- normalizeSize(
    numberColumns, empty = TRUE, nm = "numberColumns"
  )
  numberRows <- normalizeSize(numberRows, empty, nm = "numberRows")

  # perform checks
  report <- createCheckObject(x) |>
    checkNull(null) |>
    checkClass(class) |>
    checkTable() |>
    checkEmpty(empty, table = TRUE, skip = FALSE) |>
    checkNumberColumns(numberColumns) |>
    checkNumberRows(numberRows) |>
    checkColumns2(columns, allowExtraColumns) |>
    checkDistinct(unique)

  # return if no error
  if (is.null(report$error)) {
    return(invisible(report$value))
  }

  # report error
  object <- if (length(class) == 0) {
    "a table"
  } else {
    "a table of class: {.cls {class}}" |>
      cli::cli_text() |>
      cli::cli_fmt() |>
      paste0(collapse = " ")
  }
  errorMessage(
    nm = nm,
    report = report,
    msg = msg,
    call = call,
    object = object,
    numberColumns = numberColumns,
    numberRows = numberRows,
    columns = columns,
    allowExtraColumns = allowExtraColumns,
    null = null,
    empty = empty,
    distinct = unique
  )

  return(invisible(x))
}

#' Assert that an expression is TRUE.
#'
#' @param x Expression to check.
#' @param null Whether it can be `NULL`.
#' @inheritParams emptyDoc
#' @param nm Name to use in error messages. Defaults to the expression supplied
#' to `x`.
#' @inheritParams cliCallDoc
#' @param msg Custom error message.
#'
#' @export
#'
assertTrue <- function(x,
                       null = FALSE,
                       empty = TRUE,
                       nm = deparse1(substitute(x), backtick = TRUE),
                       call = parent.frame(),
                       msg = NULL) {
  # perform checks
  report <- createCheckObject(x) |>
    checkNull(null) |>
    checkEmpty(empty) |>
    checkTrue(empty)

  # return if no error
  if (is.null(report$error)) {
    return(invisible(report$value))
  }

  # report error
  errorMessage(
    nm = nm,
    report = report,
    msg = msg,
    call = call,
    object = "TRUE",
    null = null,
    empty = empty
  )
}

#' Assert Date
#'
#' @param x Expression to check.
#' @inheritParams assertDoc
#'
#' @return x
#' @export
#'
assertDate <- function(x,
                       length = NULL,
                       na = FALSE,
                       null = FALSE,
                       empty = TRUE,
                       unique = FALSE,
                       named = FALSE,
                       nm = deparse1(substitute(x), backtick = TRUE),
                       call = parent.frame(),
                       msg = NULL) {
  length <- normalizeSize(length, empty, "length")

  # perform checks
  report <- createCheckObject(x) |>
    checkNull(null) |>
    checkClass("Date") |>
    checkEmpty(empty, skip = is.null(length)) |>
    checkLength(length) |>
    checkNa(na) |>
    checkUnique(unique) |>
    checkNamed(named)

  # return if no error
  if (is.null(report$error)) {
    return(invisible(report$value))
  }

  # report error
  errorMessage(
    nm = nm,
    report = report,
    msg = msg,
    call = call,
    object = "a date vector",
    length = length,
    na = na,
    null = null,
    empty = empty,
    unique = unique,
    named = named
  )
}

createCheckObject <- function(x) {
  list(value = x, continue = TRUE, error = NULL)
}
normalizeSize <- function(size, empty, nm) {
  if (is.null(size) && isFALSE(empty)) {
    size <- c(1, Inf)
  }
  if (is.null(size)) {
    return(size)
  }

  validLength <- base::length(size) %in% c(1L, 2L)
  validType <- is.numeric(size) && is.null(dim(size)) && !anyNA(size)
  if (validLength && validType) {
    minSize <- size[1]
    maxSize <- if (base::length(size) == 1) size[1] else size[2]
    validMin <- is.finite(minSize) && minSize >= 0 && minSize == floor(minSize)
    validMax <- (
      is.finite(maxSize) && maxSize >= 0 && maxSize == floor(maxSize)
    ) || (is.infinite(maxSize) && maxSize > 0)
    validOrder <- maxSize >= minSize
    valid <- validMin && validMax && validOrder
  } else {
    valid <- FALSE
  }

  if (!valid) {
    cli::cli_abort(
      paste0(
        "`{nm}` must be a non-negative integer or a two-element range with a ",
        "finite non-negative integer minimum and a maximum no smaller than ",
        "the minimum. The maximum can be `Inf`."
      )
    )
  }
  return(size)
}
sizeBounds <- function(size) {
  if (base::length(size) == 1) {
    return(c(size, size))
  }
  return(size)
}
sizeRequirement <- function(size, unit) {
  bounds <- sizeBounds(size)
  minSize <- bounds[1]
  maxSize <- bounds[2]

  if (minSize == maxSize) {
    if (unit == "length") {
      return(paste("length", minSize))
    }
    unit <- if (minSize == 1) sub("s$", "", unit) else unit
    return(paste("exactly", minSize, unit))
  }
  if (unit == "length") {
    if (minSize == 0 && is.infinite(maxSize)) {
      return("any length")
    }
    if (is.infinite(maxSize)) {
      return(paste("length at least", minSize))
    }
    if (minSize == 0) {
      return(paste("length at most", maxSize))
    }
    return(paste("length between", minSize, "and", maxSize))
  }
  if (minSize == 0 && is.infinite(maxSize)) {
    return(paste("any number of", unit))
  }
  if (is.infinite(maxSize)) {
    unit <- if (minSize == 1) sub("s$", "", unit) else unit
    return(paste("at least", minSize, unit))
  }
  if (minSize == 0) {
    unit <- if (maxSize == 1) sub("s$", "", unit) else unit
    return(paste("at most", maxSize, unit))
  }
  return(paste("between", minSize, "and", maxSize, unit))
}
appendNoNa <- function(x) {
  x$value_no_na <- x$value[!is.na(x$value)]
  x$present_no_na <- length(x$value_no_na) > 0
  return(x)
}
checkNull <- function(x, null) {
  if (is.null(x$value)) {
    x$continue <- FALSE
    if (!null) {
      x$error <- "can not be NULL"
    }
  }
  return(x)
}
checkEmpty <- function(x, empty, table = FALSE, skip = TRUE) {
  if (!x$continue) {
    return(x)
  }
  if (objectLength(x$value, table = table) == 0) {
    x$continue <- FALSE
    if (!empty) {
      x$error <- "can not be empty"
    } else if (!skip) {
      x$continue <- TRUE
    }
  }
  return(x)
}
objectLength <- function(x, table = FALSE) {
  if (table) {
    rows <- tryCatch(nrow(x), error = function(e) NULL)
    if (!is.null(rows) && length(rows) == 1 && !is.na(rows)) {
      return(rows)
    }
  }
  length(x)
}
checkLength <- function(x, length) {
  if (!x$continue) {
    return(x)
  }
  len <- base::length(x$value)
  if (!is.null(length)) {
    bounds <- sizeBounds(length)
  } else {
    return(x)
  }
  if (len < bounds[1] || len > bounds[2]) {
    x$continue <- FALSE
    x$error <- paste0(
      "has length ", len, " but must have ", sizeRequirement(length, "length")
    )
  }
  return(x)
}
checkNa <- function(x, na) {
  if (!x$continue) {
    return(x)
  }
  if (!na && length(x$value) > 0) {
    pos <- which(is.na(x$value))
    if (length(pos) > 0) {
      x$continue <- FALSE
      x$error <- "contains NA in position {pos}" |>
        cli::cli_text() |>
        cli::cli_fmt()
    }
  }
  return(x)
}
checkNamed <- function(x, named) {
  if (!x$continue) {
    return(x)
  }
  nms <- names(x$value)
  if (named && (
    length(nms) != length(x$value) || anyNA(nms) || any(nms == "")
  )) {
    x$continue <- FALSE
    x$error <- "must be named"
  }
  return(x)
}
checkUnique <- function(x, unique) {
  if (!x$continue) {
    return(x)
  }
  if (unique && length(unique(x$value)) != length(x$value)) {
    x$continue <- FALSE
    x$error <- "must be unique"
  }
  return(x)
}
checkClass <- function(x, class, all = FALSE, extra = TRUE) {
  if (!x$continue) {
    return(x)
  }
  if (length(class) == 0) {
    return(x)
  }
  cl <- base::class(x$value)
  common <- intersect(class, cl)
  if (all) {
    if (!identical(class, common)) {
      x$continue <- FALSE
      x$error <- "must have class {.cls {class}} but has class {.cls {cl}}" |>
        cli::cli_text() |>
        cli::cli_fmt()
    }
  } else {
    if (length(common) == 0) {
      x$continue <- FALSE
      x$error <- "must have class {.var {collapseStr(class, 'or')}} but has class {.cls {cl}}" |>
        cli::cli_text() |>
        cli::cli_fmt()
    }
  }
  if (x$continue & !extra) {
    extra <- setdiff(cl, class)
    if (length(extra) > 0) {
      x$continue <- FALSE
      x$error <- "must not have classes outside {.cls {class}} but has class {.cls {cl}}" |>
        cli::cli_text() |>
        cli::cli_fmt()
    }
  }
  return(x)
}
checkTable <- function(x) {
  if (!x$continue) {
    return(x)
  }
  numberColumns <- tryCatch(ncol(x$value), error = function(e) NULL)
  if (is.null(numberColumns) || length(numberColumns) != 1 || is.na(numberColumns)) {
    x$continue <- FALSE
    x$error <- "is not a table"
  }
  return(x)
}
checkInherits <- function(x, what) {
  if (!x$continue) {
    return(x)
  }
  if (!inherits(x$value, what)) {
    x$continue <- FALSE
    x$error <- "must inherit from {.var {what}}" |>
      cli::cli_text() |>
      cli::cli_fmt()
  }
  return(x)
}
checkFunction <- function(x, fun, message) {
  if (!x$continue) {
    return(x)
  }
  if (!do.call(fun, list(x$value))) {
    x$continue <- FALSE
    x$error <- message
  }
  return(x)
}
checkNumeric <- function(x) {
  if (!x$continue) {
    return(x)
  }
  if (!is.numeric(x$value)) {
    x$continue <- FALSE
    x$error <- "is not numeric"
  }
  return(x)
}
checkTrue <- function(x, empty) {
  if (!x$continue) {
    return(x)
  }
  if (empty && length(x$value) == 0) {
    return(x)
  }
  if (!isTRUE(x$value)) {
    x$continue <- FALSE
    x$error <- "is not TRUE"
  }
  return(x)
}
checkIntegerish <- function(x, integerish) {
  if (!x$continue) {
    return(x)
  }
  if (integerish & x$present_no_na & !all(is.infinite(x$value_no_na))) {
    if (inherits(x$value, "integer")) {
      return(x)
    }
    xInt <- x$value_no_na[!is.infinite(x$value_no_na)]
    err <- max(abs(xInt - round(xInt)))
    if (err > 0.0001) {
      x$continue <- FALSE
      x$error <- "is not integerish"
    }
  }
  return(x)
}
checkMin <- function(x, min) {
  if (!x$continue) {
    return(x)
  }
  if (!is.infinite(min) & x$present_no_na) {
    if (base::min(x$value_no_na) < min) {
      x$continue <- FALSE
      x$error <- paste0("is not bigger or equal to ", min)
    }
  }
  return(x)
}
checkMax <- function(x, max) {
  if (!x$continue) {
    return(x)
  }
  if (!is.infinite(max) & x$present_no_na) {
    if (base::max(x$value_no_na) > max) {
      x$continue <- FALSE
      x$error <- paste0("is not smaller or equal to ", max)
    }
  }
  return(x)
}
checkNumberColumns <- function(x, numberColumns) {
  if (!x$continue) {
    return(x)
  }
  if (!is.null(numberColumns)) {
    columns <- ncol(x$value)
    bounds <- sizeBounds(numberColumns)
    if (columns < bounds[1] || columns > bounds[2]) {
      x$continue <- FALSE
      x$error <- paste0(
        "must have ", sizeRequirement(numberColumns, "columns"),
        ", but has ", columns
      )
    }
  }
  return(x)
}
checkNumberRows <- function(x, numberRows) {
  if (!x$continue) {
    return(x)
  }
  if (!is.null(numberRows)) {
    rows <- tryCatch(nrow(x$value), error = function(e) NULL)
    if (is.null(rows) || length(rows) != 1 || is.na(rows)) {
      x$continue <- FALSE
      x$error <- "can not determine the number of rows"
    } else {
      bounds <- sizeBounds(numberRows)
      if (rows < bounds[1] || rows > bounds[2]) {
        x$continue <- FALSE
        x$error <- paste0(
          "must have ", sizeRequirement(numberRows, "rows"), ", but has ", rows
        )
      }
    }
  }
  return(x)
}
checkColumns2 <- function(x, columns, allowExtraColumns) {
  if (!x$continue) {
    return(x)
  }
  if (!is.null(columns)) {
    cols <- colnames(x$value)
    notPresent <- setdiff(columns, cols)
    if (length(notPresent) > 0) {
      x$continue <- FALSE
      x$error <- "must have {notPresent} as columns" |>
        cli::cli_text() |>
        cli::cli_fmt() |>
        paste0(collapse = " ") |>
        as.character()
    }
    if (!allowExtraColumns & x$continue) {
      extraCols <- setdiff(cols, columns)
      if (length(extraCols) > 0) {
        x$continue <- FALSE
        x$error <- "must not have the following {extraCols} extra column{?s}" |>
          cli::cli_text() |>
          cli::cli_fmt() |>
          paste0(collapse = " ") |>
          as.character()
      }
    }
  }
  return(x)
}
checkDistinct <- function(x, unique) {
  if (!x$continue) {
    return(x)
  }
  if (unique) {
    if (nrow(x$value) != x$value |>
      dplyr::distinct() |>
      nrow()) {
      x$continue <- FALSE
      x$error <- "must contain unique rows"
    }
  }
  return(x)
}
checkListClass <- function(x, class) {
  if (!x$continue) {
    return(x)
  }
  if (!is.null(class)) {
    x <- appendNoNa(x)
    pos <- purrr::map_lgl(x$value_no_na, \(x) !any(class %in% base::class(x))) |>
      which()
    if (length(pos) > 0) {
      x$continue <- FALSE
      x$error <- "elements in position {pos} do not have class {.cls {class}}" |>
        cli::cli_text() |>
        cli::cli_fmt() |>
        paste0(collapse = " ")
    }
  }
  return(x)
}
checkMinCharacter <- function(x, minCharacter) {
  if (!x$continue) {
    return(x)
  }
  if (minCharacter > 0) {
    x <- appendNoNa(x)
    if (x$present_no_na) {
      if (base::min(nchar(x$value_no_na)) < minCharacter) {
        x$continue <- FALSE
        x$error <- paste("must have at least", minCharacter, "characters")
      }
    }
  }
  return(x)
}
checkChoices <- function(x, choices) {
  if (!x$continue) {
    return(x)
  }
  x <- appendNoNa(x)
  if (x$present_no_na) {
    if (!all(x$value_no_na %in% choices)) {
      x$continue <- FALSE
      x$error <- "a choice between: {choices}" |>
        cli::cli_text() |>
        cli::cli_fmt() |>
        paste0(collapse = " ")
    }
  }
  return(x)
}
collapseStr <- function(x, sep) {
  if (length(x) == 1) {
    return(x)
  }
  len <- length(x)
  paste0(paste0(x[-len], collapse = ", "), " ", sep, " ", x[len])
}
errorMessage <- function(nm,
                         report,
                         msg,
                         call,
                         object,
                         length = NULL,
                         na = NULL,
                         named = NULL,
                         unique = NULL,
                         null = NULL,
                         empty = NULL,
                         min = -Inf,
                         max = Inf,
                         minNumCharacter = 0,
                         numberColumns = NULL,
                         numberRows = NULL,
                         columns = NULL,
                         allowExtraColumns = NULL,
                         distinct = NULL) {
  if (is.null(msg)) {
    msg <- paste0(
      c(
        "`{nm}` must be {object}",
        if (!is.null(length)) paste("with", sizeRequirement(length, "length")),
        if (isFALSE(na)) "it can not contain NA",
        if (isTRUE(named)) "it has to be named",
        if (isTRUE(unique)) "it has to contain unique elements",
        if (isFALSE(null)) "it can not be NULL",
        if (
          isFALSE(empty) &&
            !((!is.null(length) && sizeBounds(length)[1] > 0) ||
              (!is.null(numberRows) && sizeBounds(numberRows)[1] > 0))
        ) "it can not be empty",
        if (!is.infinite(min)) "greater or equal to {min}",
        if (!is.infinite(max)) "smaller or equal to {max}",
        if (minNumCharacter > 0) "with at least {minNumCharacter} character per element",
        if (!is.null(numberColumns)) {
          paste("with", sizeRequirement(numberColumns, "columns"))
        },
        if (!is.null(numberRows)) {
          paste("with", sizeRequirement(numberRows, "rows"))
        },
        if (is.character(columns) && length(columns) > 0) "must contain {columns} as columns",
        if (isFALSE(allowExtraColumns)) "no extra columns are allowed",
        if (isTRUE(distinct)) "rows must be unique"
      ),
      collapse = "; "
    ) |>
      cli::cli_text() |>
      cli::cli_fmt() |>
      paste0(collapse = " ") |>
      paste0(".") |>
      as.character()
  }
  specificError <- paste0("{.strong `{nm}` ", report$error, "}") |>
    cli::cli_text() |>
    cli::cli_fmt() |>
    paste0(collapse = " ") |>
    paste0(".") |>
    as.character()
  message <- c("x" = specificError, "!" = msg)
  cli::cli_abort(message = message, call = call)
}
