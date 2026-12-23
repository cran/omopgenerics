test_that("test codelist works", {
  # single codelist
  codes <- list("disease" = c(1L, 2L, 3L))
  expect_no_error(codes <- newCodelist(codes))
  class <- codes |>
    newCodelist() |>
    class()
  expect_true(c("codelist") %in% class)
  expect_no_error(print(codes))

  # multiple codelists
  codes <- list(
    "disease X" = c(1L, 2L, 3L),
    "disease Y" = c(4L, 5L)
  )
  expect_no_error(codes <- newCodelist(codes))
  class <- codes |>
    newCodelist() |>
    class()
  expect_true(c("codelist") %in% class)
  expect_no_error(print(codes))


  expect_no_error(emptyCodelist())
  expect_true(inherits(emptyCodelist(), "codelist"))

  # expected errors
  expect_error(newCodelist(c(1L, 2L, 3L)))
  expect_error(newCodelist(list(c(1L, 2L, 3L))))

  codes <- list("disease" = dplyr::tibble(
    concept_id = c(1L, 2L, 3L),
    other_info = c("a", "b", "c")
  ))

  expect_error(
    codes <- newCodelist(codes),
    "Each codelist must be a vector of concept IDs; tibbles are not supported"
  )
  expect_error(
    newCodelist(dplyr::tibble(concept_id = c(1L, 2L))),
    "must contain a codelist_name"
  )
  expect_error(
    newCodelist(dplyr::tibble(
      concept_set_expression_name = "disease",
      concept_id = c(1L, 2L)
    )),
    "must contain a codelist_name"
  )

  codes <- list(
    "disease X" = c(1L, NA, 3L),
    "disease Y" = c(4L, 5L)
  )
  expect_error(codes <- newCodelist(codes))

  codes <- list(
    "disease X" = c(1L, 2L, 3L),
    "disease Y" = as.character(c(4, 5))
  )
  expect_error(codes <- newCodelist(codes))

  # codelist with identical names
  codes_identical <- list(
    a = c(123L),
    a = c(123L)
  )

  expect_error(newCodelist(codes_identical))

  # bind codelists
  x <- newCodelist(list(x = c(1L, 2L, 3L), y = c(3L, 4L)))
  y <- newCodelist(list(a = 1L))
  z <- newCodelist(list(a = 2L))
  expect_no_error(res <- c(x, y))
  expect_true(all(c("x", "y", "a") %in% names(res)))
  expect_identical(c(x, y), bind(x, y))
  expect_identical(c(x, emptyCodelist()), x)
  expect_warning(expect_identical(c(y, z), newCodelist(list(a_1 = 1L, a_2 = 2L))))
  expect_identical(c(x, x), x)

  expect_true(inherits(res[c("x", "y")], "codelist"))

  expect_equal(
    dplyr::as_tibble(x),
    dplyr::tibble(codelist_name = "x", concept_id = x$x) |>
      dplyr::union_all(dplyr::tibble(codelist_name = "y", concept_id = x$y))
  )

  expect_identical(x, x |> dplyr::as_tibble() |> newCodelist())
  expect_identical(
    newCodelist(dplyr::tibble(
      codelist_with_details_name = "disease",
      concept_id = c(1L, 2L)
    )),
    newCodelist(list(disease = c(1L, 2L)))
  )

  expect_no_error(c(x, list(z = 1L)))
  expect_identical(c(x, list(z = "dfgh")), x)

  skip_if_not_installed("bit64")
  expect_warning(newCodelist(list("disease X" = bit64::as.integer64(c(4, 5)))))
})

test_that("codelists can be selected and renamed", {
  codes <- newCodelist(list(a_one = 1L, a_two = 2L, b = 3L))

  expect_identical(codes[dplyr::starts_with("a_")], codes[c("a_one", "a_two")])
  expect_identical(codes[c("new" = "b")], newCodelist(list(new = 3L)))
  selection <- c("new" = "b", "a_one")
  expect_identical(unclass(codes[selection]), list(new = 3L, a_one = 1L))
  expect_identical(unclass(codes[c(3, 1)]), list(b = 3L, a_one = 1L))
  expect_identical(codes[c(TRUE, FALSE, FALSE)], codes[1])
  expect_identical(codes[], codes)
  expect_identical(codes[dplyr::starts_with("missing")], codes[integer()])
})

test_that("newCodelist checks concept ids against cdm concept table", {
  cdm <- mockCdmWithConcept(c(1L, 2L, 3L))

  expect_no_error(newCodelist(list(disease = c(1L, 2L)), cdm = cdm))
  expect_warning(
    newCodelist(list(disease = c(1L, 4L)), cdm = cdm),
    "not present in `cdm\\$concept`"
  )

  cdmWithoutConcept <- cdmFromTables(
    tables = list(
      "person" = cdm$person |> dplyr::collect(),
      "observation_period" = cdm$observation_period |> dplyr::collect()
    ),
    cdmName = "test"
  )
  expect_error(
    newCodelist(list(disease = 1L), cdm = cdmWithoutConcept),
    "Required tables not present"
  )

  warn <- NULL
  withCallingHandlers(
    newCodelist(list(disease = 1:9), cdm = cdm),
    warning = function(w) {
      warn <<- w
      rlang::cnd_muffle(w)
    }
  )
  expect_match(
    conditionMessage(warn),
    "6 unique codelist concept IDs are not present in `cdm\\$concept`"
  )
  expect_false(grepl("4, 5, 6, 7, 8, 9", conditionMessage(warn), fixed = TRUE))
})
