test_that("You can use !! in cols and cols_only", {
  var <- "xyz"
  expect_equal(
    cols(!!var := col_character()),
    cols(xyz = col_character())
  )

  expect_equal(
    cols_only(!!var := col_character()),
    cols_only(xyz = col_character())
  )
})

test_that("format(col_spec) contains the delimiter if specified", {
  expect_match(fixed = TRUE, format(cols(.delim = "\t")), '.delim = "\\t"')
})

test_that("col_types are truncated if you pass too many (#355)", {
  res <- vroom(I("a,b,c,d\n1,2,3,4"), col_types = "cccccccc")
  expect_equal(res, tibble::tibble(a = "1", b = "2", c = "3", d = "4"))
})

test_that("all col_types can be reported with color", {
  local_reproducible_output(crayon = TRUE)
  dat <- vroom(
    I(glue::glue(
      "
      skip,guess,character,factor,logical,double,integer,big_integer,\\
      number,date,datetime
      skip,a,b,c,TRUE,1.3,5,10,\"1,234.56\",2023-01-20,2018-01-01 10:01:01"
    )),
    col_types = "_?cfldiInDT"
  )
  expect_snapshot(spec(dat))
})

# https://github.com/tidyverse/vroom/issues/548
test_that("col_number() works with empty data", {
  out <- vroom(I(""), col_types = "in")
  expect_equal(out, tibble::tibble(X1 = integer(), X2 = numeric()))
})

# https://github.com/tidyverse/vroom/issues/540
test_that("col_skip works with empty data (#540)", {
  out <- vroom(I("a\tb\tc\n"), delim = "\t", col_types = "c-d", skip = 1L)
  expect_equal(out, tibble::tibble(X1 = character(), X3 = numeric()))

  # All columns skipped
  out <- vroom(I("a\tb\n"), delim = "\t", col_types = "--", skip = 1L)
  expect_equal(out, tibble::tibble())
})

test_that("cols() errors for invalid collector objects", {
  expect_snapshot(
    cols(a = col_character(), b = 123),
    error = TRUE
  )

  expect_snapshot(
    cols(a = col_character(), .default = 123),
    error = TRUE
  )
})

test_that("cols() errors for invalid character specifications", {
  expect_snapshot(cols(X = "z", Y = "i", Z = col_character()), error = TRUE)
  expect_snapshot(cols(X = "i", .default = "wut"), error = TRUE)
})

test_that("as.col_spec() errors for unhandled input type", {
  expect_snapshot(
    vroom(I("whatever"), col_types = data.frame()),
    error = TRUE
  )
})

test_that("as.col_spec() errors for unrecognized single-letter spec", {
  expect_snapshot(vroom(I("whatever"), col_types = "dz"), error = TRUE)
})

# Tests for .cols pattern-based column type specification
test_that(".cols with tidyselect patterns works", {
  data <- vroom(I("abc_1,abc_2,def_1,def_2\n1,2,3,4"), col_types = cols(
    .cols = list(
      starts_with("abc") ~ col_character(),
      starts_with("def") ~ col_integer()
    )
  ))
  expect_type(data$abc_1, "character")
  expect_type(data$abc_2, "character")
  expect_type(data$def_1, "integer")
  expect_type(data$def_2, "integer")
})

test_that("explicit column types override .cols patterns", {
  data <- vroom(I("abc_1,abc_2\n1,2"), col_types = cols(
    abc_1 = col_integer(),
    .cols = list(starts_with("abc") ~ col_character())
  ))
  expect_type(data$abc_1, "integer") # Explicit wins
  expect_type(data$abc_2, "character") # Pattern applies
})

test_that("later .cols patterns override earlier ones", {
  data <- vroom(I("abc_date,abc_num\n2024-01-01,123"), col_types = cols(
    .cols = list(
      starts_with("abc") ~ col_character(),
      ends_with("_date") ~ col_date()
    )
  ))
  expect_s3_class(data$abc_date, "Date") # Later pattern wins
  expect_type(data$abc_num, "character")
})

test_that(".cols warns for unmatched patterns", {
  expect_warning(
    vroom(I("x,y\n1,2"), col_types = cols(
      .cols = list(starts_with("nonexistent") ~ col_character())
    )),
    "did not match"
  )
})

test_that(".cols works with .default", {
  data <- vroom(I("abc_1,def_1,xyz_1\n1,2,3"), col_types = cols(
    .cols = list(starts_with("abc") ~ col_character()),
    .default = col_integer()
  ))
  expect_type(data$abc_1, "character")
  expect_type(data$def_1, "integer")
  expect_type(data$xyz_1, "integer")
})

test_that(".cols works with matches()", {
  data <- vroom(I("x1,x2,y1,y2\na,b,c,d"), col_types = cols(
    .cols = list(matches("^x") ~ col_factor(levels = c("a", "b")))
  ))
  expect_s3_class(data$x1, "factor")
  expect_s3_class(data$x2, "factor")
  expect_type(data$y1, "character")
})

test_that(".cols works with contains()", {
  data <- vroom(I("abc_id,def_id,ghi\n1,2,3"), col_types = cols(
    .cols = list(contains("_id") ~ col_character())
  ))
  expect_type(data$abc_id, "character")
  expect_type(data$def_id, "character")
  expect_type(data$ghi, "double")
})

test_that(".cols errors for non-list input", {
  expect_snapshot(
    cols(.cols = "not a list"),
    error = TRUE
  )
})

test_that(".cols errors for non-formula elements", {
  expect_snapshot(
    cols(.cols = list("not a formula")),
    error = TRUE
  )
})

test_that(".cols errors for invalid RHS", {
  expect_snapshot(
    cols(.cols = list(starts_with("x") ~ "invalid")),
    error = TRUE
  )
})
