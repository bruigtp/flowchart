
test_that("errors with neither filter nor N", {
  fc <- as_fc(N = 10)
  expect_snapshot(fc_filter(fc), error = TRUE)
})

test_that("errors with both filter and N", {
  fc <- as_fc(N = 10)
  expect_snapshot(fc_filter(fc, filter = TRUE, N = 5), error = TRUE)
})

test_that("errors when text_padding is zero", {
  fc <- as_fc(N = 10)
  expect_snapshot(fc_filter(fc, filter = TRUE, text_padding = 0), error = TRUE)
  expect_snapshot(fc_filter(fc, filter = TRUE, text_padding_exc = 0), error = TRUE)
})

test_that("errors when N is too large", {
  fc <- as_fc(N = 10)
  expect_snapshot(fc_filter(fc, N = 20), error = TRUE)
})

test_that("errors with invalid label type", {
  fc <- as_fc(N = 10)
  expect_snapshot(fc_filter(fc, filter = TRUE, label = 1), error = TRUE)
})

test_that("errors with invalid label_exc type", {
  fc <- as_fc(N = 10)
  expect_snapshot(fc_filter(fc, filter = TRUE, show_exc = TRUE, label_exc = 1), error = TRUE)
})

test_that("errors when sel_group used without groups", {
  fc <- as_fc(N = 10)
  expect_snapshot(fc_filter(fc, filter = TRUE, sel_group = "A"), error = TRUE)
})

test_that("handles filter after a sel_group", {
  expect_warning(
    fc <- as_fc(N = 100) |>
      fc_split(N = c(60, 40)) |>
      fc_split(N = c(30, 10), sel_group = "group 2") |>
      fc_filter(N = 5, sel_group = "group 1")
  )

  expect_no_error(fc |> fc_draw())
  expect_equal(nrow(fc$fc), 6)
  expect_equal(fc$fc$text[6], "filter1\n5 (8.33%)")

})

test_that("accepts valid filter expression", {
  df <- data.frame(x = 1:10, y = c(rep(TRUE, 5), rep(FALSE, 5)))
  fc <- as_fc(df)
  result <- fc_filter(fc, filter = y)
  expect_equal(nrow(result$data), 5)
  expect_equal(result$fc$n[2], 5)
})

test_that("handles show_exc parameter", {
  df <- data.frame(x = 1:10, y = c(rep(TRUE, 5), rep(FALSE, 5)))
  fc <- as_fc(df)
  result <- fc_filter(fc, filter = y, show_exc = TRUE)
  exc_rows <- result$fc |> dplyr::filter(type == "exclude")
  expect_equal(nrow(exc_rows), 1)
  expect_equal(exc_rows$n, 5)
})

test_that("preserves styling parameters", {
  fc <- as_fc(N = 10)
  result <- fc_filter(fc, N = 5,
                      text_color = "red",
                      text_fs = 12,
                      bg_fill = "yellow",
                      border_color = "blue"
  )
  new_box <- result$fc |> dplyr::filter(type == "filter")
  expect_equal(new_box$text_color, "red")
  expect_equal(new_box$text_fs, 12)
  expect_equal(new_box$bg_fill, "yellow")
  expect_equal(new_box$border_color, "blue")
})

test_that("errors informatively with nonexistent group", {
  fc <- as_fc(N = 10)
  x <- tibble::tibble(
    group = c("A", "B")
  )
  attr(fc$fc, "group") <- x$group
  expect_snapshot(
    fc_filter(fc, filter = TRUE, sel_group = "C"),
    error = TRUE
  )
})

test_that("change label of the excluded box", {
  fc <- as_fc(N = 10) |>
    fc_filter(N = 2, show_exc = TRUE, label_exc = "A")

  label_exc <- fc$fc$label[fc$fc$type == "exclude"]
  expect_equal(
    label_exc,
    "A"
  )
})

test_that("expressions show the numbers of each group", {
  df <- data.frame(
    g = c("A", "A", "A", "B", "B", "B", "B", "B"),
    v = c("no", "yes", "yes", "no", "no", "yes", "yes", "yes")
  )
  grouped <- as_fc(df) |> fc_split(g)

  # Second argument of the atop() call that is drawn in each box
  numbers <- function(fc, type) {
    vapply(fc$fc$text[fc$fc$type == type], function(x) paste(x[[3]]), "")
  }

  fc <- fc_filter(grouped, v == "yes", label = expression(alpha), label_exc = expression(beta), show_exc = TRUE)
  expect_equal(numbers(fc, "filter"), c("2 (66.67%)", "3 (60.00%)"))
  expect_equal(numbers(fc, "exclude"), c("1 (33.33%)", "2 (40.00%)"))

  fc <- fc_filter(grouped, v == "yes", text_pattern = expression("{n}"), text_pattern_exc = expression("{n}"), show_exc = TRUE)
  expect_equal(numbers(fc, "filter"), c("2", "3"))
  expect_equal(numbers(fc, "exclude"), c("1", "2"))
})

test_that("trimming trailing zeros", {

  fc1 <- as_fc(N = 100) |>
    fc_filter(N = 50, show_exc = TRUE, trim_trailing_zeros = FALSE)
  perc1 <- unique(fc1$fc$perc[fc1$fc$type != "init"])
  expect_equal(perc1, "50.00")

  fc2 <- as_fc(N = 100) |>
    fc_filter(N = 50, show_exc = TRUE, trim_trailing_zeros = TRUE)
  perc2 <- unique(fc2$fc$perc[fc2$fc$type != "init"])
  expect_equal(perc2, "50")

})

test_that("add title", {

  fc <- as_fc(N = 100, label = "Assessed for eligibility", title = "Enrollment") |>
    fc_filter(N = 80, label = "Randomized") |>
    fc_split(N = c(40, 40), label = c("Allocated to control", "Allocated to intervention"), title = "Allocation") |>
    fc_filter(N = c(31, 34), label = "Lost to follow-up", title = "Follow-up") |>
    fc_filter(N = c(30, 32), label = "Analyzed", title = "Analysis")

  expect_equal(unique(fc$fc$type[c(9, 12)]), "title_filter")
  expect_equal(unique(fc$fc$x[c(9, 12)]), 0.1)
  expect_equal(round(fc$fc$y[c(9, 12)], 3), c(0.333, 0.167))
  expect_equal(fc$fc$text[c(9, 12)], c("Follow-up", "Analysis"))

})
