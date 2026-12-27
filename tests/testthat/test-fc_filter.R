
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

test_that("supports cli pluralization in filter and exclude boxes", {
  fc_one <- as_fc(N = 10, label = "patient{?s} enrolled", text_pattern = "{N} {label}") |>
    fc_filter(N = 9, label = "included", show_exc = TRUE, label_exc = "patient{?s} had deviation")
  fc_zero <- as_fc(N = 10) |>
    fc_filter(N = 10, show_exc = TRUE, label_exc = "{?no/one/many} patient{?s} had deviation")
  fc_many <- safo |>
    as_fc(label = "patient{?s} enrolled", text_pattern = "{N} {label}") |>
    fc_filter(
      itt == "Yes",
      label = "included in the ITT population",
      show_exc = TRUE,
      label_exc = "patient{?s} had deviation"
    )
  fc_pat <- as_fc(N = 10) |>
    fc_filter(N = 1, text_pattern = "{n} patient{?s} ({perc}%)")
  fc_grouped <- as_fc(N = 6) |>
    fc_split(N = c(2, 4)) |>
    fc_filter(
      N = c(1, 2),
      label = "patient{?s} kept",
      show_exc = TRUE,
      label_exc = "patient{?s} excluded"
    )

  expect_equal(fc_one$fc$text[1], "10 patients enrolled")
  expect_equal(fc_one$fc$text[3], "patient had deviation\n1 (10.00%)")
  expect_equal(fc_zero$fc$text[3], "no patients had deviation\n0 (0.00%)")
  expect_equal(fc_many$fc$text[1], "925 patients enrolled")
  expect_equal(fc_many$fc$text[3], "patients had deviation\n711 (76.86%)")
  expect_equal(fc_pat$fc$text[2], "1 patient (10.00%)")
  expect_equal(fc_grouped$fc$text[fc_grouped$fc$type == "filter"], c("patient kept\n1 (50.00%)", "patients kept\n2 (50.00%)"))
  expect_equal(fc_grouped$fc$text[fc_grouped$fc$type == "exclude"], c("patient excluded\n1 (50.00%)", "patients excluded\n2 (50.00%)"))
  expect_no_error(fc_draw(fc_many))

  fc_expr <- as_fc(N = 10) |>
    fc_filter(
      N = 1,
      label = "patient{?s} kept",
      text_pattern = expression(paste("{label}", bold("{n}"))),
      show_exc = TRUE,
      label_exc = "patient{?s} excluded",
      text_pattern_exc = expression(paste("{label}", bold("{n}")))
    )
  expect_equal(fc_expr$fc$text[[2]], rlang::expr(atop("patient kept", paste("", bold("1")))))
  expect_equal(fc_expr$fc$text[[3]], rlang::expr(atop("patients excluded", paste("", bold("9")))))
})
