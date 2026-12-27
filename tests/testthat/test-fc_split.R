
test_that("errors with neither var nor N", {
  fc <- as_fc(N = 10)
  expect_snapshot(fc_split(fc), error = TRUE)
})

test_that("errors with both var and N", {
  fc <- as_fc(N = 10)
  expect_snapshot(fc_split(fc, var = "group", N = 5), error = TRUE)
})

test_that("errors when text_padding is zero", {
  fc <- as_fc(N = 10)
  expect_snapshot(fc_split(fc, N = c(5,5), text_padding = 0), error = TRUE)
})

test_that("errors with invalid label type", {
  fc <- as_fc(N = 10)
  expect_snapshot(fc_split(fc, N = c(5,5), label = 1), error = TRUE)
})

test_that("errors when sel_group used without previous split", {
  fc <- as_fc(N = 10)
  expect_snapshot(fc_split(fc, N = c(5,5), sel_group = "A"), error = TRUE)
})

test_that("handles sel_group in a split", {
  expect_warning(
    fc <- as_fc(N = 100) |>
      fc_split(N = c(60, 40)) |>
      fc_split(N = c(30, 10), sel_group = "group 2")
  )
  expect_no_error(fc |> fc_draw())
  expect_equal(nrow(fc$fc), 5)
  expect_equal(fc$fc$text[5], "group 2\n10 (25.00%)")
})

test_that("handles split after a sel_group", {
  expect_warning(
    fc <- as_fc(N = 100) |>
      fc_split(N = c(60, 40)) |>
      fc_split(N = c(30, 10), sel_group = "group 2")
  )

  expect_warning(
    fc2 <- fc |>
      fc_split(N = c(50, 10), sel_group = "group 1")
  )

  expect_no_error(fc2 |> fc_draw())
  expect_equal(nrow(fc2$fc), 7)
  expect_equal(fc2$fc$text[7], "group 2\n10 (16.67%)")
})

test_that("handles numeric splits correctly", {
  fc <- as_fc(N = 10)
  result <- fc_split(fc, N = c(5,5))
  expect_equal(nrow(result$fc), 3)  # Initial box + 2 split boxes
  expect_equal(unique(result$fc$type[2:3]), "split")
})

test_that("handles factor splits correctly", {
  df <- data.frame(group = factor(rep(c("A","B"), each = 5)))
  fc <- as_fc(df)
  result <- fc_split(fc, var = group)
  expect_equal(nrow(result$fc), 3)  # Initial box + 2 split boxes
  expect_equal(sum(result$fc$n[2:3]), 10)
})

test_that("handles custom labels", {
  fc <- as_fc(N = 10)
  result <- fc_split(fc, N = c(5,5), label = c("Group A", "Group B"))
  expect_match(result$fc$text[2], "Group A")
  expect_match(result$fc$text[3], "Group B")
})

test_that("handles title correctly", {
  fc <- as_fc(N = 10)
  result <- fc_split(fc, N = c(5,5), title = "Test Title")
  expect_equal(sum(result$fc$type == "title_split"), 1)
  expect_equal(result$fc$text[result$fc$type == "title_split"], "Test Title")
})

test_that("handles hide=TRUE correctly", {
  fc <- suppressWarnings(as_fc(N = 10, hide = TRUE))
  result <- fc_split(fc, N = c(6,4))
  expect_equal(nrow(result$fc), 2)
  expect_equal(unique(result$fc$type), "split")
})

test_that("preserves styling parameters", {
  fc <- as_fc(N = 10)
  result <- fc_split(fc, N = c(5,5),
                     text_color = "red",
                     text_fs = 12,
                     bg_fill = "yellow",
                     border_color = "blue")
  new_boxes <- result$fc |> dplyr::filter(type == "split")
  expect_equal(unique(new_boxes$text_color), "red")
  expect_equal(unique(new_boxes$text_fs), 12)
  expect_equal(unique(new_boxes$bg_fill), "yellow")
  expect_equal(unique(new_boxes$border_color), "blue")
})


test_that("trimming trailing zeros", {

  fc1 <- as_fc(N = 100) |>
    fc_split(N = c(25, 75), trim_trailing_zeros = FALSE)

  perc1 <- unique(fc1$fc$perc[fc1$fc$type != "init"])
  expect_equal(perc1, c("25.00", "75.00"))

  fc2 <- as_fc(N = 100) |>
    fc_split(N = c(25, 75), trim_trailing_zeros = TRUE)

  perc2 <- unique(fc2$fc$perc[fc2$fc$type != "init"])
  expect_equal(perc2, c("25", "75"))

})

test_that("add title", {

  fc <- as_fc(N = 100, label = "Assessed for eligibility", title = "Enrollment") |>
    fc_split(N = c(60, 40), label = c("Allocated to control", "Allocated to intervention"), title = "Allocation")

  expect_equal(tail(fc$fc$type, 1), "title_split")
  expect_equal(tail(fc$fc$x, 1), 0.1)
  expect_equal(round(tail(fc$fc$y, 1), 3), 0.333)
  expect_equal(tail(fc$fc$text, 1), "Allocation")

})

test_that("positions boxes after a single-level split", {
  d <- data.frame(A = "Y", B = rep(c("Y", "N"), 4))
  fc <- as_fc(d, label = "All") |>
    fc_split(var = "A") |>
    fc_split(var = "B")

  expect_equal(fc$fc$x[fc$fc$group %in% c("Y // N", "Y // Y")], c(0.25, 0.75))
  expect_no_error(fc_draw(fc))

  d_two <- data.frame(
    G = c("G1", "G1", "G2", "G2"),
    A = "Y",
    B = rep(c("Y", "N"), 2)
  )
  fc_two <- as_fc(d_two, label = "All") |>
    fc_split(var = "G") |>
    fc_split(var = "A") |>
    fc_split(var = "B")

  expect_equal(
    fc_two$fc$x[fc_two$fc$group %in% c("G1 // Y // N", "G1 // Y // Y", "G2 // Y // N", "G2 // Y // Y")],
    c(0.125, 0.375, 0.625, 0.875)
  )
  expect_no_error(fc_draw(fc_two))
})

test_that("positions boxes across consecutive single-level splits and asymmetric branches", {
  d <- data.frame(
    G = c("G1", "G1", "G2", "G2"),
    A = c("Y", "Y", "Y", "N"),
    B = c("B1", "B2", "B1", "B2")
  )
  fc <- as_fc(d, label = "All") |>
    fc_split(var = "G") |>
    fc_split(var = "A") |>
    fc_split(var = "B")

  leaf_x <- fc$fc$x[fc$fc$end]
  expect_false(anyNA(leaf_x))
  expect_true(all(diff(sort(leaf_x)) > 0))
  expect_no_error(fc_draw(fc))

  fc_single <- as_fc(data.frame(A = "Y", B = "Z", C = c("C1", "C2"))) |>
    fc_split(var = "A") |>
    fc_split(var = "B") |>
    fc_split(var = "C")

  expect_equal(fc_single$fc$x[fc_single$fc$end], c(0.25, 0.75))
  expect_no_error(fc_draw(fc_single))
})

test_that("supports cli pluralization across split boxes", {
  fc <- as_fc(N = 6) |>
    fc_split(N = c(1, 5), label = c("patient{?s} A", "patient{?s} B"), text_pattern = "{n} {label}")

  expect_equal(fc$fc$text[2:3], c("1 patient A", "5 patients B"))

  d_sym <- data.frame(
    G = c("G1", "G1", "G2", "G2", "G2"),
    B = c("B1", "B2", "B1", "B2", "B2")
  )
  fc_grp_col <- as_fc(d_sym) |>
    fc_split(var = "G") |>
    fc_split(var = "B", text_pattern = "{G}: {label} ({n})")
  expect_equal(
    fc_grp_col$fc$text[fc_grp_col$fc$type == "split" & grepl(" // ", fc_grp_col$fc$group)],
    c("G1: B1 (1)", "G1: B2 (1)", "G2: B1 (1)", "G2: B2 (2)")
  )

  fc_grp_expr_lbl <- as_fc(d_sym) |>
    fc_split(var = "G") |>
    fc_split(var = "B", label = expression(alpha, beta))
  expr_rows <- fc_grp_expr_lbl$fc$text[fc_grp_expr_lbl$fc$type == "split" & grepl(" // ", fc_grp_expr_lbl$fc$group)]
  expect_equal(expr_rows[[1]], rlang::expr(atop(alpha, "1 (50.00%)")))
  expect_equal(expr_rows[[2]], rlang::expr(atop(beta, "1 (50.00%)")))
  expect_equal(expr_rows[[3]], rlang::expr(atop(alpha, "1 (33.33%)")))
  expect_equal(expr_rows[[4]], rlang::expr(atop(beta, "2 (66.67%)")))

  d_asym <- data.frame(
    G = c("G1", "G1", "G2", "G2"),
    B = c("B1", "B2", "B2", "B2")
  )
  fc_asym <- as_fc(d_asym) |>
    fc_split(var = "G") |>
    fc_split(var = "B", label = c("arm{?s} 1", "arm{?s} 2"), text_pattern = "{n} {label}")
  expect_equal(
    fc_asym$fc$text[fc_asym$fc$type == "split" & grepl(" // ", fc_asym$fc$group)],
    c("1 arm 1", "1 arm 2", "2 arms 2")
  )

  fc_asym_expr <- as_fc(d_asym) |>
    fc_split(var = "G") |>
    fc_split(var = "B", label = c("arm{?s} 1", "arm{?s} 2"), text_pattern = expression(paste("{label}", bold("{n}"))))
  asym_expr_rows <- fc_asym_expr$fc$text[fc_asym_expr$fc$type == "split" & grepl(" // ", fc_asym_expr$fc$group)]
  expect_equal(asym_expr_rows[[1]], rlang::expr(atop("arm 1", paste("", bold("1")))))
  expect_equal(asym_expr_rows[[2]], rlang::expr(atop("arm 2", paste("", bold("1")))))
  expect_equal(asym_expr_rows[[3]], rlang::expr(atop("arms 2", paste("", bold("2")))))

  fc_expr <- as_fc(N = 6) |>
    fc_split(N = c(1, 5), label = c("patient{?s} A", "patient{?s} B"), text_pattern = expression(paste("{label}", bold("{n} patient{?s}"))))

  expect_equal(fc_expr$fc$text[[2]], rlang::expr(atop("patient A", paste("", bold("1 patient")))))
  expect_equal(fc_expr$fc$text[[3]], rlang::expr(atop("patients B", paste("", bold("5 patients")))))
})
