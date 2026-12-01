test_that("plot_metab_data creates a five-panel plot", {
  plot <- plot_metab_data(metab_plot_data())

  expect_s3_class(plot, "ggplot")
  expect_equal(
    levels(plot$data$panel),
    c(
      "DO_mgL",
      "DO_pctsat",
      "depth",
      "temp_water",
      "light"
    )
  )
  expect_equal(
    plot$data$value[plot$data$variable == "DO.pctsat"],
    c(100 * 8 / 9, NA_real_, 100 * 8.4 / 9.2)
  )
})

test_that("plot_metab_data breaks lines across missing timestamps", {
  data <- metab_plot_data()[c(1, 2, 2, 3), ]
  data$solar.time <- data$solar.time[1] + c(0, 1, 3, 4) * 3600
  data$DO.sat <- rep(9, 4)
  data <- data[c(4, 2, 1, 3), ]

  plot <- plot_metab_data(data, cols = c("DO.obs", "DO.sat"))
  lines <- ggplot2::layer_data(plot)

  expect_equal(
    unname(sort(as.integer(table(lines$group)))),
    rep(2L, 6)
  )
  expect_equal(
    unname(vapply(split(lines$x, lines$group), diff, numeric(1))),
    rep(3600, 6)
  )
})

test_that("plot_metab_data shows isolated observations as points", {
  data <- metab_plot_data()[c(1, 2, 2, 3, 3), ]
  data$solar.time <- data$solar.time[1] + c(0, 1, 2, 3, 5) * 3600
  data$DO.obs[c(3, 4)] <- c(NA, 8.6)

  plot <- plot_metab_data(data, cols = "DO.obs")
  lines <- ggplot2::layer_data(plot, 1)
  points <- ggplot2::layer_data(plot, 2)

  expect_equal(lines$x, as.numeric(data$solar.time[1:2]))
  expect_equal(points$x, as.numeric(data$solar.time[4:5]))
})

test_that("plot_metab_data validates its input", {
  expect_snapshot(error = TRUE, {
    plot_metab_data(1)
  })

  expect_snapshot(error = TRUE, {
    plot_metab_data(metab_plot_data()[c("solar.time", "DO.obs")])
  })

  data <- metab_plot_data()
  data$light <- as.character(data$light)
  expect_snapshot(error = TRUE, {
    plot_metab_data(data)
  })
})
