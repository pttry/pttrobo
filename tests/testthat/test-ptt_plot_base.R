test_that("new and updated plots have one TosiData toolbar link", {
  data <- tibble::tibble(
    time = as.Date(c("2020-01-01", "2021-01-01")),
    series = "A",
    value = c(1, 2)
  )
  plot <- ptt_plot(data, series, "Example", caption = "Source")
  updated <- ptt_plot_add_secondary_traces2(plot, data, grouping = series, name = "Other")

  for (widget in list(plot, updated)) {
    buttons <- do.call(c, widget$x$config$modeBarButtons)
    labels <- vapply(buttons, `[[`, "", "name")
    mark <- buttons[labels == "Powered by TosiData"]
    expect_length(mark, 1L)
    expect_false("Powered by Robonomist" %in% labels)
    expect_match(as.character(mark[[1]]$click), "https://tosidata.com/", fixed = TRUE)
  }
})
