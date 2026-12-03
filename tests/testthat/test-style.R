test_that("palettes cover every sector and can be partly overridden", {
  for (name in names(chart_palettes())) {
    expect_setequal(names(chart_palettes(name)), names(chart_palettes("default")))
  }
  colours <- .resolve_colours(c(Power = "#123456"))
  expect_equal(colours[["Power"]], "#123456")
  expect_equal(colours[["CDR"]], chart_palettes("default")[["CDR"]])
  expect_error(.resolve_colours(c(Powr = "red")), "Unknown sector")
  expect_error(.resolve_colours(c(Power = "notacolour")), "Not a colour")
  expect_error(chart_palettes("neon"), "Unknown palette")
})

test_that("palettes save and load", {
  file <- tempfile(fileext = ".csv")
  save_palette(c(Power = "#123456"), file)
  loaded <- read_palette(file)
  expect_equal(loaded[["Power"]], "#123456")
  expect_length(loaded, length(chart_palettes("default")))
})

test_that("labels are parsed from text", {
  labels <- parse_labels("Renewables & Turbine Efficiency = Renewables\n\nnot a rename\nCDR = Carbon = removal")
  expect_equal(labels, c("Renewables & Turbine Efficiency" = "Renewables", CDR = "Carbon = removal"))
  expect_length(parse_labels(""), 0)
})

test_that("charts use the chosen colours, names, titles and text size", {
  w <- compute_wedges(example_project(), "Reference", "Deep Mitigation")
  labels <- c("Renewables & Turbine Efficiency" = "Renewables", CDR = "Carbon removal")
  p <- plot_waterfall(w, 2050, colours = c(Power = "#123456"), labels = labels,
                      title = "My title", subtitle = FALSE, text_size = 1.3)
  built <- ggplot2::ggplot_build(p)
  rects <- built$data[[3]]
  expect_true(all(.wedge_shades("#123456", 3) %in% rects$fill))   # three Power wedges
  expect_equal(p$labels$title, "My title")
  expect_null(p$labels$subtitle)
  expect_true("Carbon\nremoval" %in% ggplot2::layer_scales(p)$x$labels)
  expect_true(any(grepl("^Renewables\n", built$data[[5]]$label)))

  q <- plot_wedges(w, colours = "greyscale", labels = labels, subtitle = "Custom")
  expect_equal(q$labels$subtitle, "Custom")
  labels_drawn <- unlist(lapply(ggplot2::ggplot_build(q)$data, function(layer) layer$label))
  expect_true("Renewables" %in% labels_drawn)
})

test_that("charts save as PNG and PDF", {
  w <- compute_wedges(example_project(), "Reference", "Deep Mitigation")
  for (format in c("png", "pdf")) {
    file <- tempfile(fileext = paste0(".", format))
    save_chart(plot_wedges(w), file, width = 8, height = 5, dpi = 72)
    expect_gt(file.size(file), 1000)
  }
  expect_error(save_chart(plot_wedges(w), tempfile(fileext = ".gif")), "png")
})
