test_that("export with no record", {
  set.seed(1)
  des <- suppressMessages(takeout())
  fn <- tempfile()
  suppressMessages(export_design(des, file = fn, overwrite = TRUE, author = "Emi Tanaka"))
  dat <- openxlsx2::read_xlsx(fn, sheet = 2)

  expect_equal(dat, as_tibble(des), ignore_attr = TRUE)
})

test_that("export with record", {
  set.seed(1)
  des <- takeout(menu_split(t1 = 2, t2 = 3, r = 2)) %>%
    set_rcrds(yield = mainplot,
              height = subplot,
              genotype = subplot,
              yield_date = mainplot) %>%
    expect_rcrds(yield > 0,
                 #date = to_be_date(range = edibble::)
                 100 > height,
                 height > 0,
                 factor(genotype, levels = c("A", "B")))


  fn <- tempfile()
  suppressMessages(export_design(des, file = fn, overwrite = TRUE))
  dat <- openxlsx2::read_xlsx(fn, sheet = 2)
  expect_equal(dat, as_tibble(des), ignore_attr = TRUE)

  dat <- openxlsx2::read_xlsx(fn, sheet = "Data.mainplot")
  out1 <- data.frame(mainplot = c("mainplot1", "mainplot2", "mainplot3", "mainplot4"),
                    trt = c("trt11", "trt11", "trt12", "trt12"),
                    yield = NA_real_,
                    yield_date = NA_real_)
  expect_equal(out1, dat, ignore_attr = TRUE)

  dat <- openxlsx2::read_xlsx(fn, sheet = "Data.subplot")
  out2 <- data.frame(subplot = c("subplot01", "subplot02", "subplot03", "subplot04", "subplot05",
                                "subplot06", "subplot07", "subplot08", "subplot09", "subplot10",
                                "subplot11", "subplot12"),
                    mainplot = c("mainplot1", "mainplot1", "mainplot1", "mainplot2", "mainplot2",
                                 "mainplot2", "mainplot3", "mainplot3", "mainplot3", "mainplot4",
                                 "mainplot4", "mainplot4"),
                    trt2 = c("trt22", "trt21", "trt23", "trt22", "trt21", "trt23", "trt22",
                             "trt21", "trt23", "trt22", "trt21", "trt23"),
                    height = NA_real_,
                    genotype = NA_real_)
  expect_equal(out2, dat, ignore_attr = TRUE)

  # check hide_treatments
  suppressMessages(export_design(des, file = fn, overwrite = TRUE, hide_treatments = TRUE))
  dat <- openxlsx2::read_xlsx(fn, sheet = "Data.mainplot")
  expect_equal(out1[-2], dat, ignore_attr = TRUE)
  dat <- openxlsx2::read_xlsx(fn, sheet = "Data.subplot")
  expect_equal(out2[-3], dat, ignore_attr = TRUE)

  # check for Variables
  dat <- openxlsx2::read_xlsx(fn, sheet = "Variables")
  expect_equal(dat$variable, c("mainplot", "subplot", "trt1", "trt2", "yield", "height", "genotype",
                               "yield_date"))
  expect_equal(dat$type, c("unit", "unit", "trt", "trt", "rcrd", "rcrd", "rcrd", "rcrd"))
  expect_equal(dat$nlevels, c(4, 12, 2, 3, 4, 12, 12, 4))
  expect_equal(dat$record, c(NA, NA, NA, NA, "numeric", "numeric", "factor", NA))
  expect_equal(dat$value, c(NA, NA, NA, NA, "> 0", "between 0 and 100 inclusive", "A",
                            NA))
  expect_equal(dat[[6]], c(NA, NA, NA, NA, NA, NA, "B", NA))

})

test_that("export preserves nested labels and links records to the correct units", {
  skip_if_not_installed("openxlsx2")

  cases <- list(
    list(nested = c("row", "col"), rows = seq_len(12), levels = c(6, 4, 12)),
    list(nested = c("row", "col", "plate"), rows = seq_len(12), levels = c(6, 4, 12)),
    list(nested = c("row", "col", "plate"), rows = c(12, 7, 8, 1, 2, 5), levels = c(4, 4, 6))
  )

  for (case in cases) {
    des <- design("Nested recordings") |>
      set_units(tray = 2,
                col = nested_in(tray, 2),
                row = nested_in(tray, 3),
                plate = nested_in(tray, crossed_by(col, row))) |>
      set_trts(sampling_points = c("0", "3"), genotype = 2) |>
      allot_table(sampling_points:genotype ~ plate,
                  label_nested = all_of(case$nested), seed = 81) |>
      set_rcrds(nodule_number = plate, y = plate) |>
      expect_rcrds(nodule_number >= 0L, factor(y, levels = c("yes", "no")))

    des <- des[case$rows, ]
    file <- tempfile(fileext = ".xlsx")
    suppressMessages(export_design(des, file = file))
    data <- openxlsx2::read_xlsx(file, sheet = "Data", show_formula = TRUE)
    plates <- openxlsx2::read_xlsx(file, sheet = "Data.plate")
    variables <- openxlsx2::read_xlsx(file, sheet = "Variables")
    rows <- match(paste(data$tray, data$plate), paste(plates$tray, plates$plate))

    expect_false(anyNA(rows))
    expect_identical(data$row, plates$row[rows])
    expect_identical(data$col, plates$col[rows])
    expect_equal(variables$nlevels[match(c("row", "col", "plate"), variables$variable)],
                 case$levels)
    expect_identical(variables$record[match(c("nodule_number", "y"), variables$variable)],
                     c("integer", "factor"))
    expect_identical(variables$value[match(c("nodule_number", "y"), variables$variable)],
                     c(">= 0", "yes"))

    for (record in c("nodule_number", "y")) {
      col <- match(record, names(plates))
      cells <- vapply(rows + 1L, function(row) openxlsx2::wb_dims(from_row = row, from_col = col),
                      character(1))
      expect_identical(as.character(data[[record]]), paste0("Data.plate!", cells))
    }
  }
})
