## data for incidence rate

# dates
set.seed(3)
sample_data <- as.integer(sample.int(3285, 500, replace = TRUE))
sample_dates <- as.Date("2013-01-01") + sample_data

sample_dates <- sample_dates[lubridate::year(lubridate::as_date(sample_dates,
  origin = "1970-01-01"
)) < 2020]
sample_dates <- c(as.Date("2013-01-01"), sample_dates, as.Date("2019-12-28"))

sample_df <- data.frame(CASES = sample_dates)

# incidence objects
historic_data <- incidence::incidence(sample_df$CASES, interval = "1 epiweek")
historic_data_d <- incidence::incidence(sample_df$CASES, interval = "1 day")
historic_data_short <- historic_data[historic_data$dates <= "2013-05-26", ]
historic_data_w_short <- historic_data[historic_data$dates <= "2017-05-01", ]
historic_data_w_short <- historic_data_w_short[historic_data_w_short$dates >=
  "2013-05-01", ]

test_that("Endemic channel throws expected erors", {
  expect_error(endemic_channel(incidence_historic = c(20, 53, 90, 63)))
  expect_error(endemic_channel(incidence_historic = historic_data_short))
  expect_error(endemic_channel(
    incidence_historic = historic_data,
    observations = c(0, 0, -1)
  ))
  expect_error(endemic_channel(
    incidence_historic = historic_data_d,
    observations = seq(1, 52)
  ))
  expect_error(endemic_channel(
    incidence_historic = historic_data,
    observations = seq(1, 54)
  ))
})

test_that("Endemic channel works as expected", {
  expect_type(endemic_channel(
    incidence_historic = historic_data_w_short
  ), "list")
  expect_type(endemic_channel(
    incidence_historic = historic_data,
    observations = seq(1, 52)
  ), "list")
  expect_type(endemic_channel(
    incidence_historic = historic_data,
    plot = TRUE
  ), "list")
  expect_type(endemic_channel(
    incidence_historic = historic_data,
    observations = seq(1, 52),
    method = "geometric"
  ), "list")
  expect_type(endemic_channel(
    incidence_historic = historic_data,
    observations = seq(1, 52),
    method = "median"
  ), "list")
  expect_type(endemic_channel(
    incidence_historic = historic_data,
    observations = seq(1, 52),
    method = "mean"
  ), "list")
  expect_type(endemic_channel(
    incidence_historic = historic_data,
    observations = seq(1, 52),
    method = "unusual_behavior"
  ), "list")
  expect_type(endemic_channel(
    incidence_historic = historic_data,
    observations = seq(1, 52),
    method = "geometric",
    outliers_handling = "ignored"
  ), "list")
  expect_type(endemic_channel(
    incidence_historic = historic_data,
    observations = seq(1, 52),
    method = "geometric",
    outliers_handling = "included"
  ), "list")
  expect_type(endemic_channel(
    incidence_historic = historic_data,
    observations = seq(1, 52),
    method = "geometric",
    outliers_handling = "replaced_by_median"
  ), "list")
  expect_type(endemic_channel(
    incidence_historic = historic_data,
    observations = seq(1, 52),
    method = "geometric",
    outliers_handling = "replaced_by_mean"
  ), "list")
  expect_type(endemic_channel(
    incidence_historic = historic_data,
    observations = seq(1, 52),
    method = "geometric",
    outliers_handling = "replaced_by_geometric_mean"
  ), "list")
  expect_type(endemic_channel(
    incidence_historic = historic_data,
    observations = seq(1, 52),
    method = "geometric",
    outliers_handling = "replaced_by_geometric_mean",
    geometric_method = "optimized"
  ), "list")
  expect_type(endemic_channel(
    incidence_historic = historic_data,
    observations = seq(1, 52),
    plot = TRUE
  ), "list")
  expect_identical(dim(endemic_channel(
    incidence_historic = historic_data,
    observations = seq(1, 52)
  )), c(52L, 4L))
})

test_that("Endemic channel vignette renders clear figure under html_vignette", {
  vignette_path <- testthat::test_path(
    "..", "..", "vignettes", "endemic_channel.Rmd"
  )
  skip_if_not(file.exists(vignette_path))
  skip_if_not_installed("knitr")
  skip_if_not_installed("rmarkdown")

  tmp_dir <- tempfile("vignette_test_")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  old_chunk <- knitr::opts_chunk$get()
  old_knit <- knitr::opts_knit$get()
  on.exit(
    {
      knitr::opts_chunk$restore(old_chunk)
      knitr::opts_knit$restore(old_knit)
    },
    add = TRUE
  )

  hv_opts <- rmarkdown::html_vignette()$knitr$opts_chunk
  do.call(knitr::opts_chunk$set, hv_opts)
  knitr::opts_chunk$set(fig.path = file.path(tmp_dir, "fig-"))
  knitr::opts_knit$set(root.dir = dirname(vignette_path))

  md_path <- file.path(tmp_dir, "endemic_channel.md")
  knitr::knit(
    input = vignette_path,
    output = md_path,
    envir = new.env(parent = globalenv()),
    quiet = TRUE
  )

  fig_files <- list.files(
    tmp_dir,
    pattern = "\\.png$",
    full.names = TRUE
  )
  expect_gte(length(fig_files), 1L)

  con <- file(fig_files[1], "rb")
  dims <- tryCatch(
    {
      seek(con, where = 16L)
      readBin(con, what = "integer", n = 2L, size = 4L, endian = "big")
    },
    finally = close(con)
  )

  expect_gte(dims[1], 576L)
  expect_gt(dims[1], dims[2])

  md_lines <- readLines(md_path, warn = FALSE)
  img_lines <- grep(
    basename(fig_files[1]),
    md_lines,
    fixed = TRUE,
    value = TRUE
  )
  expect_length(img_lines, 1L)
  expect_match(img_lines, 'width="100%"', fixed = TRUE)
})
