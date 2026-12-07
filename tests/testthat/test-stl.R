context("test-stl")

test_that("Seasonal STL", {
  tsbl_uad <- as_tsibble(USAccDeaths)
  dcmp <- tsbl_uad %>% model(STL(value)) %>% components()
  stats_dcmp <- stats::stl(USAccDeaths, s.window = 11)

  expect_equivalent(
    dcmp$trend,
    unclass(stats_dcmp$time.series[,"trend"])
  )
  expect_equivalent(
    dcmp$season_year,
    unclass(stats_dcmp$time.series[,"seasonal"])
  )
  expect_equivalent(
    dcmp$remainder,
    unclass(stats_dcmp$time.series[,"remainder"])
  )
  expect_equal(
    dcmp$value - dcmp$season_year,
    dcmp$season_adjust
  )
})


test_that("Non-seasonal STL", {
  tsbl_www <- as_tsibble(WWWusage)
  dcmp <- tsbl_www %>% model(STL(value)) %>% components()
  stats_dcmp <- stats::supsmu(seq_along(WWWusage), WWWusage)

  expect_equivalent(
    dcmp$trend,
    stats_dcmp$y
  )
  expect_equivalent(
    dcmp$remainder,
    unclass(WWWusage - stats_dcmp$y)
  )
  expect_equal(
    dcmp$value,
    dcmp$season_adjust
  )
})


test_that("Multiple seasonality STL", {
  dt <- tsibble(idx = seq_len(100),
                y = rep(1:4, length.out = 100) + rep(1:7, length.out = 100),
                index = idx)
  dcmp <- dt %>% model(STL(y ~ season(4) + season(7))) %>% components()

  expect_equal(
    dcmp$trend,
    rep(6.5, 100),
    tolerance = 0.01
  )
  expect_equal(
    dcmp$remainder,
    rep(0, 100),
    tolerance = 0.01
  )
  expect_equal(
    dcmp$season_4,
    rep(1:4, length.out = 100) - 2.5,
    tolerance = 0.01
  )
  expect_equal(
    dcmp$season_7,
    rep(1:7, length.out = 100) - 4,
    tolerance = 0.01
  )
  expect_equal(
    dcmp$y - dcmp$season_4 - dcmp$season_7,
    dcmp$season_adjust
  ) %>%
    expect_equal(
      dcmp$trend + dcmp$remainder
    )
})

test_that("Periodic STL decomposition with non-integer period", {
  y <- sin(2 * pi * seq_len(200) / 10.25)
  tsbl <- tsibble::tsibble(t = seq_along(y), y = y, index = t)

  dcmp <- tsbl %>%
    model(STL(y ~ season(period = 10.25, window = "periodic"))) %>%
    components()
  expect_equal(
    dcmp$season_10.25,
    as.numeric(stats::stl(ts(y, frequency = 10), "periodic")$time.series[, "seasonal"])
  )

  # An infinite window is also periodic
  inf_dcmp <- tsbl %>%
    model(STL(y ~ season(period = 10.25, window = Inf))) %>%
    components()
  expect_equal(inf_dcmp$season_10.25, dcmp$season_10.25)
})

test_that("STL glance shows window sizes", {
  mdl <- as_tsibble(USAccDeaths) %>% model(STL(value))
  stats_dcmp <- stats::stl(USAccDeaths, s.window = 11)
  expect_equal(
    unlist(fabletools::glance(mdl)[c("trend_window", "season_year_window", "lowpass_window")]),
    c(trend_window = stats_dcmp$win[["t"]], season_year_window = 11,
      lowpass_window = stats_dcmp$win[["l"]])
  )

  dt <- tsibble(idx = seq_len(100),
                y = rep(1:4, length.out = 100) + rep(1:7, length.out = 100),
                index = idx)
  out <- dt %>%
    model(STL(y ~ trend(window = 21) + season(4, window = "periodic") + season(7))) %>%
    fabletools::glance()
  expect_equal(out$trend_window, 21)
  expect_equal(out$season_4_window, Inf)
  expect_equal(out$season_7_window, 15)

  out <- as_tsibble(WWWusage) %>% model(STL(value)) %>% fabletools::glance()
  expect_equal(out$trend_window, NA_real_)
  expect_equal(out$lowpass_window, NA_real_)
})

test_that("STL uses the iterations argument", {
  tsbl <- tsibble(idx = seq_len(200), y = sin(seq_len(200)^1.5), index = idx)
  dcmp <- function(iterations){
    tsbl %>%
      model(STL(y ~ season(4) + season(7), iterations = iterations)) %>%
      components()
  }
  expect_false(isTRUE(all.equal(dcmp(1)$season_4, dcmp(2)$season_4)))
})

test_that("STL default seasonal windows increase with the period", {
  tsbl <- tsibble(idx = seq_len(200), y = sin(seq_len(200)^1.5), index = idx)
  out <- tsbl %>%
    model(STL(y ~ season(30) + season(4) + season(7))) %>%
    fabletools::glance()
  expect_equal(out$season_4_window, 11)
  expect_equal(out$season_7_window, 15)
  expect_equal(out$season_30_window, 19)
})
