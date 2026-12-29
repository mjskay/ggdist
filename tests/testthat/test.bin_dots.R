# Tests for dotplot binning/layout methods
#
# Author: mjskay
###############################################################################

automatic_bin = function(x, binwidth) {
  dots = data.frame(x = x, y = rep(0, length(x)), order = seq_along(x), group = rep(1L, length(x)))
  layout_bin(dots = dots)@binner(x, binwidth)[c("bins", "bin_midpoints")]
}

test_that("binning works on symmetric distributions", {
  expect_equal(
    automatic_bin(0, binwidth = .5),
    list(bins = 1, bin_midpoints = 0)
  )

  expect_equal(
    automatic_bin(c(1,2,3), binwidth = 1),
    list(bins = c(1, 2, 3), bin_midpoints = c(1, 2, 3))
  )

  expect_equal(
    automatic_bin(c(1,2,3), binwidth = 2.01),
    list(bins = c(1, 1, 1), bin_midpoints = 2)
  )

  expect_equal(
    automatic_bin(qnorm(ppoints(20, a = 1/2)), binwidth = .5),
    list(
      bins = c(1, 2, 2, 3, 3, 3, 4, 4, 4, 4, 5, 5, 5, 5, 6, 6, 6, 7, 7, 8),
      bin_midpoints = c(
        -1.95996398454005, -1.29494042565723,
        -0.766174708557979, -0.258234484056547, 0.258234484056547, 0.766174708557979,
        1.29494042565723, 1.95996398454005
      )
    )
  )

  expect_equal(
    automatic_bin(ppoints(12, a = 1/2), binwidth = .25),
    list(
      bins = c(1, 1, 1, 2, 2, 2, 3, 3, 3, 4, 4, 4),
      bin_midpoints = c(0.125, 0.375, 0.625, 0.875)
    )
  )

  expect_equal(
    automatic_bin(ppoints(9, a = 1/2), binwidth = .25),
    list(
      bins = c(1, 1, 1, 2, 2, 2, 3, 3, 3),
      bin_midpoints = c(0.166666666666667, 0.5, 0.833333333333333)
    )
  )

  expect_equal(automatic_bin(c(1,2,2,3,3), binwidth = 1),
    list(bins = c(1L, 2L, 2L, 3L, 3L), bin_midpoints = c(1, 2, 3))
  )

  expect_equal(automatic_bin(c(1,2,3), binwidth = 1),
    list(bins = c(1, 2, 3), bin_midpoints = c(1, 2, 3))
  )

  expect_equal(automatic_bin(c(1,2,2,3), binwidth = 1),
    list(bins = c(1, 2, 2, 3), bin_midpoints = c(1, 2, 3))
  )

  expect_equal(automatic_bin(c(1,2), binwidth = 1.01),
    list(bins = c(1, 1), bin_midpoints = 1.5)
  )

  expect_equal(automatic_bin(c(1,2), binwidth = 1),
    list(bins = c(1, 2), bin_midpoints = c(1, 2))
  )

  expect_equal(automatic_bin(c(1:5, 5.5), binwidth = 4),
    list(bins = c(1, 1, 1, 2, 2, 2), bin_midpoints = c(2, 4.75))
  )

  expect_equal(automatic_bin(1:8, binwidth = 2.1),
    list(bins = c(1, 1, 1, 2, 2, 3, 3, 3), bin_midpoints = c(2, 4.5, 7))
  )
})

test_that("bin sweeping fixes edge effects", {
  x = sort(round(-qexp(ppoints(20), 1/4)))

  ref = list(
    bins = c(1,2,3,4,4,5,5,5,6,6,6,6,6,6,7,7,7,7,7,7),
    bin_midpoints = c(-15,-10,-8,-6.5,-4.5,-2.5,-0.5)
  )
  expect_equal(automatic_bin(x, 2), ref)

  expect_equal(
    automatic_bin(c(x, x + 20), 2),
    list(
      bins = c(ref$bins, ref$bins + max(ref$bins)),
      bin_midpoints = c(ref$bin_midpoints, ref$bin_midpoints + 20)
    )
  )
})

test_that("binning works on empty data", {

  expect_equal(automatic_bin(double(), binwidth = 1),
    list(bins = integer(0), bin_midpoints = numeric(0))
  )

  expect_equal(wilkinson_bin_from_center(double(), binwidth = 1),
    list(bins = integer(0), bin_midpoints = numeric(0))
  )

  expect_equal(wilkinson_bin_to_right(double(), binwidth = 1),
    list(bins = integer(0), bin_midpoints = numeric(0), bin_left = numeric(0), bin_right = numeric(0))
  )

  expect_equal(wilkinson_bin(double(), binwidth = 1),
    list(bins = integer(0), bin_midpoints = numeric(0))
  )
})


test_that("bin nudging works", {

  # when no nudging required
  expect_equal(
    nudge_bins(double(), binwidth = 1),
    double()
  )
  expect_equal(
    nudge_bins(1, binwidth = 1),
    1
  )
  expect_equal(
    nudge_bins(c(1,2), binwidth = 1),
    c(1,2)
  )
  expect_equal(
    nudge_bins(c(1,2,3,4), binwidth = 1),
    c(1,2,3,4)
  )
  expect_equal(
    nudge_bins(bin_midpoints = c(1,2,3), binwidth = 1),
    c(1,2,3)
  )

  # on even number of bins
  expect_equal(
    nudge_bins(bin_midpoints = c(1,2), binwidth = 1.1),
    c(0.95,2.05)
  )
  expect_equal(
    nudge_bins(c(1,2,3,4), binwidth = 1.1),
    c(.85,1.95,3.05,4.15)
  )

  # on odd number of bins
  expect_equal(
    nudge_bins(c(1,2,3), binwidth = 1.1),
    c(0.9,2,3.1)
  )

  # with weights and some initial gaps > binwidth
  expect_equal(
    nudge_bins(c(-0.51, 0.51, 0.52), binwidth = 1.0, count = c(1,1,5)),
    c(-1.2, -0.2, 0.8)
  )

  expect_equal(
    nudge_bins(c(0, 0.5, 1.7), binwidth = 1.0, count = c(10,1,5)),
    c(-0.125, 0.875, 1.875)
  )
})


test_that("binwidth = 0 works", {
  for (layout in list("bin", "bar", "weave", "hex", "strata", "swarm")) {
    expect_equal(
      bin_dots(c(0,1,1,1,2,3), binwidth = 0, layout = !!layout)[c("x", "y")],
      data.frame(x = c(0,1,1,1,2,3), y = 0)
    )
  }
})

test_that("bin layouts work", {
  ref = data.frame(
    x = c(0.6, 2.6, 2.6, 4.6, 4.6),
    y = c(1, 1, 3, 1, 3),
    group = 1L,
    bin = c(1L,  2L, 2L, 3L, 3L)
  )
  expect_equal(bin_dots(1:5, 0, binwidth = 2, layout = "bin"), ref)

  ref = data.frame(
    x = c(1, 2, 3, 4.5, 5.1),
    y = c(0.75, 2.25, 0.75, 0.75, 2.25),
    group = 1L,
    bin = c(1L,  1L, 2L, 3L, 3L)
  )
  expect_equal(bin_dots(c(1:3, 4.5, 5.1), 0, binwidth = 1.5, layout = "weave"), ref, ignore_attr = "row.names")

  expect_error(bin_dots(1:5, 0, binwidth = 2, layout = "abc"))
})


test_that("swarm layout works", {
  ref = data.frame(
    x = 1:6 * sqrt(3),
    y = c(1, 2, 1, 2, 1, 2),
    group = 1L
  )
  expect_equal(bin_dots(1:6 * sqrt(3), 0, binwidth = 2, layout = "swarm"), ref)

  ref = data.frame(
    x = 1:7,
    y = 0.5,
    group = 1L
  )
  expect_equal(bin_dots(1:7, 0, binwidth = 1, layout = "swarm"), ref)
})



test_that("old beeswarm layout works", {
  skip_if_not_installed("beeswarm")

  ref = data.frame(
    x = 1:5,
    y = c(1, 2.73205080756888, 1, 2.73205080756888,  1),
    group = 1L
  )
  expect_equal(bin_dots(1:5, 0, binwidth = 2, layout = "oldswarm"), ref)

  ref = data.frame(
    x = 1:7,
    y = 0.5,
    group = 1L
  )
  expect_equal(bin_dots(1:7, 0, binwidth = 1, layout = "oldswarm"), ref)
})

test_that("stratified swarm layout works", {
  ref = data.frame(
    x = 1:5,
    y = c(1, 3, 1, 3,  1),
    group = 1L
  )
  expect_equal(bin_dots(1:5, 0, binwidth = 2, layout = "strata"), ref)

  ref = data.frame(
    x = 1:7,
    y = c(1.5, 7.5, 4.5, 1.5, 7.5, 4.5, 1.5),
    group = 1L
  )
  expect_equal(bin_dots(1:7, 0, binwidth = 3, layout = layout_strata(strata = 4)), ref)

  ref = data.frame(
    x = 1:7,
    y = 0.5,
    group = 1L
  )
  expect_equal(bin_dots(1:7, 0, binwidth = 1, layout = layout_strata(strata = 4)), ref)

  ref = data.frame(
    x = 1:9,
    y = rep_len(c(1, 3), 9),
    group = 1L
  )
  expect_equal(bin_dots(1:9, 0, binwidth = 2, layout = layout_strata(strata = 4)), ref)

  ref = data.frame(
    x = 1:9,
    y = rep_len(c(1, 2.75), 9),
    group = 1L
  )
  expect_equal(bin_dots(1:9, 0, binwidth = 2, layout = layout_strata(strata = 8)), ref)

  ref = data.frame(
    x = c(1, 2, 2, 3),
    y = c(0.12625, 0.37875, -0.63125, 0.12625),
    group = 1L
  )
  expect_equal(bin_dots(c(1,2,2,3), 0, binwidth = 1.01, side = "both", layout = layout_strata(strata = 4)), ref)

  ref = data.frame(
    x =     c(1,  1, 1, 1,  1,  2, 2, 2, 2,  2, 3, 3,  3,  3, 3),
    y =     c(0, -2, 1, 2, -1, -2, 2, 0, 1, -1, 1, 0, -2, -1, 2),
    group = c(1,  2, 1, 2,  1,  2, 2, 1, 1,  1, 2, 1,  2,  1, 2)
  )
  expect_equal(bin_dots(ref$x, 0, group = ref$group, binwidth = 1, side = "both", layout = layout_strata(strata = 4)), ref)
})

test_that("dots spaced at the binwidth work", {
  ref = data.frame(
    x = c(0.1, 0.1, 0.1, 0.1, 0.1, 0.2, 0.2, 0.2, 0.2, 0.2, 0.3, 0.3, 0.3, 0.3, 0.3),
    y = c(0.05, 0.15, 0.25, 0.35, 0.45, 0.05, 0.15, 0.25, 0.35, 0.45, 0.05, 0.15, 0.25, 0.35, 0.45),
    group = 1L,
    bin = c(1, 1, 1, 1, 1, 2, 2, 2, 2, 2, 3, 3, 3, 3, 3)
  )
  expect_equal(bin_dots(ref$x, binwidth = 0.1, layout = "bin"), ref)
  expect_equal(bin_dots(ref$x, binwidth = 0.1, layout = "swarm"), ref[c("x", "y", "group")])
  expect_equal(bin_dots(ref$x, binwidth = 0.1, layout = "strata", strata = 1), ref[c("x", "y", "group")])
})

test_that("small bins work", {
  expect_equal(wilkinson_bin(c(0, .Machine$double.eps*2), .Machine$double.eps)$bins, 1:2)
})

test_that("weave layout with side = both works", {
  ref = data.frame(
    x = c(-1.5, 1.5, 2.5, 4.5, 5, 6, 7, 7.5, 8.5, 10.5, 11, 12, 13, 13.5, 14.5, 16.5, 17, 18, 19, 19.5, 20.5, 22.5, 23, 24, 25, 25.5, 26.5, 28.5, 31.5, 32.5),
    y = c(-2.4, -8.4, 3.6, -2.4, 9.6, -14.4, 15.6, -8.4, 3.6, -2.4, 9.6, -14.4, 15.6, -8.4, 3.6, -2.4, 9.6, -14.4, 15.6, -8.4, 3.6, -2.4, 9.6, -14.4, 15.6, -8.4, 3.6, -2.4, -8.4, 3.6),
    group = c(1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L),
    bin = c(1, 1, 1, 2, 2, 2, 2, 2, 2, 3, 3, 3, 3, 3, 3, 4, 4, 4, 4, 4, 4, 5, 5, 5, 5, 5, 5, 6, 6, 6)
  )

  expect_equal(bin_dots(x = 1:30, binwidth = 6, layout = "weave", side = "both"), ref, ignore_attr = "row.names")
})
