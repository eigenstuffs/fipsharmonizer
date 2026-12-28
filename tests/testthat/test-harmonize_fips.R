# A (01001) sends 25% to B (01003) in 1980 and 10% in 1990; C (01005) merges
# into B; D (02001) splits but has no population weight.
xw <- data.frame(
  fips_from = c("01001", "01001", "01003", "01005", "02001", "02001",
                "01001", "01001", "01003", "01005"),
  fips_to   = c("01001", "01003", "01003", "01003", "02001", "02003",
                "01001", "01003", "01003", "01003"),
  weight    = c(.75, .25, 1, 1, NA, NA, .9, .1, 1, 1),
  m1_weight = c(.5, .5, 1, 1, .6, .4, .5, .5, 1, 1),
  year_from = c(rep(1980, 6), rep(1990, 4)), year_to = 2020)
df <- data.frame(fips = c(1001, 1003, 1005), n = c(100, 200, 40),
                 name = c("A", "B", "C"))

test_that("each county is counted once when several decades are loaded", {
  r <- harmonize_fips(df, "fips", 1990, 2020, weight_vars = "n", crosswalk = xw)
  expect_equal(r$n, c(90, 250))
  r <- harmonize_fips(df, "fips", 1985, 2020, weight_vars = "n", crosswalk = xw)
  expect_equal(r$n, c(75, 265))
})

test_that("numeric agg_vars keep their total and text stays with the county", {
  r <- harmonize_fips(df[3:1, ], "fips", 1990, 2020, agg_vars = c("n", "name"), crosswalk = xw)
  expect_equal(sum(r$n), 340)
  expect_equal(r$name, c("A", "B"))
})

test_that("missing population weights fall back on area weights", {
  d <- data.frame(fips = "02001", n = 10)
  expect_warning(r <- harmonize_fips(d, "fips", 1980, 2020, weight_vars = "n", crosswalk = xw), "area weights")
  expect_equal(r$n, c(6, 4))
  expect_error(harmonize_fips(d, "fips", 1980, 2020, weight_vars = "n",
                              crosswalk = xw[names(xw) != "m1_weight"]), "02001")
})

test_that("missing values stay missing and unknown codes warn", {
  d <- transform(df, n = c(NA, 200, 40))
  r <- harmonize_fips(d, "fips", 1990, 2020, weight_vars = "n", crosswalk = xw)
  expect_equal(r$n, c(NA, 240))
  d <- rbind(df, data.frame(fips = 99999, n = 1, name = "Z"))
  expect_warning(r <- harmonize_fips(d, "fips", 1990, 2020, weight_vars = "n", crosswalk = xw), "99999")
  expect_equal(sum(r$n), 341)
})

test_that("input problems are reported", {
  expect_error(harmonize_fips(df, "fips", 1990, 2020, crosswalk = xw[names(xw) != "weight"]), "weight")
  expect_error(harmonize_fips(df, "fips", 1990, 2020, crosswalk = xw, weight_type = "equal"), "supported")
})

test_that("fips_crosswalk.csv is complete and follows the year of the data", {
  f <- test_path("../../data/input/fips2county/fips_crosswalk.csv")
  skip_if_not(file.exists(f))
  x <- readr::read_csv(f, show_col_types = FALSE)
  expect_true(all(nchar(c(x$fips_from, x$fips_to)) == 5))
  w <- tapply(x$weight, paste(x$fips_from, x$year_from), sum)
  expect_equal(unname(c(w)), rep(1, length(w)))

  h <- function(fips, year) harmonize_fips(data.frame(fips = fips, n = 1000), "fips", year, 2023,
                                           weight_vars = "n", crosswalk = x, handle_special_cases = FALSE)
  expect_equal(h("08013", 2000)$fips, c("08013", "08014"))  # before Broomfield
  expect_equal(h("08013", 2001)$fips, c("08013", "08014"))  # created that November
  expect_equal(h("08013", 2005)$n, 1000)                    # after it
  expect_equal(h("51153", 1970)$fips, c("51153", "51683", "51685"))
  expect_equal(h("51199", 1970)$fips, c("51199", "51700", "51735"))
  expect_equal(h("51199", 1990)$fips, c("51199", "51700"))
  expect_equal(h("51199", 2010)$n, 1000)
  expect_warning(h("02230", 1980), "not in the crosswalk")  # reused Alaska code
  expect_equal(h("46113", 2010)$fips, "46102")
  expect_setequal(h("09003", 2010)$fips, c("09110", "09140", "09160"))
})

test_that("zero weights and neighbors do not fill in missing counties", {
  x <- data.frame(fips_from = c("01001", "01001", "01003", "01003"),
                  fips_to   = c("01001", "01003", "01003", "01001"),
                  weight = c(1, 0, .99, .01), year_from = 2010, year_to = 2020)
  d <- data.frame(fips = c("01001", "01003"), n = c(NA, 1000))
  r <- harmonize_fips(d, "fips", 2010, 2020, weight_vars = "n", crosswalk = x)
  expect_equal(r$n, c(NA, 990))
  # A missing county does not spread to neighbors through a zero weight
  r <- harmonize_fips(d, "fips", 2010, 2020, weight_vars = "n", crosswalk = x[-4, ], na.rm = FALSE)
  expect_equal(r$n, c(NA, 1000))
})

test_that("input columns can have any name", {
  for (nm in c("weight", "same_code", "fips_to", "fips_from", "n", "total", "year_from")) {
    d <- setNames(df[c("fips", "n")], c("fips", nm))
    r <- harmonize_fips(d, "fips", 1990, 2020, weight_vars = nm, crosswalk = xw)
    expect_equal(r[[nm]], c(90, 250))
    d <- data.frame(fips = c("01001", "01001"), g = c("x", "y"), k = 1:2)
    names(d)[2] <- nm
    r <- harmonize_fips(d, "fips", 1990, 2020, weight_vars = "k", group_vars = nm, crosswalk = xw)
    expect_equal(sort(unique(r[[nm]])), c("x", "y"))
  }
  for (nm in c("weight", "fips_to", "fips_from")) {
    d <- setNames(df[c("fips", "n")], c(nm, "k"))
    r <- harmonize_fips(d, nm, 1990, 2020, weight_vars = "k", crosswalk = xw)
    expect_equal(r[[nm]], c("01001", "01003"))
  }
})

test_that("the crosswalk ending nearest the target year is used", {
  x <- rbind(transform(xw[c(1:4), ], year_to = 1990), xw[7:10, ])
  r <- harmonize_fips(df, "fips", 1985, 1990, weight_vars = "n", crosswalk = x)
  expect_equal(r$n, c(75, 265))
  expect_error(harmonize_fips(df, "fips", c(1980, 1990), 2020, weight_vars = "n", crosswalk = xw), "single year")
})

test_that("weights that do not sum to one are rescaled", {
  x <- transform(xw[7:10, ], weight = weight * 2)
  expect_warning(r <- harmonize_fips(df, "fips", 1990, 2020, weight_vars = "n", crosswalk = x), "rescaled")
  expect_equal(sum(r$n), 340)
})

test_that("data from the target year are not converted again", {
  d <- df[1:2, ]
  for (yr in c(2020, 2022)) {
    r <- harmonize_fips(d, "fips", yr, 2020, weight_vars = "n", crosswalk = xw)
    expect_equal(r$n, c(100, 200))
  }
  # A code that no longer exists at the target is still converted
  r <- harmonize_fips(df, "fips", 2020, 2020, weight_vars = "n", crosswalk = xw)
  expect_equal(r$n, c(100, 240))
})

test_that("missing codes, grouped data and other code formats work", {
  d <- rbind(df, data.frame(fips = NA, n = 5, name = "q"))
  expect_warning(r <- harmonize_fips(d, "fips", 1990, 2020, weight_vars = "n", crosswalk = xw), "not in the crosswalk")
  expect_equal(r$n[is.na(r$fips)], 5)
  r <- harmonize_fips(dplyr::group_by(df, n), "fips", 1990, 2020, weight_vars = "n", crosswalk = xw)
  expect_equal(r$n, c(90, 250))
  # GISJOIN and numeric crosswalk codes, with a missing county
  d <- data.frame(fips = c("01001", "01003", "01005"), n = c(NA, 200, 40))
  gis <- transform(xw, fips_to = paste0("G", substr(fips_to, 1, 2), "0", substr(fips_to, 3, 5), "0"))
  num <- transform(xw, fips_from = as.integer(fips_from), fips_to = as.integer(fips_to))
  for (x in list(gis, num)) {
    r <- harmonize_fips(d, "fips", 1990, 2020, weight_vars = "n", crosswalk = x)
    expect_equal(r$n, c(NA, 240))
  }
  expect_error(harmonize_fips(transform(df, .xw_to = 1), "fips", 1990, 2020, weight_vars = "n", crosswalk = xw), "reserved")
})

test_that("crosswalks can convert to an earlier year", {
  x <- transform(xw[1:4, ], year_from = 2010, year_to = 1990)
  r <- harmonize_fips(df, "fips", 2010, 1990, weight_vars = "n", crosswalk = x)
  expect_equal(r$n, c(75, 265))
})
