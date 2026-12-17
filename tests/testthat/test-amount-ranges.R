# Ranges, approximate amounts and open ranges (17 December 2026).

amt <- function(x) bd_amount(x, details = TRUE, warn = FALSE)

test_that("ranges give the midpoint and keep both ends", {
  x <- c("15-20k", "15000 to 20000", "15 theke 20 hajar", "15 theke 20 hajar porjonto",
         "15 hajar theke 20 hajar er moddhe", "between 10k and 12k", "10k and 12k er moddhe",
         "15k upto 20k", "15k~20k", "15 or 20 hajar", "15 ba 20 hajar", "15-20k per month")
  d <- amt(x)
  expect_identical(d$type, rep("range", length(x)))
  expect_equal(d$amount, c(rep(17500, 5), 11000, 11000, rep(17500, 5)))
  expect_equal(d$low, c(rep(15000, 5), 10000, 10000, rep(15000, 5)))
  expect_equal(d$high, c(rep(20000, 5), 12000, 12000, rep(20000, 5)))
  expect_true(all(grepl("midpoint", d$note)))
  expect_false(any(d$approximate))
  # plain result is the same as the amount column
  expect_identical(bd_amount(x, warn = FALSE), d$amount)
})

test_that("centre plus or minus a margin", {
  d <- amt(c("15k +/- 2k", "15000 plus minus 2000", "15k +- 2", "15k \u00b1 2k"))
  expect_equal(d$low, rep(13000, 4))
  expect_equal(d$high, rep(17000, 4))
  expect_equal(d$amount, rep(15000, 4))
  expect_identical(d$type, rep("range", 4))
})

test_that("approximate amounts in English and Banglish keep the amount written", {
  x <- c("about 15k", "around 15k", "15k more or less", "15k or so", "15k-ish", "15000ish",
         "~15k", "approx. 30000", "(approx) 30000", "roughly 15k", "nearly 15k", "close to 15k",
         "15k give or take", "est. 15000", "prai 15k", "praay 15k", "15k er moto", "15 hajar moto",
         "15k kom beshi", "15k kom-besi", "kombeshi 15 hajar", "anumanik 15000", "andaje 15 hajar",
         "motamuti 15k", "15k er kachakachi", "15k +/-")
  d <- amt(x)
  expect_identical(d$type, rep("approximate", length(x)))
  expect_true(all(d$approximate))
  expect_equal(d$amount, c(rep(15000, 7), 30000, 30000, rep(15000, 17)))
  expect_equal(amt("about 15-20k")$amount, 17500)
  expect_true(amt("about 15-20k")$approximate)
})

test_that("open ranges have no amount but keep the bound", {
  least <- c("25k+", "25k plus", "more than 25k", "above 25000", "at least 25k", "25 hajarer beshi",
             "25000-er beshi", "25 hajar theke beshi", "kompokkhe 25 hajar", "25 hajar er kom na",
             ">= 25000", "25k or more", "minimum 25000")
  most <- c("upto 25000", "up to 25k", "under 25k", "below 25000", "max 25k", "25 hajar er kom",
            "25 hajar porjonto", "<25000", "25k beshi na", "25000 or less", "within 25k")
  d1 <- amt(least)
  d2 <- amt(most)
  expect_identical(d1$type, rep("at least", length(least)))
  expect_identical(d2$type, rep("at most", length(most)))
  expect_true(all(is.na(c(d1$amount, d2$amount, d1$high, d2$low))))
  expect_equal(d1$low, rep(25000, length(least)))
  expect_equal(d2$high, rep(25000, length(most)))
  # words of both kinds, or open-range words on a range, are refused
  expect_true(is.na(amt("at least 15-20k")$type))
})

test_that("Bangla script markers, also with the precomposed ya", {
  u <- function(...) intToUtf8(c(...))
  hajar <- u(0x09B9, 0x09BE, 0x099C, 0x09BE, 0x09B0)
  x <- c(paste(u(0x09AA, 0x09CD, 0x09B0, 0x09BE, 0x09DF), u(0x09E8), u(0x09B2, 0x09BE, 0x0996)),
         paste(u(0x09AA, 0x09CD, 0x09B0, 0x09BE, 0x09AF, 0x09BC), u(0x09E8), u(0x09B2, 0x09BE, 0x0996)),
         paste(u(0x09E7, 0x09EB), paste0(hajar, u(0x09C7, 0x09B0)), u(0x09AE, 0x09A4, 0x09CB)),
         paste(u(0x09E8, 0x09E6), hajar, u(0x099F, 0x09BE, 0x0995, 0x09BE, 0x09B0), u(0x09AC, 0x09C7, 0x09B6, 0x09BF)),
         paste(u(0x09E7, 0x09EB), u(0x09A5, 0x09C7, 0x0995, 0x09C7), u(0x09E8, 0x09E6), hajar,
               u(0x09AA, 0x09B0, 0x09CD, 0x09AF, 0x09A8, 0x09CD, 0x09A4)),
         paste(u(0x09E8, 0x09E6, 0x09E6, 0x09E6, 0x09E6), u(0x0995, 0x09AE), u(0x09AC, 0x09C7, 0x09B6, 0x09C0)),
         paste(u(0x09E7, 0x09E6), paste0(hajar, u(0x09C7, 0x09B0)), u(0x0995, 0x09AE)))
  d <- amt(x)
  expect_identical(d$type, c("approximate", "approximate", "approximate", "at least", "range",
                             "approximate", "at most"))
  expect_equal(d$amount, c(2e5, 2e5, 15000, NA, 17500, 20000, NA))
})

test_that("Banglish spellings of the units", {
  expect_identical(bd_amount(c("1.5 laakh", "20 hajaar", "5 lokkho", "2 hazaar")),
                   c(150000, 20000, 5e5, 2000))
})

test_that("bd_amount() counts ranges, approximate amounts and open ranges in a message", {
  expect_message(bd_amount(c("15-20k", "about 5 lakh", "25k+", "500")),
                 "1 range \\(midpoint returned\\), 1 approximate amount, 1 open range")
  expect_silent(bd_amount(c("15-20k", "about 5 lakh"), warn = FALSE))
  expect_silent(bd_amount(c("Tk 500", "1.5 lakh")))
})

test_that("exact amounts are unchanged", {
  x <- c("Tk 1,25,000", "BDT 3.2 crore", "1 crore 25 lakh", "-Tk 500", "BDT-500", "500/-")
  expect_identical(amt(x)$type, rep("exact", 6))
  expect_identical(bd_amount(x), c(125000, 3.2e7, 1.25e7, -500, 500, 500))
})
