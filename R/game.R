say <- function(...) cat(paste0(...), "\n", sep = "")

.onAttach <- function(libname, pkgname) {
  packageStartupMessage(
    "\nTo get your Christmas gift, you have to answer two questions about ocean pH.\n",
    "(Lower pH means more acidic water.)\n\n",
    "The data are in a data frame called  ocean . It has one pH reading per year\n",
    "from 1996 to 2025 (historical), plus 12 samples from 2026 (this year).\n\n",
    "  1. Make a plot of pH over the years.\n",
    "     Question: in which year did pH suddenly crash?\n\n",
    "  2. Run a t-test comparing this year's pH with the historical pH.\n",
    "     Question: is the ocean more acidic this year than in the past?\n",
    "     Write down the p-value.\n\n",
    "Then enter your answers to open your gift:\n\n",
    "  open_gift(year = ____, p = ____)\n")
}

open_gift <- function(year, p) {
  bad_year <- if (missing(year)) "I need the year of the crash." else check_year(year)
  bad_p <- if (missing(p)) "I need the p-value from your t-test." else check_p(p)
  if (!is.null(bad_year) || !is.null(bad_p)) {
    say("Not yet. Something smells fishy.\n")
    if (is.null(bad_year)) say("Year:     correct!")
    else say("Year:     ", bad_year, "\n          Hint:  plot(pH ~ year, data = ocean)")
    if (is.null(bad_p)) say("p-value:  correct!")
    else say("p-value:  ", bad_p, "\n          Hint:  t.test(pH ~ period, data = ocean)")
    return(invisible(FALSE))
  }
  msg <- gift_message()
  say("Correct! This year's water is more acidic than the historical average,")
  say("and the difference is statistically fish-nificant.\n")
  draw_quietly(celebrate(msg))
  say("MERRY CHRISTMAS!\n", paste(strwrap(msg, 60), collapse = "\n"))
  invisible(TRUE)
}

as_number <- function(x) {
  if (is.data.frame(x) || is.list(x)) return(NA_real_)
  if (length(x) != 1L) return(NA_real_)
  suppressWarnings(as.numeric(as.character(x)))
}

check_year <- function(x) {
  x <- as_number(x)
  if (is.na(x)) return("I need a single year, like 2001.")
  if (x == ocean$year[which.min(ocean$pH)]) return(NULL)
  "Not that one. Look for the point way below the others."
}

check_p <- function(x) {
  now <- ocean$pH[ocean$period == "this year"]
  old <- ocean$pH[ocean$period == "historical"]
  tests <- list(stats::t.test(now, old),
                stats::t.test(now, old, var.equal = TRUE),
                stats::t.test(now, mu = mean(old)))
  ps <- vapply(tests, function(t) t$p.value, 0)
  ts <- vapply(tests, function(t) unname(t$statistic), 0)
  if (inherits(x, "htest")) x <- x$p.value   # the whole test is fine too
  x <- as_number(x)
  if (is.na(x)) return("I need a single number.")
  if (any(abs(x - ps) < 5.1e-4)) return(NULL)
  if (any(abs(abs(x) - abs(ts)) < 0.06)) return("That's the t value. The p-value is right next to it.")
  if (x < 0 || x > 1) return("A p-value is always between 0 and 1.")
  "That isn't the p-value for this year vs historical."
}

gift_message <- function() {
  x <- "370050061c0e0d0e4f090a051d44131d15161501104f4f0400081b44290e030a1e4f100b060345030a07110a0445000e1710181f1714554421263f2925222d2d2a232635212726"
  b <- strtoi(substring(x, seq(1, nchar(x), 2), seq(2, nchar(x), 2)), 16L)
  k <- rep_len(utf8ToInt("copepod"), length(b))
  out <- rawToChar(as.raw(bitwXor(b, k)))
  Encoding(out) <- "UTF-8"
  out
}
