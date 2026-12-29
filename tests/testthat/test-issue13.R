## Regression tests for https://github.com/xuyiqing/panelView/issues/13

data(panelView)

pv <- function(...) {
    pdf(NULL)
    on.exit(dev.off())
    utils::capture.output(p <- suppressWarnings(suppressMessages(panelview(...))))
    p
}
x_labels <- function(p) {
    as.character(ggplot2::ggplot_build(p)$layout$panel_params[[1]]$x$get_labels())
}
cells <- function(p, value) sum(p$data$res == value)

# --- selected units that all miss the same periods ---------------------

late_panel <- function(enter, start, TT) {
    set.seed(1)
    d <- expand.grid(time = 1:TT, id = 1:10)
    d <- d[!(d$id >= 6 & d$time < enter), ]
    d$D <- as.integer(d$id %in% 6:8 & d$time >= start)
    d$Y <- rnorm(nrow(d)) + d$D
    d
}

test_that("id / show.id subsets keep cells at their own dates", {
    for (case in list(c(4, 7, 10), c(6, 9, 12))) {
        d <- late_panel(case[1], case[2], case[3])
        for (gap in c(FALSE, TRUE)) for (how in c("id", "show.id")) {
            args <- list(data = d, formula = Y ~ D, index = c("id", "time"),
                         leave.gap = gap)
            args[[how]] <- 6:10
            p <- do.call(pv, args)
            expect_equal(x_labels(p), as.character(1:case[3]))
            expect_equal(sort(unique(p$data$period[p$data$res == "1"])), case[2]:case[3])
            expect_equal(sort(unique(p$data$period[p$data$res == "-200"])), 1:(case[1] - 1))
        }
    }
})

test_that("outcome plot of a subset draws Y at its own dates", {
    d <- late_panel(4, 7, 10)
    p <- pv(Y ~ D, data = d, index = c("id", "time"), id = 6:10, type = "outcome")
    co <- p$data[p$data$type == "co" & !is.na(p$data$outcome), ]
    want <- d[d$id %in% 9:10, ]
    expect_equal(co$outcome[order(co$id, co$time)], want$Y)
    expect_equal(sort(co$time), sort(want$time))
})

# --- bivariate: mean D over observed units ------------------------------

test_that("bivariate mean of D is over observed units", {
    set.seed(21)
    h <- turnout[-sample(nrow(turnout), 150), ]
    for (gap in c(FALSE, TRUE)) {
        p <- pv(turnout ~ policy_edr, data = h, index = c("abb", "year"),
                type = "bivariate", leave.gap = gap)
        expect_equal(p$data$treatment, as.numeric(tapply(h$policy_edr, h$year, mean)))
        expect_equal(p$data$outcome, as.numeric(tapply(h$turnout, h$year, mean)))
    }
})

test_that("bivariate runs when the mean of D is flat over observed units", {
    d <- expand.grid(time = 1:8, id = 1:6)
    d$D <- as.integer(d$id > 3)
    d$Y <- d$time + d$id
    d <- d[!(d$id == 5 & d$time < 3), ]
    p <- pv(Y ~ D, data = d, index = c("id", "time"), type = "bivariate", id = 5)
    expect_equal(p$data$time, 3:8)
    expect_equal(p$data$treatment, rep(1, 6))
})

# --- 1 ~ D ---------------------------------------------------------------

test_that("1 ~ D draws the same plot as D =", {
    a <- pv(1 ~ policy_edr, data = turnout, index = c("abb", "year"))
    b <- pv(D = "policy_edr", data = turnout, index = c("abb", "year"))
    expect_equal(cells(a, "1"), sum(turnout$policy_edr))
    expect_equal(a$data, b$data)
    expect_equal(cells(pv(1 ~ D, data = simdata, index = c("id", "time")), "1"),
                 sum(simdata$D))
})

test_that("1 ~ D + X shows missing values of all variables", {
    d <- simdata
    d$X1 <- d$Y
    d$D[3:5] <- NA
    d$X1[40:44] <- NA
    p <- pv(1 ~ D + X1, data = d, index = c("id", "time"), type = "missing")
    expect_equal(cells(p, "-200"), 8)
})

test_that("1 ~ 1 still runs", {
    expect_equal(cells(pv(1 ~ 1, data = simdata, index = c("id", "time")), "-1"),
                 nrow(simdata))
})

test_that("1 ~ X shows missing values of X instead of stopping", {
    d <- simdata
    d$X1 <- d$Y
    d$X1[40:44] <- NA
    ix <- c("id", "time")
    expect_equal(cells(pv(1 ~ X1, data = d, index = ix, type = "missing"), "-200"), 5)
    expect_equal(cells(pv(1 ~ X1, data = d, index = ix, ignore.treat = TRUE), "-200"), 5)
    expect_equal(cells(pv(1 ~ X1 + D, data = d, index = ix, ignore.treat = TRUE), "-200"), 5)
})

# --- xlim ------------------------------------------------------------------

test_that("xlim works for treat and missing plots", {
    for (ty in c("treat", "missing")) {
        full <- pv(turnout ~ policy_edr, data = turnout, index = c("abb", "year"), type = ty)
        p <- pv(turnout ~ policy_edr, data = turnout, index = c("abb", "year"),
                type = ty, xlim = c(1960, 2000))
        years <- sort(unique(turnout$year))
        keep <- which(years >= 1960 & years <= 2000)
        expect_equal(x_labels(p), as.character(years[keep]))
        want <- full$data[full$data$period %in% keep, ]
        expect_equal(p$data$units, want$units)
        expect_equal(p$data$period, match(want$period, keep))
        expect_equal(as.character(p$data$res), as.character(want$res))
    }
})

test_that("xlim: one period, by.timing, and an empty window", {
    ix <- c("id", "time")
    p <- pv(Y ~ D, data = simdata, index = ix, xlim = c(12, 12), by.timing = TRUE)
    expect_equal(nrow(p$data), length(unique(simdata$id)))
    expect_equal(cells(p, "1"), sum(simdata$D[simdata$time == 12]))
    expect_error(pv(Y ~ D, data = simdata, index = ix, xlim = c(500, 600)), "xlim")
})

# --- factor time -----------------------------------------------------------

test_that("factor time gives the same plot as numeric time", {
    set.seed(11)
    u <- simdata[-sample(nrow(simdata), 60), ]
    for (d in list(simdata, u)) {
        d$f <- factor(d$time)
        d$f2 <- factor(d$time, levels = c(0, sort(unique(d$time)), 9999))
        for (ty in c("treat", "missing", "outcome", "bivariate")) for (v in c("f", "f2")) {
            a <- pv(Y ~ D, data = d, index = c("id", "time"), type = ty)
            b <- pv(Y ~ D, data = d, index = c("id", v), type = ty)
            expect_equal(b$data, a$data)
            expect_equal(x_labels(b), x_labels(a))
        }
    }
})

test_that("factor time with text levels follows the level order", {
    d <- expand.grid(time = 1:6, id = 1:8)
    set.seed(3)
    d$D <- as.integer(d$id > 4 & d$time > 3 + d$id %% 2)
    d$Y <- rnorm(nrow(d))
    d$m <- factor(month.abb[d$time], levels = month.abb) # Jul to Dec are unused
    h <- d[-c(3, 20, 33), ]
    for (x in list(d, h)) for (ty in c("treat", "missing", "outcome", "bivariate")) {
        a <- pv(Y ~ D, data = x, index = c("id", "time"), type = ty)
        b <- pv(Y ~ D, data = x, index = c("id", "m"), type = ty)
        expect_equal(b$data, a$data)
        expect_equal(x_labels(b), month.abb[1:6])
    }
    a <- pv(Y ~ D, data = h, index = c("id", "time"), type = "outcome", by.cohort = TRUE)
    b <- pv(Y ~ D, data = h, index = c("id", "m"), type = "outcome", by.cohort = TRUE)
    expect_equal(b$data, a$data)
    p <- pv(Y ~ D, data = d, index = c("id", "m"), xlim = c(2, 4))
    expect_equal(x_labels(p), month.abb[2:4])
})

# --- help page ---------------------------------------------------------------

test_that("the documented treat.type cutoff and axis.lab values hold", {
    mk <- function(k) {
        d <- expand.grid(time = 1:10, id = 1:30)
        d$D <- (d$id + d$time) %% k
        d$Y <- d$id + d$time
        d
    }
    is_cont <- function(k, ...) {
        pdf(NULL)
        on.exit(dev.off())
        out <- utils::capture.output(suppressMessages(
            panelview(Y ~ D, data = mk(k), index = c("id", "time"), ...)))
        any(grepl("Continuous treatment", out))
    }
    expect_false(is_cont(5))
    expect_true(is_cont(6))
    expect_false(is_cont(4, treat.type = "discrete"))
    expect_true(is_cont(5, treat.type = "discrete"))
    expect_no_error(pv(Y ~ D, data = simdata, index = c("id", "time"), axis.lab = "off"))
})

test_that("the help page states the coded treat.type cutoff and axis.lab values", {
    rd <- tools::Rd_db("panelView")[["panelView.Rd"]]
    txt <- gsub("\\s+", " ", paste(utils::capture.output(tools::Rd2txt(rd)), collapse = " "))
    expect_match(txt, "bigger than 5", fixed = TRUE)
    expect_no_match(txt, "none\\W*: no labels")
    expect_match(txt, "off\\W*: no labels")
})

# --- bivariate: more than 500 units --------------------------------------

big_panel <- function(n) {
    set.seed(1)
    d <- expand.grid(time = 1:10, id = 1:n)
    d$D <- as.integer(d$id <= n * 0.1 & d$time > 5)
    d$Y <- rnorm(nrow(d)) + d$D
    d
}

test_that("bivariate does not collapse treatment histories with more than 500 units", {
    d <- big_panel(600)
    for (ty in c("bivariate", "bivar")) {
        p <- pv(Y ~ D, data = d, index = c("id", "time"), type = ty)
        expect_equal(p$data$treatment[1:5], rep(0, 5))
        ## the tolerance allows for a random sample of 500 units
        expect_true(all(abs(p$data$treatment[6:10] - 0.1) < 0.03))
    }
    set.seed(1)
    h <- d[-sample(nrow(d), 300), ]
    p <- pv(Y ~ D, data = h, index = c("id", "time"), type = "bivariate")
    expect_true(all(abs(p$data$treatment[6:10] - 0.1) < 0.03))
})

test_that("type = \"raw\" runs with more than 500 units, as \"outcome\" does", {
    d <- big_panel(600)
    a <- pv(Y ~ D, data = d, index = c("id", "time"), type = "outcome")
    b <- pv(Y ~ D, data = d, index = c("id", "time"), type = "raw")
    expect_equal(b$data, a$data)
})

test_that("bivariate means use all units by default", {
    d <- big_panel(600)
    set.seed(1)
    h <- d[-sample(nrow(d), 300), ]
    for (x in list(d, h)) {
        p <- pv(Y ~ D, data = x, index = c("id", "time"), type = "bivariate")
        expect_equal(p$data$treatment, as.numeric(tapply(x$D, x$time, mean)))
        expect_equal(p$data$outcome, as.numeric(tapply(x$Y, x$time, mean)))
    }
    p <- pv(Y ~ D, data = d, index = c("id", "time"), type = "bivariate",
            collapse.history = FALSE)
    expect_equal(p$data$treatment, as.numeric(tapply(d$D, d$time, mean)))
    pdf(NULL)
    expect_message(panelview(Y ~ D, data = d, index = c("id", "time"),
                             type = "bivariate", display.all = FALSE),
                   "randomly select 500 units")
    dev.off()
})

test_that("bivariate ignores collapse.history = TRUE with a warning", {
    for (n in c(100, 600)) {
        d <- big_panel(n)
        a <- pv(Y ~ D, data = d, index = c("id", "time"), type = "bivariate")
        b <- pv(Y ~ D, data = d, index = c("id", "time"), type = "bivariate",
                collapse.history = TRUE)
        expect_equal(b$data, a$data)
        pdf(NULL)
        expect_warning(panelview(Y ~ D, data = d, index = c("id", "time"),
                                 type = "bivariate", collapse.history = TRUE),
                       "collapse.history")
        dev.off()
    }
})

# --- missing values: more than 500 units ---------------------------------

test_that("plots of missing values run with more than 500 units", {
    d <- big_panel(600)
    set.seed(1)
    h <- d[-sample(nrow(d), 300), ]
    y <- d
    y$Y[sample(nrow(y), 300)] <- NA
    ix <- c("id", "time")
    for (x in list(d, h, y)) for (gap in c(FALSE, TRUE)) {
        full <- 6000 - sum(!is.na(x$Y))
        for (args in list(list(Y ~ D, type = "missing"), list(Y ~ D, type = "miss"),
                          list(Y ~ 1), list(Y ~ D, ignore.treat = TRUE))) {
            args <- c(list(x), args, list(index = ix, leave.gap = gap))
            p <- do.call(pv, args)
            expect_equal(nrow(p$data), 5000)
            q <- do.call(pv, c(args, display.all = TRUE))
            expect_equal(nrow(q$data), 6000)
            expect_equal(cells(q, -200), full)
        }
    }
})

test_that("plots of missing values ignore collapse.history = TRUE with a warning", {
    for (n in c(100, 600)) {
        d <- big_panel(n)[-(1:3), ]
        ix <- c("id", "time")
        a <- pv(Y ~ D, data = d, index = ix, type = "missing")
        b <- pv(Y ~ D, data = d, index = ix, type = "missing", collapse.history = TRUE)
        expect_equal(b$data, a$data)
        pdf(NULL)
        expect_warning(panelview(Y ~ D, data = d, index = ix, type = "missing",
                                 collapse.history = TRUE), "collapse.history")
        expect_no_warning(panelview(Y ~ D, data = d, index = ix, type = "missing"))
        dev.off()
    }
})
