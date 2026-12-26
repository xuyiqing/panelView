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
