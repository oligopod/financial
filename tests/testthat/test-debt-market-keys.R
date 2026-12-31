# With equal profits from the two markets and debt equal to one market's
# profit, the firm survives when U1 + U2 < 1. Integrating (1 - U)^2 and
# (1 - U) over that triangle gives a sales-weighted inside share of 3/4.
debt_market_key_case <- function() {
    s <- c(.18, .32, .5)
    alpha <- c(first = -1, second = -.4)
    size <- c(first = 5, second = 2)
    markup <- c(outer(-1 / alpha, 1 / (1 - .75 * s)))
    cost <- 4 + seq_along(markup) / 2
    price <- cost + markup
    rows <- data.frame(
        productID = rep(letters[1:3], each = 2),
        marketID = rep(names(alpha), 3),
        prices = price, shares = rep(s, each = 2), margins = markup / price,
        ownerPre = rep(LETTERS[1:3], each = 2),
        ownerPost = rep(c("A", "A", "C"), each = 2),
        debtPre = as.numeric(size) * rep(s, each = 2) * markup / 2
    )
    list(rows = rows, size = size, alpha = alpha, cost = cost)
}

fit_debt_market_keys <- function(rows, size = c(5, 2), ...) {
    do.call(debt_fit, c(as.list(rows), list(mktSize = size, density = "uniform"), list(...)))
}

test_that("calibrated debt sizes follow their market IDs through a relabel and shuffle", {
    case <- debt_market_key_case()
    for (partial in c(FALSE, TRUE)) {
        rows <- case$rows
        if (partial) rows$margins[c(2, 3)] <- NA_real_
        baseline <- fit_debt_market_keys(rows)
        expect_equal(baseline@parameters$alpha, unname(case$alpha), tolerance = 1e-5)
        expect_equal(unname(baseline@model@mcPre), case$cost, tolerance = 1e-5)
        expect_equal(unname(baseline@model@pricePre), rows$prices, tolerance = 1e-7)

        renamed <- c(first = "z", second = "a")
        shuffled <- rows[c(6, 3, 4, 1, 2, 5), ]
        shuffled$marketID <- unname(renamed[shuffled$marketID])
        for (size_order in list(1:2, 2:1)) {
            sizes <- setNames(case$size, renamed)[size_order]
            fit <- fit_debt_market_keys(shuffled, sizes)
            model <- fit@model
            markets <- unique(model@marketID)
            idx <- match(paste(rows$productID, renamed[rows$marketID]),
                paste(model@productID, model@marketID))
            expect_equal(unname(fit@parameters$alpha[match(renamed, markets)]),
                unname(case$alpha), tolerance = 1e-5)
            expect_equal(model@mktSize, unname(sizes[markets]))
            expect_equal(unname(model@mcPre[idx]), case$cost, tolerance = 1e-5)
            expect_equal(unname(model@pricePost[idx]), unname(baseline@model@pricePost), tolerance = 1e-7)
        }
    }
})

test_that("unnamed debt inputs follow the market ID's native sort order", {
    case <- debt_market_key_case()
    for (market in list(c(first = 2, second = 10),
                        factor(c("z", "a"), levels = c("unused", "z", "a")))) {
        rows <- case$rows[c(2, 5, 6, 1, 4, 3), ]
        rows$marketID <- market[match(rows$marketID, c("first", "second"))]
        fit <- fit_debt_market_keys(rows, focal = 2)
        expect_identical(unique(fit@model@marketID), as.character(market))
        expect_identical(fit@model@mktSize, unname(case$size))
        expect_equal(fit@parameters$alpha, unname(case$alpha), tolerance = 1e-5)
        expected_start <- with(case$rows, tapply(-1 / (margins * prices * (1 - shares)),
            marketID, mean))
        expect_equal(fit@model@parmsStart, c(as.numeric(expected_start), 4, 4))
        expect_equal(fit@model@focal, 2)
    }
})

test_that("debt calibration rejects invalid grid keys before solving", {
    rows <- debt_market_key_case()$rows
    for (partial in c(FALSE, TRUE)) {
        if (partial) rows$margins[c(2, 3)] <- NA_real_
        expect_error(fit_debt_market_keys(rows[-1, ]), "complete product by market grid")
        expect_error(fit_debt_market_keys(rows[c(1, 1, 3:6), ]), "pair exactly once")
        expect_error(fit_debt_market_keys(transform(rows,
            productID = replace(productID, 2, "other"))), "pair exactly once")
        expect_error(fit_debt_market_keys(transform(rows,
            ownerPre = replace(ownerPre, 2, "D"))), "same ownerPre")
        expect_error(fit_debt_market_keys(transform(rows,
            ownerPost = replace(ownerPost, 2, "D"))), "same ownerPost")
        expect_error(fit_debt_market_keys(transform(rows,
            productID = replace(productID, 2, NA_character_))), "nonblank productID")
        expect_error(fit_debt_market_keys(transform(rows,
            marketID = replace(marketID, 2, " "))), "nonblank marketID")
    }
})

test_that("a calibrated debt scenario requires one post-merger owner per product", {
    rows <- debt_market_key_case()$rows
    fit <- fit_debt_market_keys(rows)
    updates <- rows[c("productID", "marketID", "ownerPost")]
    updates$ownerPost[2] <- "C"
    expect_error(antitrust::simulate(fit, ownerPost = updates$ownerPost), "same ownerPost")
    expect_error(antitrust::simulate(fit, updates = updates[6:1, ]), "same ownerPost")
})

test_that("named market sizes provide one finite positive size per fitted market", {
    rows <- debt_market_key_case()$rows
    for (keys in list(c("first", "first"), c("first", "unknown"),
                      c("first", ""), c("first", NA_character_))) {
        expect_error(fit_debt_market_keys(rows, setNames(c(5, 2), keys)), "mktSize.*marketID")
    }
    expect_error(fit_debt_market_keys(rows, c(first = 5)), "mktSize")
    expect_error(fit_debt_market_keys(rows, c(first = 5, second = Inf)), "finite")
    expect_error(fit_debt_market_keys(rows, c(first = 5, second = 0)), "positive")
    expect_error(fit_debt_market_keys(rows, focal = 3), "focal must identify a market")
    expect_error(fit_debt_market_keys(rows, focal = 1.5), "focal must identify a market")
})

test_that("distinct numeric keys cannot collapse in the stored character IDs", {
    rows <- debt_market_key_case()$rows
    aliases <- c(1, 1 + .Machine$double.eps)
    expect_error(fit_debt_market_keys(transform(rows,
        productID = rep(c(aliases, 3), each = 2))), "productID.*character")
    expect_error(fit_debt_market_keys(transform(rows,
        marketID = rep(aliases, 3))), "marketID.*character")
})

test_that("dotted owner and market labels keep implicit product IDs distinct", {
    rows <- debt_market_key_case()$rows
    rows$productID <- NULL
    rows$ownerPre <- rep(c("A", "A.1", "C"), each = 2)
    rows$marketID <- rep(c("1.2", "2"), 3)
    original <- fit_debt_market_keys(rows)
    expect_equal(length(unique(original@model@productID)), 3L)
    expect_equal(unname(original@model@pricePre), rows$prices, tolerance = 1e-7)
})
