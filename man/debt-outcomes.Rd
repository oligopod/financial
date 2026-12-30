\name{debt-outcomes}
\alias{debt-outcomes}
\alias{calcQuantities,DebtFit-method}
\alias{calcRevenues,DebtFit-method}
\alias{calcProducerSurplus,DebtFit-method}
\alias{calcPriceDelta,DebtFit-method}
\alias{hhi,DebtFit-method}
\alias{elast,DebtFit-method}
\alias{diversion,DebtFit-method}
\alias{CV,DebtFit-method}
\title{Expected sales, competition measures and welfare under debt}
\description{
Calculate outcomes over the original distribution of outside utility,
including states in which equity holders receive nothing.
}
\usage{
\S4method{calcQuantities}{DebtFit}(object, pre = TRUE, market = FALSE)
\S4method{calcRevenues}{DebtFit}(object, pre = TRUE, market = FALSE)
\S4method{calcProducerSurplus}{DebtFit}(object, pre = TRUE)
\S4method{calcPriceDelta}{DebtFit}(object, levels = FALSE, market = FALSE,
    party = FALSE, isMax = FALSE, index = c("paasche", "laspeyres"), ...)
\S4method{hhi}{DebtFit}(object, pre = TRUE, revenue = FALSE, insideonly = TRUE)
\S4method{elast}{DebtFit}(object, pre = TRUE, market = FALSE)
\S4method{diversion}{DebtFit}(object, pre = TRUE, revenue = FALSE)
\S4method{CV}{DebtFit}(object, ...)
}
\arguments{
\item{object}{A \code{\linkS4class{DebtFit}}.}
\item{pre}{Use the pre-change active rows. Set to false for post-change rows.}
\item{market}{Compute market aggregates instead of product values.}
\item{levels}{Use differences in currency instead of proportional changes.}
\item{party}{Limit the price index to products of owners receiving products.}
\item{isMax}{Must be false. Curvature checks are unavailable.}
\item{index}{Weight continuing products by post-change or pre-change units.}
\item{revenue}{Use revenue weights in HHI or value diverted sales at reported prices.}
\item{insideonly}{Normalize shares among active products. Set to false only
for Logit unit shares or CES expenditure shares.}
\item{...}{Reserved.}
}
\details{
Sales and revenues are unconditional expectations. Producer surplus is
expected operating profit before fixed debt, including per-win expenses
in cost. HHI sums squared firm percentage shares. Product price changes
are missing for absent goods. The aggregate price index uses continuing
products, whereas \code{compare()} reports a missing price index if its
basket contains a product absent from the other state.

Elasticities use the derivative of expected units with respect to price.
Logit uses additive shifts scaled by mean price, or by the bid in auctions.
CES shifts the whole state price schedule proportionally. In auctions this
measures demand at state payments, holding other schedules fixed. These are
demand derivatives, with no strategic reoptimization. Rows of \code{elast()}
are responding products. The aggregate is the quantity-weighted average of
row sums. Rows of \code{diversion()} are sources and the diagonal is minus one.

Positive \code{CV()} means buyers lose. Logit uses expected inclusive value.
Second-score Logit subtracts supplier rents from expected best scores.
CES uses the expected change in the unit expenditure index times the
original budget. With quantity commitments this uses state clearing prices.
For second-score CES it is a price-index comparison at conditional state
payments, with no claim of identifying auction buyer surplus.
When a CES auction becomes a monopoly, expected compensation is infinite
if the first Beta shape is at most \eqn{1/(2(\gamma-1))}.
}
\value{
Numeric vectors by product or market, or a matrix of elasticities or
diversion ratios. \code{CV()} returns a signed amount per market.
Use \code{CV()} directly for multiple markets. The shared comparison
collector accepts a scalar welfare change for a single market.
}
\examples{
f <- financial::synthetic_market("ces", "cournot", seed = 71)
x <- antitrust::simulate(f, antitrust::counterfactual(ownership = c("2" = "1")))
calcPriceDelta(x)
calcQuantities(x, pre = FALSE)
CV(x)
}
