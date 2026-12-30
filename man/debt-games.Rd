\name{debt-games}
\alias{debt-games}
\alias{DebtMarket-class}
\alias{calcPrices,DebtMarket-method}
\alias{calcShares,DebtMarket-method}
\alias{calcMC,DebtMarket-method}
\alias{calcMargins,DebtMarket-method}
\title{How debt affects prices, quantities and second-score payments}
\description{
Select demand and conduct with \code{financial::model_spec("debt", demand, conduct)}.
Both Logit and CES support Bertrand, Cournot, monopolistic competition,
second-score auctions and bargaining. The default Logit Bertrand model
retains its original \code{\link{logit.debt}} interface and share conventions.
This page describes the nine additional models.
}
\details{
Use \code{antitrust::specify_model()} with \code{parameters}, \code{prices}
(starting values), \code{mcPre} (unit production costs) and \code{ownerPre}.
For calibration, call \code{antitrust::calibrate_model()} with observed
\code{prices}, \code{shares}, \code{margins} and \code{ownerPre}. Both return
a \code{\linkS4class{DebtFit}}. Supply positive prices and one row per
product and market. Use stable \code{productID} and \code{marketID} keys.
\itemize{
\item Logit uses market size \code{mktSize} in potential units, a negative
\code{alpha} per market and an additive \code{meanval} per product row.
CES uses potential expenditure, \code{gamma} greater than one, positive
multiplicative quality weights \code{meanval} and positive effective costs.
Market sizes default to one. Name market vectors by market or use sorted
character market order. Product vectors in constructors follow input order.
\item The two positive shapes \code{shareOutParm} belong in \code{parameters}
for specification. Supply them directly for calibration, or use
\code{density = "uniform"}. The package does not infer this distribution
from the new models' margin equations. A draw U gives outside weight
\eqn{B_0 U/(1-U)}, with \eqn{B_0} the inside index at baseline prices
(effective costs for Logit bids). Repricing leaves this weight unchanged.
With \code{parameters$referencePrices}, the inside index instead uses
these fixed benchmark prices in all scenarios. This is the default in
\code{\link{synthetic_market}} primitives mode.
For random prices U need not be
the realized outside share.
\item Use inside shares summing to one in each market, in units for Logit
and expenditure for CES. Supply proportional margins relative to effective
costs for all games, including auctions. Use \code{NA} for missing observations
with at least one observed margin per market. Margins must be below one
and positive except under Cournot. The solver matches the mean of observed
margins in each market, inside shares and the conduct equations. Inspect
\code{fit@diagnostics$margin_residual} for product deviations. These moments
do not establish global identification or uniqueness.
\item \code{debtPre} and \code{debtPost} are nonnegative contributions to a
fixed payment. Enter a firm's payment once across all products and markets.
Debt defaults to zero. Use \code{simulate()} to change debt, ownership or
auction financing. Named vectors match unique product IDs. See
\code{\link{DebtFit-lifecycle}} for multi-market updates.
}
}
\section{Economic assumptions}{
Owners receive the positive part of operating profit less the fixed
payment. The outside option is common to all products within a market.
\describe{
\item{\code{bertrand}}{Prices are set before demand is realized.
For CES the optimal proportional margin is
\eqn{1/[\gamma-(\gamma-1)S_f R_f]}, where \eqn{S_f} is the firm's
conditional expenditure share. With participation T, \eqn{R_f} is the
ratio of the second to first moments of T over solvent states.}
\item{\code{moncom}}{An atomistic seller treats the demand index as fixed.
The Logit dollar markup is \eqn{-1/\alpha} and the CES proportional
margin is \eqn{1/\gamma}. Fixed debt can change risk while prices stay
unchanged. Price games require positive solvent probability.}
\item{\code{cournot}}{Firms commit quantities before demand is known.
Prices clear in each state. The solver equates expected marginal revenue
conditional on solvency to unit cost, including cross-product effects.
Reported prices are unconditional means. Logit clearing prices can be
negative in the lower tail. Committed production can incur losses even
with zero debt, so the reported probability measures an operating
shortfall in that case. No disposal or price floor is imposed.}
\item{\code{auction2nd}}{A continuum of second-score opportunities shares
one aggregate shock. A fixed obligation is payable regardless of winning.
It affects default risk while truthful cost bidding remains optimal.
\code{financingPre} and \code{financingPost} are separate nonnegative
per-unit expenses incurred only on winning. These enter effective cost,
reported by \code{calcMC()}. Both channels can operate together.
For owner share S in a state, the conditional Logit markup is
\eqn{\log(1-S)/(\alpha S)}. The CES proportional margin is
\eqn{1-(1-S)^{1/(\gamma-1)}}. Reported payments equal expected revenue
divided by expected units. This is a product auction. There is no separate
auction among lenders to determine the face value of a loan.}
\item{\code{bargaining}}{Supply buyer powers \code{bargpowerPre} in
\eqn{[0,1)} by product, defaulting to one half. Powers remain fixed.
Logit uses the Nash product of expected consumer surplus gains and
expected seller equity gains from agreement. Disagreement removes
the negotiated product and reallocates demand. CES follows the
\pkg{antitrust} convention of scaling the solvent Bertrand margin
by the seller's bargaining share. This is an imposed pricing rule.
It can differ from maximizing a Nash product with expected log-index
gains for the buyer.}
}
Bertrand, monopolistic competition and CES bargaining allow independent
shocks in multiple markets with common products, common ownership and
one pooled payment per owner. Cournot, auctions and Logit bargaining
currently require one market.
}
\section{Reading a solution}{
\code{financial_results()} reports prices, quantities and default risk.
\code{calcShares()} reports expected unit shares for Logit and, with
\code{revenue = TRUE}, expected expenditure shares for CES. In the
other units, or with \code{insideOnly = TRUE}, shares are normalized
among inside goods. \code{outSideOnly = TRUE} returns the sales-weighted
outside share over solvent states for posted or negotiated prices,
and the aggregate outside share for quantities or auctions.
Single-market default thresholds are in current outside shares for
posted and negotiated prices and in reference U for quantities and auctions.
\code{checkEquilibrium()} re-evaluates the stored conduct equations,
scaled by price. This checks stationarity or payment identities only.
A failed solve can reflect infeasible starting values.
}
\examples{
spec <- financial::model_spec("debt", "ces", "auction2nd")
fit <- antitrust::specify_model(spec,
    parameters = list(gamma = 4, meanval = c(1, 1.2), shareOutParm = c(2, 3)),
    prices = c(5, 5), mcPre = c(3, 3.2), ownerPre = c("A", "B"),
    productID = c("x", "y"), mktSize = 10, debtPre = c(.1, .2))
fixed <- antitrust::simulate(fit, debtPost = c(x = .2, y = .2))
funded <- antitrust::simulate(fit, financingPost = c(x = .1, y = 0))
financial_results(fixed)$uncertainty_delta
financial_results(funded)$prices
antitrust::checkEquilibrium(funded)
}
