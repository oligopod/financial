\name{financial-models}
\alias{model_spec}
\alias{supportedModels}
\alias{financial_results}
\alias{calibrate_model}
\alias{specify_model}
\alias{checkEquilibrium}
\alias{checkEquilibrium,DebtFit-method}
\alias{checkEquilibrium,LogitDebt-method}
\alias{checkEquilibrium,BankFit-method}
\title{Choose a financial model and inspect a merger}
\description{Use the construction and equilibrium generics from antitrust with financial models.}
\usage{
supportedModels()
model_spec(family, demand = "logit", conduct = "bertrand")
financial_results(object)
\S4method{checkEquilibrium}{DebtFit}(object, level = c("basic", "full"), tolerance = 1e-6)
\S4method{checkEquilibrium}{LogitDebt}(object, level = c("basic", "full"), tolerance = 1e-6)
\S4method{checkEquilibrium}{BankFit}(object, level = c("basic", "full"), tolerance = 1e-6)
}
\arguments{
\item{family}{Either \code{"debt"} or \code{"bank"}.}
\item{demand}{For debt, \code{"logit"} or \code{"ces"}. Omit for banks.}
\item{conduct}{For debt, \code{"bertrand"}, \code{"cournot"}, \code{"moncom"},
\code{"auction2nd"} or \code{"bargaining"}. Omit for banks.}
\item{object}{A DebtFit or BankFit. Equilibrium checks also accept LogitDebt.}
\item{level}{Basic first-order checks. Full adds an unavailable row for curvature.}
\item{tolerance}{A positive finite absolute limit on each reported residual.}
}
\details{
Use \code{\link{synthetic_market}} to draw one or several debt games
on the same market. The bank model has no synthetic generator.

For CES and for Logit with any conduct other than Bertrand, see
\code{\link{debt-games}} for units, calibration, timing and examples.

For Logit Bertrand, pass the debt specification and named \code{\link{debt_fit}} inputs to
\code{antitrust::calibrate_model()}. Omitting ownerPost uses the original owners.

For known debt-model parameters, call
\code{antitrust::specify_model(financial::model_spec("debt"), ...)} with
these named inputs:
\itemize{
\item \code{parameters}: a list with \code{alpha} (one negative price slope
per market), \code{meanval} (one utility intercept per product-market row)
and \code{shareOutParm} (two positive Beta shapes, common across markets).
Use \code{c(1, 1)} for uniform outside shares at solved premerger prices.
The distribution of outside utility stays fixed when prices change.
Optionally include \code{referencePrices} in \code{parameters} for any
debt model to anchor the Beta law at positive benchmark prices supplied
in product row order. A previously solved proposal may instead supply
\code{logOutside}, the original log benchmark mass by market.
\item \code{prices}: positive starting prices at least as large as the
supplied nonnegative marginal costs \code{mcPre}. The solver computes
premerger prices, conditional shares and margins. Start with positive
survival probability for each firm. A failure at one starting point does
not rule out equilibrium.
\item \code{ownerPre}, optional \code{debtPre} (nonnegative payment
contributions, default zero), and optional \code{labels} identify the
rows. Count each payment once across products and markets.
\item \code{marketID} defaults to a single market. Supply \code{productID}
for multiple markets. Each product must have one row per market and a
common owner across markets in each scenario.
\item \code{mktSize}: positive market sizes (default one per market).
Name both \code{alpha} and \code{mktSize} by market ID, or supply each
in sorted character market ID order. Other vectors follow input row order
before sorting by owner, product and market.
\item Optional \code{control.equ} and \code{control.cub} lists control
price solving and integration as in \code{\link{logit.debt}}.
}
Use \code{simulate()} for ownership and payment changes.
Name ownership and payment vectors by unique product ID, or supply
\code{updates} keyed by product and market. For nonuniform unnamed changes after sorting, confirm fitted order
with \code{fitted_order = TRUE} in a direct simulation.
See \code{\link{DebtFit-lifecycle}} for the matching rules.
For demand and conduct conversions see \code{\link{model_transition}}.
For entry, exit and quality see \code{\link{debt-scenarios}}.
For expected sales and welfare see \code{\link{debt-outcomes}}.
Proposals with different product sets include a market column, absent
prices and zero absent units. For direct vector updates, \code{financial_results(fit)$prices} contains product labels
without market IDs. When labels repeat across markets, identify each row with
\code{cbind(marketID = fit@model@marketID, financial_results(fit)$prices)}.
For banks pass the bank specification and named \code{\link{bank_fit}} inputs
to \code{antitrust::specify_model()}, then simulate a buyer and target pair.
}
\value{
The registry is a data frame of capabilities. A specification is a list
of class financial_model_spec. Construction returns a DebtFit or BankFit.
Results contain debt prices and uncertainty_delta, plus expected quantities, or bank status, failures
and, when available, draw tables, summaries, merger pair and counts.
Equilibrium checks return a data frame with stage, check, product, value,
tolerance, status and message. Logit Bertrand residuals are price minus marginal cost
minus the implied markup, divided by price. Bank checks read the stored
maximum projected rate residual for each scenario and source row, without
re-solving. Failed draws produce fail rows. Unsimulated banks return unavailable.
}
\examples{
financial::supportedModels()
financial::model_spec("bank")
fit <- antitrust::specify_model(financial::model_spec("debt"),
    parameters = list(alpha = -1, meanval = c(0, 0), shareOutParm = c(1, 1)),
    prices = c(6, 6), mcPre = c(3, 3), ownerPre = c("A", "B"))
financial_results(fit)$prices
}
