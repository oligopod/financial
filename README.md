# financial

Can a merger raise prices and still reduce the buyer’s risk of default?
If two banks merge, how much of the change in loan and deposit rates comes
from sharing cash reserves?

`financial` extends [antitrust](https://oligopod.github.io/antitrust/) with
two models. In the debt model, owners set prices before they know how much
customers will buy. They keep the profits left after debt payments and have
limited liability if the firm defaults. The bank model separates the effect
of joint pricing from the savings banks can realize by pooling liquidity.

## Installation

Run this in a fresh R session with R 4.0 or later. Both guides work with
supplied inputs and require no Bayesian estimation.

```r
install.packages("financial", repos = c(
  oligopod = "https://oligopod.r-universe.dev",
  CRAN = "https://cloud.r-project.org"
))
```

## Simulate a merger with debt

Three firms each sell one product at 10 per unit with a 50% margin and
owe 0.5 in debt payments. Firm 1 buys product B and assumes both payments.
Marginal costs stay fixed.

```r
library(financial)
fit <- antitrust::calibrate_model(financial::model_spec("debt"),
  prices = c(10, 10, 10), shares = c(.3, .3, .4),
  margins = c(.5, .5, .5),
  productID = c("A", "B", "C"), ownerPre = c("1", "2", "3"),
  debtPre = c(.5, .5, .5), mktSize = 1, density = "beta"
)
debt <- antitrust::simulate(fit, ownerPost = c(C = "3", A = "1", B = "1"))
antitrust::checkEquilibrium(debt)
out <- financial_results(debt)
p <- out$prices
data.frame(product = p$product, priceChangePct = round(100 * (p$post / p$pre - 1), 2))
u <- out$uncertainty_delta
data.frame(firm = u$firm, defaultChangePP = round(100 * u$delta_default_prob, 2))
```

The buyer now earns a margin when customers switch from A to B. It raises
both prices by **5.43%**. It can also use profits from both products to
service the combined debt. In this example its default probability falls
by **1.17 percentage points**, from about 77.8% to 76.6%. Firm 2’s
change is missing because it no longer owes a separate payment.

[Reproduce the price and default calculations](vignettes/debt-default-merger.Rmd)

## Explore other scenarios

- **Atlantic City casinos.** How much does it matter whether debt payments
  change after the merger? Replacing fixed payments with observed payments
  adds 1.19 percentage points to the predicted slot price increase in the
  [reconstruction from rounded tables](https://oligopod.github.io/financial/reference/casinos.html).
  The [historical calibration](https://oligopod.github.io/financial/reference/casinoCalibration.html)
  uses different inputs.
- **Bank liquidity.** Compare independent banks, a merged bank with separate
  treasuries and a merged bank with shared reserves. The last two scenarios
  isolate the effect of pooling on loan rates, deposit rates and funding costs.

[Run the bank merger](vignettes/bank-liquidity-merger.Rmd)

## Check the results

Inspect the equilibrium checks before interpreting a price change. Name
ownership updates by product ID. For products sold in several markets,
identify both the product and the market. Count each debt payment once.

[Proofs and numerical checks](https://oligopod.github.io/ioverse/lean/Evidence.html#financial) · [Release notes](NEWS.md) · [Report a bug](https://github.com/oligopod/financial/issues/new?template=bug_report.yml)
