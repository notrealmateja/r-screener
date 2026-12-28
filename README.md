# EdgeScreener

![build](https://github.com/notrealmateja/r-screener/actions/workflows/daily-update.yml/badge.svg)
![license](https://img.shields.io/badge/license-MIT-blue)
![R](https://img.shields.io/badge/R-4.4-276DC3?logo=r)
![tests](https://img.shields.io/badge/tests-104%20assertions-brightgreen)

A quantitative equity screener that scores a 195-stock universe on risk-adjusted
alpha, refreshes itself every night without human involvement, and publishes the
result as a live dashboard.

**Live app:** https://notrealmateja-r-screener.share.connect.posit.cloud/

Every trading day at 21:30 UTC a GitHub Actions workflow pulls fresh market data,
recomputes the model, commits the results, and redeploys the app. No local machine
is involved at any point.

![EdgeScreener dashboard](docs/dashboard-overview.png)

---

## The short version

The interesting result here is a negative one, and it is the point rather than a
footnote.

The model ranks stocks by trailing risk-adjusted excess return — the
beta-adjusted residual, not raw excess over the index. It is validated
out-of-sample with a walk-forward test: score on a 126-day formation window,
measure realised residual alpha over the following 63 days, step forward 21 days
and repeat, 28 rebalances.

Figures below are from the book of **2026-12-04**, the first on which the
walk-forward measured the same quantity the live score ranks on. Until then all
three walk-forward paths dropped the two columns the beta adjustment needed, so
they scored raw excess while the page called the result risk-adjusted; the
numbers this table replaced (IC +0.003, t 0.09) were measurements of a metric
the screener does not use, and were also from a 63/21 configuration that no
longer exists.

| Metric | Value | |
|---|---:|---|
| Q1 annualised residual alpha | +16.03% | |
| Q5 annualised residual alpha | −3.80% | the control stops beating the index |
| Q1 − Q5 spread, annualised | +19.83% | |
| Mean rank IC | +0.0756 | |
| t-statistic, uncorrected | 3.08 | treats overlapping windows as independent |
| t-statistic, overlap-corrected | **2.21** | the figure the dashboard's verdict uses |
| Bucket ordering monotonic | no | a weaker result than the t alone suggests |

Read that narrowly. 28 rebalances at a 63-day hold overlap heavily — the
Newey-West variance ratio is 1.94, so the corrected t is the one that counts —
the bucket ordering is not monotonic, and unhedged against SPY the bottom
quintile still returns +2.78% a year. The dashboard states all of this beside
the result rather than quoting the spread alone.

Two follow-up tests. Of the five alpha components measured separately, two clear
\|t\| > 2 on the corrected statistic (`alpha_63d` at 2.88, the blend itself at
2.21) against a Bonferroni bar of 2.64 for six tests. And short-term reversal was
tested across four formation windows at a Bonferroni-adjusted \|t\| > 2.5: the
63-day window clears it at t 3.31 — but with a **positive** mean IC of +0.0856,
which is the momentum direction, so the hypothesis that section set out to test
is the one rejected.

---

## What it does

The model ranks stocks by *realized excess return versus SPY*, not by raw price
performance. A stock that returned 15% in a market that returned 14% scores worse
than one that returned 6% in a market that returned 2%.

Five surfaces sit on top of that:

| Tab | Purpose |
|---|---|
| **Overview** | Top 20 by composite score, top 15 small-cap growth ("Unicorns"), score distribution, sector heatmap |
| **Screener** | Full 195-name universe, filterable by sector, score band and minimum score |
| **Short / Squeeze** | Squeeze setup ranking from short interest, options positioning and volume |
| **Deep Dive** | Per-ticker price, MACD, RSI, Bollinger bands, valuation table, peer comps |
| **Macro** | Treasury curve, Fed funds, 10Y–2Y spread from FRED |
| **News & Events** | Market news with sentiment, earnings calendar, r/wallstreetbets and StockTwits trending |

---

## Architecture

```mermaid
flowchart LR
  subgraph sources [Data sources]
    Y[Yahoo Finance]
    AV[Alpha Vantage]
    FR[FRED]
    SOC[ApeWisdom / StockTwits]
    PG[Polygon.io]
  end

  Y --> M1[01_fundamentals<br/>price, market cap, P/E]
  AV --> M1
  Y --> M2[02_momentum<br/>technicals + alpha vs SPY]
  PG --> M2B[02b_polygon<br/>options enrichment]
  AV --> M3[03_data<br/>news, earnings, sentiment]
  FR --> M3
  SOC --> M3

  M1 --> M4[04_master_score<br/>composite scoring]
  M2 --> M4
  M2B --> M4
  M3 --> M4

  M4 --> CSV[(data/*.csv)]
  CSV --> SHINY[Shiny dashboard]

  CI[GitHub Actions<br/>nightly 21:30 UTC] -.orchestrates.-> M1
  CI -.deploys.-> SHINY
```

The pipeline is five R modules run in sequence. Each writes CSV to `data/`, which
is committed back to the repo and copied into `app/` before deploy — so the app is
a pure read of pre-computed state and stays fast regardless of API latency.

---

## Scoring methodology

**Composite score** (`R/04_master_score.R`):

```
final_score = alpha_score  × 0.61     # options feed inactive (default)
            + tech_filter  × 0.24
            + quality_gate × 0.15

final_score = alpha_score    × 0.55   # options feed carrying information
            + tech_filter    × 0.22
            + quality_gate   × 0.13
            + options_signal × 0.10
```

The options term is only included when it actually varies across the universe.
On a free Polygon key the options snapshot endpoint returns nothing, so every
stock falls back to an identical 50 — a constant that took 10% of the weight
while distinguishing nothing, compressing the score range by the same 10%. The
run detects this and redistributes that weight across the three components that
do carry signal; configuring a paid Polygon key reactivates the term with no
code change. Each run logs which weighting it used.

**Alpha score** is a percentile blend of five measures computed from the daily
excess-return series:

```
alpha_raw = annualised_alpha × 0.30    # Jensen's alpha, CAPM-adjusted
          + information_ratio × 0.25   # alpha per unit of tracking error
          + hit_rate          × 0.20   # % of days the stock beat SPY
          + alpha_63d         × 0.15   # compounded alpha over one quarter
          + streak            × 0.10   # consecutive positive-alpha days
```

**Confidence weighting.** A short return series produces a noisy alpha estimate,
so the raw score is shrunk toward a neutral 50 in proportion to how much history
backs it:

```
alpha_score = alpha_raw × w + 50 × (1 − w),   w = min(days_tracked / 63, 1)
```

63 trading days is one quarter — the point at which the information ratio becomes
statistically meaningful. Below that the model deliberately refuses to express
conviction, which is why a newly added ticker cannot immediately rank first.

`data/alpha_history.csv` is rebuilt from the full three-year price window on every
run rather than appended one row at a time. That makes the series self-healing —
a missed or failed run is backfilled automatically — and means a ticker added to
the universe is judged on the same evidence as one tracked since day one. It also
gives the backtest ~32 independent rebalances instead of the ~8 a one-year window
allowed, which is what makes its significance testing worth anything.

---

## Data sources

| Source | Provides | Cadence | Notes |
|---|---|---|---|
| Yahoo Finance | Prices, market cap, P/E, EPS | Every run, all 195 | Via `quantmod` / `tidyquant` |
| Alpha Vantage `OVERVIEW` | P/B, ROE, margins, revenue growth, analyst ratings, sector | 22 tickers/run | Free tier is 25 calls/day; universe rotates in ~9 days |
| Alpha Vantage `NEWS_SENTIMENT` | Market news + sentiment | Daily | |
| Alpha Vantage `EARNINGS_CALENDAR` | Earnings dates, EPS estimates | Cached 3 days | 3-month horizon; refetching daily wasted quota |
| FRED | Treasury curve, CPI, unemployment, Fed funds | Daily | Via `quantmod::getSymbols(src="FRED")` |
| ApeWisdom | r/wallstreetbets mention counts and rank deltas | Daily | No key required |
| StockTwits | Trending symbols, bull/bear message sentiment | Daily | No key required |
| Polygon.io | Options positioning, SEC financials | Daily | **See limitations** |

All credentials are stored as GitHub Secrets and read via `Sys.getenv()`. No key
appears in source.

---

## Reliability engineering

This runs unattended, so most of the work is in failure handling:

- **Ragged upstream data.** Yahoo intermittently returns price bars with interior
  `NA`s, which makes every `TTR` indicator abort. Incomplete bars are dropped per
  symbol and each indicator is individually guarded, so one bad symbol cannot halt
  a run. This single failure mode caused every pipeline failure in the project's
  history before it was fixed.
- **Never destroy good data.** A fetch that returns empty keeps the previous file
  rather than overwriting it with a 0-row CSV, so a transient API failure degrades
  a panel to stale instead of blank.
- **Schema-tolerant parsers.** The StockTwits and Alpha Vantage news payloads carry
  nested `data.frame` columns whose shape varies between calls. Both are parsed
  from atomic vectors with per-field guards rather than a bulk coercion.
- **Cold-start safety.** Losing `data/av_cache.csv` used to abort the pipeline;
  every Alpha Vantage-derived column is now materialised up front so a missing
  cache degrades to neutral scores.
- **Observability.** Every run writes a data-health table (row counts, file age,
  status) to the workflow summary, so an empty or stale source is visible without
  reading logs.
- **Deploy.** Retries three times, then fails the run loudly rather than reporting
  green while the live site goes stale.

---

## Known limitations

Stated plainly because they affect how the output should be read:

- **No options data on the free Polygon tier.** Options snapshots and SEC
  financials are paid-tier endpoints, so `put_call_ratio`, `options_sentiment` and
  `avg_iv` are empty. The scoring model detects the dead feed and drops the term
  rather than letting a constant dilute every score, but the signal itself is
  genuinely missing until a paid key is configured.
- **Sector coverage is partial.** Sector comes only from Alpha Vantage, which
  refreshes 22 tickers per run, so recently added names show `—` until rotation
  reaches them.
- **Short interest is a stub.** No free API provides reliable short-float data. The
  field exists and is explicitly `NA` rather than being filled with a proxy.
- **The walk-forward measured the wrong quantity until 2026-12-04.** Its three
  paths each built their frame with `select(date, symbol, daily_alpha)`, and
  `daily_alpha` is raw excess over SPY. The scorer tested whether it had been
  handed the returns needed to remove beta and silently scored raw excess when
  it had not — a test that could not fail, because no caller ever handed them
  over. So every published IC, quintile spread and significance verdict was a
  measurement of raw excess while the page described it as risk-adjusted. On the
  corrected basis the headline IC moves from +0.0488 to +0.0756 and the
  overlap-corrected t from 1.35 to 2.21.
- **Significance is marginal, not established.** The corrected t of 2.21 clears
  the conventional bar by a small margin on 28 heavily overlapping rebalances,
  and the bucket ordering is not monotonic. Two of six components clear |t| > 2
  but only one clears the Bonferroni bar for six tests. Treat this as a result
  worth pursuing, not a demonstration of skill.
- **The reversal hypothesis is rejected, in the momentum direction.** Short-term
  reversal was tested across 4 formation windows at a Bonferroni-adjusted
  |t| > 2.5. The 63-day window clears it at t 3.31, but its mean IC is positive
  (+0.0856) — winners continuing, not losers recovering. The windows overlap and
  read the same returns, so agreement across them is correlated by construction
  and is not independent confirmation.

---

## Running locally

```bash
Rscript -e 'install.packages(c("quantmod","tidyquant","dplyr","tidyr","readr","httr","jsonlite","glue","lubridate","TTR","shiny","DT","plotly","ggplot2","scales"))'
```

```bash
export AV_KEY=your_alpha_vantage_key
export POLY_KEY=your_polygon_key
Rscript -e 'SOURCED_BY_MASTER <- TRUE; for (f in list.files("R", pattern="[.]R$", full.names=TRUE)) source(f); fund <- run_module1(); run_module2(fund$symbol); run_module_polygon(fund$symbol); run_module3(fund$symbol); run_module4()'
```

Run that from the repository root. `Rscript R/05_run_all.R` runs the same five
modules in the same order, and works from any directory inside the checkout:
every pipeline path resolves against the repository root, never the working
directory.

```bash
Rscript -e 'shiny::runApp("app")'
```

Tests:

```bash
Rscript -e 'testthat::test_dir("tests/testthat")'
```

---

## Methodology & disclosures page

Every claim above is rendered in the app itself, driven by the pipeline's own
output rather than hardcoded — if a future run produces a significant result, the
page rewrites its own conclusion.

![Methodology and validation](docs/dashboard-methodology.png)

---

## Repository layout

```
R/                     pipeline modules, run in numeric order
  00_utils.R           shared helpers; repo_file() anchors paths to the repo root
  01_fundamentals.R    universe definition, Yahoo + Alpha Vantage merge
  02_momentum.R        technicals, alpha vs SPY, history rebuild
  02b_polygon.R        options / SEC enrichment (endpoint-probing)
  03_data.R            macro, news, earnings, social sentiment
  04_master_score.R    composite scoring, ratings, Unicorn screen
  05_run_all.R         all five modules once, from anywhere in the checkout
app/                   Shiny dashboard (app.R, global.R) + deployed data
data/                  pipeline output, committed each run
tests/testthat/        unit tests for scoring math and parsers
tools/                 local-only helpers (README screenshot capture)
docs/                  screenshots used by this README
.github/workflows/     nightly pipeline + deploy
```

---

## Disclaimer

**This is a personal portfolio and educational project. It is not investment advice.**

The operator is not a broker-dealer, not a registered investment adviser, and not
licensed to provide financial advice. Nothing in this repository or the deployed
dashboard constitutes investment, financial, legal or tax advice, nor a
recommendation, solicitation or offer to buy or sell any security. Using it
creates no advisory relationship.

Score bands — Very Strong, Strong, Neutral, Weak, Very Weak — are produced mechanically by ranking
a formula's output. They involve no human judgment about any company and are not
endorsements. As documented above, **this model shows no statistically significant
ability to predict forward returns.**

Backtested results are hypothetical. Simulated results do not represent actual
trading, are designed with the benefit of hindsight, and may under- or
over-compensate for market factors such as lack of liquidity. This backtest
charges no commissions, spread or slippage, assumes fills at closing prices, and
draws its universe from tickers listed today — so companies delisted or acquired
during the test window are absent. Each of those biases results upward. No
representation is made that any account will achieve similar results. **Past
performance is not a guarantee of future results.** Investing involves risk,
including possible loss of principal.

Data is sourced from free public APIs, may be delayed, incomplete or inaccurate,
and is provided "as is" without warranty of any kind. To the maximum extent
permitted by law, the operator accepts no liability for any loss arising from use
of or reliance on this project. Do your own research and consult a licensed
financial professional before making any investment decision.

Market data comes from Yahoo Finance, Alpha Vantage, Polygon.io, FRED, ApeWisdom
and StockTwits, each subject to its own terms of use. This project is not
affiliated with, endorsed by, or sponsored by any of them or any exchange. The
operator holds no position in, and receives no compensation from, any security
shown.
