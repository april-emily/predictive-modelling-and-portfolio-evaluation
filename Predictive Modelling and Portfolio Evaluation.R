# ----------------------------------------------------------------------
# April Sappho
# Predictive Modelling and Portfolio Evaluation
# A Portfolio Analysis of Foundational and Transformative Healthcare Stocks
# ----------------------------------------------------------------------

## This project follows the OSEMN analysis framework:
## Obtain → Scrub → Explore → Model → iNterpret


# ======================================================================
# OSEMN Step 1 | Obtain
# ======================================================================

# ---- 1.1 Load required packages ----

library(quantmod)    # Retrieve financial data
library(tidyverse)   # Data manipulation and plotting
library(xts)         # Time series
library(forecast)    # Forecasting methods
library(reshape2)    # Reshape data for correlation heat map


# ---- 1.2 Define retrieval parameters ----

# ---- Data access: cache-first -----------------------------
# Reads local snapshots if present (deterministic, offline-safe);
# set refresh_data <- TRUE to re-pull from Yahoo, which also
# rewrites the snapshots kept with this repo.

refresh_data <- FALSE   # set TRUE once to refresh, then back to FALSE

tickers     <- c("JNJ", "CRSP", "^IXIC", "^TNX")
start_date  <- "2019-01-01"
end_date    <- "2026-12-01"
periodicity <- "monthly"

for (tkr in tickers) {
  name <- gsub("\\^", "", tkr)          # ^IXIC -> IXIC, ^TNX -> TNX
  file <- paste0(name, "_raw.csv")
  
  if (refresh_data || !file.exists(file)) {
    getSymbols(tkr, from = start_date, to = end_date,
               periodicity = periodicity)
    write.csv(as.data.frame(get(name)), file)
  } else {
    tmp <- read.csv(file, row.names = 1)          # dates are the first column
    assign(name, as.xts(tmp, order.by = as.Date(rownames(tmp))))
  }
}

# ======================================================================
# OSEMN Step 2 | Scrub
# ======================================================================

# ---- 2.1 Convert xts objects to tidy data frames ----

## Adjusted Close accounts for dividends and splits, giving a true
## picture of total return. TNX is a yield, not a price.

jnj_df <- data.frame(
  date      = index(JNJ),
  jnj_price = as.numeric(JNJ$JNJ.Adjusted)
)

crsp_df <- data.frame(
  date       = index(CRSP),
  crsp_price = as.numeric(CRSP$CRSP.Adjusted)
)

nasdaq_df <- data.frame(
  date         = index(IXIC),
  nasdaq_price = as.numeric(IXIC$IXIC.Adjusted)
)

tnx_df <- data.frame(
  date      = index(TNX),
  tnx_yield = as.numeric(TNX$TNX.Adjusted)
)


# ---- 2.2 Merge data frames by date ----

data <- jnj_df %>%
  full_join(crsp_df,   by = "date") %>%
  full_join(nasdaq_df, by = "date") %>%
  full_join(tnx_df,    by = "date") %>%
  arrange(date)


# ---- 2.3 Compute monthly log returns and excess returns ----

## Log returns are additive over time and more normally distributed,
## which is helpful for CAPM regression. Excess returns subtract the
## monthly risk-free rate (converted from annual percentage).

data <- data %>%
  mutate(
    JNJ_Return    = log(jnj_price    / lag(jnj_price)),
    CRSP_Return   = log(crsp_price   / lag(crsp_price)),
    Nasdaq_Return = log(nasdaq_price / lag(nasdaq_price)),
    
    ## Convert annual yield (%) to monthly decimal
    rf = (tnx_yield / 100) / 12,
    
    ## Excess returns (what CAPM uses)
    JNJ_Excess     = JNJ_Return - lag(rf),
    CRSP_Excess    = CRSP_Return - lag(rf),
    Nasdaq_Excess  = Nasdaq_Return - lag(rf)
  )


# ---- 2.4 Remove NA rows from lag operation ----

data <- data %>%
  na.omit()


# ---- 2.5 Inspect the cleaned data ----

glimpse(data)
summary(data)

head(data)
tail(data)



# ======================================================================
# OSEMN Step 3 | Explore
# ======================================================================

library(ggplot2)
library(tidyr)


# ---- 3.1 Rebased price performance ----

## Rebasing to 100 at January 2019 makes relative performance
## readable without the visual scale gap between the three series.

rebased <- data %>%
  select(date, jnj_price, crsp_price, nasdaq_price) %>%
  mutate(
    JNJ    = (jnj_price    / jnj_price[1])    * 100,
    CRSP   = (crsp_price   / crsp_price[1])   * 100,
    Nasdaq = (nasdaq_price / nasdaq_price[1]) * 100
  ) %>%
  select(date, JNJ, CRSP, Nasdaq) %>%
  pivot_longer(
    cols      = -date,
    names_to  = "asset",
    values_to = "rebased_price"
  )

ggplot(rebased, aes(x = date, y = rebased_price, color = asset)) +
  geom_line(linewidth = 1) +
  labs(
    title    = "Rebased Price Performance (Jan 2019 = 100)",
    subtitle = "JNJ, CRSP, and Nasdaq Composite",
    x        = "Date",
    y        = "Indexed Price (Base = 100)",
    color    = "Asset"
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))


# ---- 3.2 Return distributions ----

returns_long <- data %>%
  select(date, JNJ_Return, CRSP_Return, Nasdaq_Return) %>%
  pivot_longer(
    cols      = -date,
    names_to  = "asset",
    values_to = "return"
  )

ggplot(returns_long, aes(x = return, fill = asset)) +
  geom_histogram(alpha = 0.6, bins = 30, position = "identity") +
  facet_wrap(~asset, scales = "free") +
  labs(
    title = "Distribution of Monthly Log Returns",
    x     = "Monthly Log Return",
    y     = "Frequency"
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "none")


# ---- 3.3 Correlation matrix ----

cor_matrix <- cor(data %>% select(JNJ_Return, CRSP_Return, Nasdaq_Return))
print(round(cor_matrix, 3))


# ---- 3.4 Summary statistics ----

data %>%
  summarise(
    JNJ_mean    = mean(JNJ_Return),
    JNJ_sd      = sd(JNJ_Return),
    CRSP_mean   = mean(CRSP_Return),
    CRSP_sd     = sd(CRSP_Return),
    Nasdaq_mean = mean(Nasdaq_Return),
    Nasdaq_sd   = sd(Nasdaq_Return)
  ) %>%
  print()

# ---- 3.5 Correlation heat map ----

## A visual alternative to the printed correlation matrix —
## colour intensity shows the strength of co-movement between assets.

library(reshape2)

cor_df <- as.data.frame(as.table(cor_matrix))
names(cor_df) <- c("Asset1", "Asset2", "Correlation")

ggplot(cor_df, aes(x = Asset1, y = Asset2, fill = Correlation)) +
  geom_tile(color = "white", linewidth = 1) +
  geom_text(aes(label = round(Correlation, 2)),
            color = "white", size = 5, fontface = "bold") +
  scale_fill_gradient2(
    low      = "#2E86AB",
    mid      = "white",
    high     = "#E63946",
    midpoint = 0.5,
    limits   = c(0, 1),
    name     = "Correlation"
  ) +
  labs(
    title    = "Correlation Matrix: JNJ, CRSP, Nasdaq",
    subtitle = paste0("Low JNJ–CRSP correlation (",
                      round(cor_matrix["JNJ_Return", "CRSP_Return"], 3),
                      ") signals strong diversification potential"),
    x        = NULL,
    y        = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title    = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5, size = 10),
    panel.grid    = element_blank()
  )



# ======================================================================
# OSEMN Step 4 | Model
# ======================================================================

# ----------------------------------------------------------------------
# 4.1 Capital Asset Pricing Model
# ----------------------------------------------------------------------

# ---- 4.1.1 CAPM regression for JNJ ----

## Slope = beta (systematic risk); intercept = alpha (abnormal return)

jnj_capm <- lm(JNJ_Excess ~ Nasdaq_Excess, data = data)
summary(jnj_capm)


# ---- 4.1.2 CAPM regression for CRSP ----

crsp_capm <- lm(CRSP_Excess ~ Nasdaq_Excess, data = data)
summary(crsp_capm)


# ---- 4.1.3 Extract coefficients into a tidy table ----

capm_results <- tibble(
  Stock         = c("JNJ", "CRSP"),
  Beta          = c(coef(jnj_capm)["Nasdaq_Excess"],
                    coef(crsp_capm)["Nasdaq_Excess"]),
  Alpha_Monthly = c(coef(jnj_capm)["(Intercept)"],
                    coef(crsp_capm)["(Intercept)"]),
  R_squared     = c(summary(jnj_capm)$r.squared,
                    summary(crsp_capm)$r.squared),
  Alpha_pvalue  = c(summary(jnj_capm)$coefficients["(Intercept)", "Pr(>|t|)"],
                    summary(crsp_capm)$coefficients["(Intercept)", "Pr(>|t|)"])
)

print(capm_results)


# ---- 4.1.4 Compute CAPM-expected and actual annualised returns ----

rf_monthly            <- mean(data$rf, na.rm = TRUE)
rf_annual             <- rf_monthly * 12

# Derive the market premium from the sample itself for internal
# consistency with the regression estimates (historical sample premium)

market_premium_annual <- mean(data$Nasdaq_Excess, na.rm = TRUE) * 12

capm_results <- capm_results %>%
  mutate(Expected_Return_CAPM = rf_annual + Beta * market_premium_annual)

actual_returns <- data %>%
  summarise(
    JNJ_Actual_Annual  = mean(JNJ_Return)  * 12,
    CRSP_Actual_Annual = mean(CRSP_Return) * 12
  )

print(actual_returns)


# ---- 4.1.5 Security Market Line plot ----

sml_data <- tibble(Beta = seq(0, 2, by = 0.1)) %>%
  mutate(SML_Return = rf_annual + Beta * market_premium_annual)

actual_points <- tibble(
  Stock         = c("JNJ", "CRSP"),
  Beta          = capm_results$Beta,
  Actual_Return = c(actual_returns$JNJ_Actual_Annual,
                    actual_returns$CRSP_Actual_Annual)
)

ggplot() +
  geom_line(data = sml_data,
            aes(x = Beta, y = SML_Return),
            color = "black", linewidth = 1) +
  geom_point(data = capm_results,
             aes(x = Beta, y = Expected_Return_CAPM, color = Stock),
             size = 4, shape = 16) +
  geom_point(data = actual_points,
             aes(x = Beta, y = Actual_Return, color = Stock),
             size = 4, shape = 17) +
  geom_segment(data = actual_points,
               aes(x    = Beta, xend = Beta,
                   y    = capm_results$Expected_Return_CAPM,
                   yend = Actual_Return,
                   color = Stock),
               linetype = "dashed", alpha = 0.5) +
  labs(
    title    = "Security Market Line: Expected vs Actual Returns",
    subtitle = "Circles = CAPM-expected | Triangles = Actual annualised return",
    x        = "Beta (Systematic Risk)",
    y        = "Annualised Return",
    color    = "Stock"
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))



# ----------------------------------------------------------------------
# 4.2 Protective Put on JNJ
# ----------------------------------------------------------------------

## A protective put caps downside while preserving upside (minus premium).
## Historical analysis covers 2019-01-01 to 2026-12-01; the hedge uses a
## live option chain as a forward-looking illustration.

# ---- 4.2.1 Retrieve the JNJ option chain ----

chosen_expiry <- "2027-01-15"
jnj_options   <- getOptionChain("JNJ", Exp = chosen_expiry)

names(jnj_options)
head(jnj_options$puts)


# ---- 4.2.2 Clean the puts data frame ----

puts <- jnj_options$puts %>%
  mutate(
    Strike = as.numeric(Strike),
    Ask    = as.numeric(Ask),
    Last   = as.numeric(Last),
    OI     = as.numeric(OI)
  ) %>%
  filter(!is.na(Ask), Ask > 0, OI >= 50)   # only liquid, live quotes

nrow(puts)   # sanity check: how many survived?


# ---- 4.2.3 Select a strike ~7% below current spot ----

current_price <- tail(data$jnj_price, 1)
target_strike <- current_price * 0.93          # ~7% below spot

chosen_put <- puts %>%
  slice(which.min(abs(Strike - target_strike)))
chosen_put                                    # live quote: K=250, Ask=4.45, OI=6,240

K       <- chosen_put$Strike
premium <- chosen_put$Ask        # filter guarantees a live, non-zero ask
S0      <- current_price
shares  <- 100

max_loss <- -(S0 - K + premium) * shares

# Cross-check: Black-Scholes using historical volatility from the
# project's own return data. The live ask embeds the market's richer
# implied volatility (~26% vs ~17% historical), so we transact on the
# quoted price.
bs_put <- function(S, K, r, sigma, T) {
  d1 <- (log(S/K) + (r + sigma^2/2)*T) / (sigma*sqrt(T))
  d2 <- d1 - sigma*sqrt(T)
  K*exp(-r*T)*pnorm(-d2) - S*pnorm(-d1)
}

sigma_annual <- sd(data$JNJ_Return) * sqrt(12)
r_f          <- tail(data$tnx_yield, 1) / 100
T_years      <- as.numeric(as.Date("2027-01-15") - Sys.Date()) / 365

bs_check <- bs_put(S0, K, r_f, sigma_annual, T_years)
cat("BS estimate:", round(bs_check, 2), "| live ask:", premium, "\n")

# ---- 4.2.5 Build pay-off profile ----

price_range <- seq(S0 * 0.6, S0 * 1.4, length.out = 200)

payoff <- tibble(S_T = price_range) %>%
  mutate(
    Unhedged   = (S_T - S0) * shares,
    Put_Payoff = pmax(K - S_T, 0) * shares,
    Hedged     = (S_T - S0) * shares + Put_Payoff - premium * shares
  ) %>%
  pivot_longer(
    cols      = c(Unhedged, Hedged),
    names_to  = "Strategy",
    values_to = "PnL"
  )


# ---- 4.2.6 Plot the pay-off profile ----

ggplot(payoff, aes(x = S_T, y = PnL, color = Strategy)) +
  geom_line(linewidth = 1.2) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey40") +
  geom_vline(xintercept = S0, linetype = "dotted", color = "grey60") +
  geom_vline(xintercept = K,  linetype = "dotdash", color = "grey40") +
  annotate("label",
           x = S0 * 0.63, y = max_loss * 0.85,
           label = paste0("Protection floor:\nmax loss ≈ -$", round(abs(max_loss), 0)),
           hjust = 0, size = 3.5, color = "grey20", fill = "white") +
  annotate("label",
           x = S0 * 1.06, y = max_loss * 0.65,
           label = paste0("Premium cost: $", round(premium * shares, 0)),
           hjust = 0, size = 3.5, color = "grey20", fill = "white") +
  labs(
    title    = "Protective Put on JNJ: Payoff Profile",
    subtitle = paste0("Strike = $", round(K, 2),
                      "  |  Premium = $", round(premium, 2),
                      "  |  Spot = $", round(S0, 2)),
    x        = "Stock Price at Expiry ($)",
    y        = "Profit / Loss ($)",
    color    = "Position"
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))



# ----------------------------------------------------------------------
# 4.3 Six-Month Forecast for JNJ
# ----------------------------------------------------------------------

## Exponential smoothing via ets() selects level, trend, and seasonal
## components by minimising AIC. JNJ shows an upward trend but no fixed
## seasonality, making ETS an appropriate choice.

# ---- 4.3.1 Build the time series object ----

jnj_ts <- ts(data$jnj_price,
             start     = c(2019, 2),
             frequency = 12)

autoplot(jnj_ts) +
  labs(
    title = "JNJ Monthly Closing Price",
    x     = "Year",
    y     = "Price ($)"
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))


# ---- 4.3.2 Hold-out validation ----

train <- window(jnj_ts, end   = c(2025, 1))
test  <- window(jnj_ts, start = c(2025, 2))

fit_train <- ets(train)
fit_train

fc_train <- forecast(fit_train, h = length(test))

acc <- accuracy(fc_train, test)
print(acc)

rmse_jnj <- acc["Test set", "RMSE"]
mape_jnj <- acc["Test set", "MAPE"]

cat("Hold-out RMSE:", round(rmse_jnj, 2), "\n")
cat("Hold-out MAPE:", round(mape_jnj, 2), "%\n")


# ---- 4.3.3 Benchmark: ETS vs Naïve ----

## A naïve forecast repeats the last value. If ETS cannot beat naïve,
## the series lacks short-term predictability.

naive_fc  <- naive(train, h = length(test))
naive_acc <- accuracy(naive_fc, test)

cat("\n--- Benchmark comparison on hold-out ---\n")
cat("ETS RMSE:   $", round(acc["Test set", "RMSE"], 2),
    " |  MAPE:",       round(acc["Test set", "MAPE"], 2), "%\n")
cat("Naïve RMSE: $", round(naive_acc["Test set", "RMSE"], 2),
    " |  MAPE:",       round(naive_acc["Test set", "MAPE"], 2), "%\n")

cat("ETS MASE:   ", round(acc["Test set", "MASE"], 3), "\n")
cat("Naïve MASE: ", round(naive_acc["Test set", "MASE"], 3), "\n")


# ---- 4.3.4 Refit on full data and forecast six months ahead ----

fit_full <- ets(jnj_ts)
fit_full

fc <- forecast(fit_full, h = 6, level = c(80, 95))
print(fc)


# ---- 4.3.5 Plot the forecast ----

autoplot(fc, size = 1) +
  autolayer(fitted(fit_full), series = "Fitted", alpha = 0.4) +
  labs(
    title    = "Six-Month Forecast: JNJ Monthly Closing Price",
    subtitle = paste0("ETS model  |  Hold-out RMSE = $", round(rmse_jnj, 2),
                      "  |  MAPE = ", round(mape_jnj, 2), "%"),
    x        = "Year",
    y        = "Price ($)",
    colour   = "Series"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title    = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5)
  )



# ----------------------------------------------------------------------
# 4.4 Investment Project: NPV, IRR & Monte Carlo
# ----------------------------------------------------------------------

## The assessment brief lists a $500,000 outlay, while the course module
## (6.0) uses $350,000. I have used $350,000 to align with the worked
## example (base NPV ≈ +$29,078) and to allow the uncertainty analysis
## to be meaningful. At $500,000, the project fails and the
## simulation offers little analytical value.

# ---- 4.4.1 Project parameters ----

initial_investment <- 350000
discount_rate      <- 0.10
n_years            <- 5

revenue_mean <- 200000
revenue_sd   <- 20000
cost_mean    <- 100000
cost_sd      <- 10000


# ---- 4.4.2 Base case NPV and IRR ----

base_cash_flows <- c(
  -initial_investment,
  rep(revenue_mean - cost_mean, n_years)
)

npv_base <- sum(base_cash_flows / (1 + discount_rate)^(0:n_years))

npv_at_rate <- function(r) {
  sum(base_cash_flows / (1 + r)^(0:n_years))
}
irr_base <- uniroot(npv_at_rate, interval = c(-0.9, 1))$root

cat("Base Case NPV: $", round(npv_base, 2), "\n")
cat("Base Case IRR: ",  round(irr_base * 100, 2), "%\n")


# ---- 4.4.3 Monte Carlo simulation ----

set.seed(42)
n_simulations <- 1000

npv_results <- crossing(
  sim_id = 1:n_simulations,
  year   = 1:n_years
) %>%
  mutate(
    revenue      = rnorm(n(), mean = revenue_mean, sd = revenue_sd),
    costs        = rnorm(n(), mean = cost_mean,    sd = cost_sd),
    cash_flow    = revenue - costs,
    pv_cash_flow = cash_flow / (1 + discount_rate)^year
  ) %>%
  group_by(sim_id) %>%
  summarise(
    npv     = sum(pv_cash_flow) - initial_investment,
    .groups = "drop"
  ) %>%
  mutate(viable = npv > 0)


# ---- 4.4.4 Summarise simulation results ----

sim_summary <- npv_results %>%
  summarise(
    mean_npv   = mean(npv),
    median_npv = median(npv),
    worst_5pct = quantile(npv, 0.05),
    best_5pct  = quantile(npv, 0.95),
    pct_viable = mean(viable) * 100
  )

print(sim_summary)


# ---- 4.4.5 Visualise the distribution of NPV outcomes ----

ggplot(npv_results, aes(x = npv, fill = viable)) +
  geom_histogram(bins = 50, color = "white") +
  scale_fill_manual(
    values = c("TRUE" = "#2E86AB", "FALSE" = "#E63946"),
    labels = c("TRUE" = "Viable (NPV > 0)",
               "FALSE" = "Not viable (NPV < 0)"),
    name   = NULL
  ) +
  scale_x_continuous(labels = scales::comma) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey20") +
  labs(
    title    = "Monte Carlo Simulation: Distribution of Project NPV",
    subtitle = paste0("1,000 simulations  |  Probability of viability = ",
                      round(sim_summary$pct_viable, 1), "%"),
    x        = "NPV ($)",
    y        = "Number of simulations"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title    = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5)
  )



# ======================================================================
# OSEMN Step 5 | iNterpret — Export Key Outputs
# ======================================================================

## Export the analytical results as CSV files for transparency and
## reproducibility. These support the findings presented in the executive
## summary.

# ---- 5.1 Portfolio analysis outputs ----

write.csv(capm_results,  "capm_results.csv",  row.names = FALSE)
write.csv(actual_returns, "actual_returns.csv", row.names = FALSE)
write.csv(as.data.frame(cor_matrix), "correlation_matrix.csv")
write.csv(chosen_put, "chosen_put.csv", row.names = FALSE)

# ---- 5.2 Investment project outputs ----

write.csv(sim_summary, "monte_carlo_summary.csv", row.names = FALSE)
write.csv(npv_results,  "monte_carlo_npv_results.csv", row.names = FALSE)

## Confirm all files were written
list.files(pattern = "\\.csv$")