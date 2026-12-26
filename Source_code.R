library(tidyverse)
library(zoo)
library(xts)
library(lubridate)

# load data, format dates, check for NA's
raw_data <- read.csv('_spy.csv') %>%
  mutate(Date = ymd(Date))

# Filter down to 2008-2025
raw_data <- raw_data %>% select(Date, AdjClose) %>%
  filter(Date >= '2008-01-01')

# create an xts object using the Adjusted Close, indexed by the Date
spy_xts <- xts(raw_data$AdjClose, order.by = raw_data$Date)
colnames(spy_xts) <- "AdjClose"

# TIME SERIES MATH
#rollmean from zoo 
sma_50 <- rollmean(spy_xts$AdjClose, k=50, fill=NA, align='right')
sma_200 <- rollmean(spy_xts$AdjClose, k=200, fill=NA, align='right')

#vectorized signal generation
signal <- ifelse(sma_50 > sma_200, 1,
                 ifelse(sma_50 < sma_200, -1, 0))

# detect trades
trade_event <- ifelse(signal != lag(signal), 1, 0)
trade_event[is.na(trade_event)] <- 0

#define transaction cost (0.1% per trade is standard)
tc <- 0.001

# calculate daily returns
daily_ret <- spy_xts$AdjClose / lag(spy_xts$AdjClose) - 1

# shift signal to prevent look-ahead bias, then multiply by market return
strat_ret <- (lag(signal) * daily_ret) - (trade_event * tc)

# MERGE AND CLEAN DATA
backtest_xts <- merge(spy_xts, sma_50, sma_200, signal, daily_ret, strat_ret, trade_event)
colnames(backtest_xts) <- c("Price", "SMA50", "SMA200", "Signal", "Market_Return", "Strategy_Return", "Trade_Event")

#remove NA rows (the first 200 days before the slow MA calculates)
backtest_xts <- na.omit(backtest_xts)

# calculate cumulative return for the equity curve
cum_market <- cumprod(1 + backtest_xts$Market_Return)
cum_strat <- cumprod(1 + backtest_xts$Strategy_Return)

# print summary stats for report
total_market_return_pct <- (as.numeric(last(cum_market)) - 1) * 100
total_strat_return_pct <- (as.numeric(last(cum_strat)) - 1) * 100
total_trades_executed <- sum(backtest_xts$Trade_Event)

cat("FINAL REPORT NUMBERS (2008 - 2025)\n")
cat("========================================\n")
cat("Buy & Hold Total Return : ", round(total_market_return_pct, 2), "%\n")
cat("SMA Strategy Total Return: ", round(total_strat_return_pct, 2), "%\n")
cat("Total Position Reversals : ", total_trades_executed, " trades\n")

# BRIDGE XTS TO DPLYR/GGPLOT2 FOR VISUALIZATION

# Calculate Drawdowns
# Find the highest peak the portfolio has reached up to a date
peak_market <- cummax(cum_market)
drawdown_market <- (cum_market - peak_market) / peak_market

peak_strat <- cummax(cum_strat)
drawdown_strat <- (cum_strat - peak_strat) / peak_strat

# Build the master plotting dataset
plot_data <- tibble(
  Date = index(backtest_xts),
  Buy_and_Hold = as.numeric(cum_market),
  SMA_Strategy = as.numeric(cum_strat),
  DD_Market = as.numeric(drawdown_market),
  DD_Strategy = as.numeric(drawdown_strat)
) 

# VISUALIZATION 1: THE EQUITY CURVE
# Pivot the growth columns for the equity chart
equity_data <- plot_data %>%
  pivot_longer(cols = c(Buy_and_Hold, SMA_Strategy),
               names_to = "Portfolio",
               values_to = "Growth")

equity_plot <- ggplot(equity_data, aes(x = Date, y = Growth, color = Portfolio)) +
  geom_line(linewidth = 0.8) +
  labs(
    title = "S&P 500 Trend Following (2008-2025)",
    subtitle = "Long/Short 50/200 SMA Crossover vs. Buy and Hold",
    x = "Year",
    y = "Growth of $1"
  ) +
  theme_minimal() +
  scale_color_manual(values = c("Buy_and_Hold" = "gray50", "SMA_Strategy" = "purple")) +
  theme(legend.position = "bottom")
print(equity_plot)

# VISUALIZATION 2: DRAWDOWN PLOT
# Pivot the drawdown columns for chart
drawdown_data <- plot_data %>%
  pivot_longer(cols = c(DD_Market, DD_Strategy),
               names_to = "Portfolio",
               values_to = "Drawdown") %>%
  # Clean up the names
  mutate(Portfolio = if_else(Portfolio == "DD_Market", "Buy & Hold", "SMA Strategy"))

drawdown_plot <- ggplot(drawdown_data, aes(x = Date, y = Drawdown, fill = Portfolio, color = Portfolio)) +
  geom_area(alpha = 0.4, position = "identity") +
  geom_line(linewidth = 0.3) +
  scale_y_continuous(labels = scales::percent) +
  labs(
    title = "Portfolio Risk: Historical Drawdowns",
    subtitle = "Comparing Peak-to-Trough Losses",
    x = "Year",
    y = "Percentage Drop from Peak"
  ) +
  theme_minimal() +
  scale_fill_manual(values = c("Buy & Hold" = "gray50", "SMA Strategy" = "darkred")) +
  scale_color_manual(values = c("Buy & Hold" = "gray50", "SMA Strategy" = "darkred")) +
  theme(legend.position = "bottom")
print(drawdown_plot)
