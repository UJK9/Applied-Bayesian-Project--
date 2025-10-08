library(tidyquant)
library(dplyr)
library(lubridate)
library(ggplot2)

library(cmdstanr)
install_cmdstan()

# Define tickers and sectors
stocks <- tibble::tibble(
  symbol = c("JPM", "GS",         # Finance
             "JNJ", "PFE",        # Healthcare
             "GE", "HON",         # Industrial
             "TSLA", "F", "GM"),  # Automotive
  sector = c(rep("Finance", 2),
             rep("Healthcare", 2),
             rep("Industrial", 2),
             rep("Automotive", 3))
)

# Step 2: Download data and merge sector info
stock_prices <- tq_get(stocks$symbol, 
                       get = "stock.prices",
                       from = "2020-01-01", 
                       to = "2024-12-31")

# Step 3: Add sector column correctly
stock_returns <- stock_prices %>%
  left_join(stocks, by = "symbol") %>%  # join before transformation
  group_by(symbol) %>%
  arrange(date) %>%
  mutate(log_return = log(adjusted / lag(adjusted))) %>%
  filter(!is.na(log_return)) %>%
  ungroup()


# View a sample
head(stock_returns)

stock_returns %>%
  filter(symbol == "TSLA") %>%
  ggplot(aes(x = date, y = log_return)) +
  geom_line(color = "steelblue") +
  labs(title = "Daily Log Returns: TSLA", x = "Date", y = "Log Return")


# Define the path where you want to save the file
write.csv(stock_returns, "~/Documents/stock_returns_sector.csv", row.names = FALSE)

#Step 1: Add a week column
stock_returns_weekly <- stock_returns %>%
  mutate(week = floor_date(date, "week")) %>%
  group_by(symbol, sector, week) %>%
  summarise(
    mean_return = mean(log_return, na.rm = TRUE),
    sd_return = sd(log_return, na.rm = TRUE),
    .groups = "drop"
  )


# Step 2: Preview
head(stock_returns_weekly)

# Step 3: Plot weekly volatility (standard deviation of returns)
ggplot(stock_returns_weekly, aes(x = week, y = sd_return, color = symbol)) +
  geom_line() +
  facet_wrap(~ sector, scales = "free_y") +
  labs(
    title = "Weekly Volatility of Stocks by Sector",
    x = "Week",
    y = "Standard Deviation of Log Returns"
  ) +
  theme_minimal()

write.csv(stock_returns_weekly, "~/Documents/weekly_volatility.csv", row.names = FALSE)

library(brms)
options(brms.backend = "cmdstanr")
Sys.setenv(R_MAKEVARS_USER = "") 


# Add week index (time)
stock_returns_weekly <- stock_returns_weekly %>%
  arrange(week) %>%
  mutate(week_num = as.numeric(as.factor(week)))

# Bayesian hierarchical model
model_volatility <- brm(
  formula = sd_return ~ week_num + (week_num | sector/symbol),
  data = stock_returns_weekly,
  family = gaussian(),
  prior = c(
    prior(normal(0, 1), class = "Intercept"),
    prior(normal(0, 1), class = "b"),
    prior(cauchy(0, 1), class = "sd")  # priors for group-level std devs
  ),
  chains = 4,
  iter = 4000,
  warmup = 1000,
  cores = 4,
  seed = 42
)

summary(model_volatility)
plot(model_volatility)        # convergence + parameter plots
pp_check(model_volatility)    # posterior predictive check

library(tidybayes)

# Add fitted draws from posterior
fitted_trends <- stock_returns_weekly %>%
  add_fitted_draws(model_volatility, re_formula = NULL, n = 100)

# Median + 95% credible interval per week per sector
library(ggplot2)

fitted_trends %>%
  group_by(sector, week_num) %>%
  median_qi(.value) %>%
  ggplot(aes(x = week_num, y = .value, fill = sector)) +
  geom_line(aes(color = sector), linewidth = 1) +
  geom_ribbon(aes(ymin = .lower, ymax = .upper), alpha = 0.2) +
  facet_wrap(~ sector, scales = "free_y") +
  labs(
    title = "Bayesian Fitted Weekly Volatility by Sector",
    x = "Week Number",
    y = "Estimated Std Dev of Returns"
  ) +
  theme_minimal()

ranef(model_volatility)$sector
pp_check(model_volatility, ndraws = 100)



