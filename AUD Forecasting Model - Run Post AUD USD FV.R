# --- AUD/USD SPOT CONVERGENCE FORECAST ---

# 1. DEFINE MACRO ASSUMPTIONS (Mar - Dec 2026)

jan_log_ppp <- tail(model_data$log_ppp, 1)
est_feb_log_ppp <- jan_log_ppp + (log(1.0035) - log(1.0025))

au_m_m <- c(1.0035, 1.0035, 1.0030, 1.0030, 1.0030, 1.0025, 1.0025, 1.0025, 1.0025, 1.0025)
us_m_m <- c(1.0025, 1.0025, 1.0020, 1.0020, 1.0020, 1.0017, 1.0017, 1.0017, 1.0017, 1.0017)

# --- 3. DEFINE MACRO ASSUMPTIONS (Mar - Dec 2026) ---
custom_path <- tribble(
  ~date,        ~rate_diff, ~comm_target, ~vix, ~cny_target,
  "2026-03-01", 0.35,       100.0,        21,   6.9,
  "2026-04-01", 0.35,       98.0,         20,   6.95,
  "2026-05-01", 0.60,       96.0,         19,   7.0,
  "2026-06-01", 0.65,       94.0,         18,   7.01,
  "2026-07-01", 0.75,       92.0,         17,   7.03,
  "2026-08-01", 0.75,       90.0,         17,   7.05,
  "2026-09-01", 0.80,       88.0,         16,   7.04,
  "2026-10-01", 0.85,       86.0,         16,   7.05,
  "2026-11-01", 0.85,       85.0,         15,   7.08,
  "2026-12-01", 0.85,       83.0,         15,   7.10
) %>%
  mutate(
    date = as.Date(date),
    
    # Calculate cumulative change starting from March
    cum_ppp_change = cumsum(log(au_m_m) - log(us_m_m)),
    
    # Attach this change to the ESTIMATED February PPP, not January's!
    log_ppp = est_feb_log_ppp + cum_ppp_change,
    
    # Existing transformations
    log_commodities = log(comm_target),
    log_vix = log(vix),
    log_usd_cny = log(cny_target)
  )
# 2. RUN CONVERGENCE LOOP (Using your ORIGINAL exact code)
current_spot <- 0.70  
theta <- 0.1           
forecast_results <- numeric(nrow(custom_path))

for (i in 1:nrow(custom_path)) {
  prev_spot <- if(i == 1) current_spot else forecast_results[i-1]
  
  # Removed exp() - predict directly outputs the level
  fv_target <- predict(extended_model, newdata = custom_path[i, ])
  
  forecast_results[i] <- prev_spot + (theta * (fv_target - prev_spot))
}

custom_path$spot_forecast <- forecast_results

ggplot(custom_path, aes(x = date)) +
  geom_line(aes(y = spot_forecast, color = "Spot Forecast"), size = 1.2) +
  geom_point(aes(y = spot_forecast), color = "darkblue") +
  scale_y_continuous(labels = scales::number_format(accuracy = 0.0001)) +
  labs(title = "AUD/USD Spot Forecast: Convergence to Fair Value",
       subtitle = paste0("Assumes Theta = ", theta, " (Monthly Mean Reversion)"),
       y = "Predicted Spot Rate", x = NULL) +
  theme_minimal()


