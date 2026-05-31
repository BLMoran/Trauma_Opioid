# Prepare Data for Bayesian Causal Inference Model and Causal Dose-Response Function

# Exposure data
# Start with demographic data
long_dat <- dat |> 
  pivot_longer()