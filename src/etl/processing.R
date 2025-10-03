reg_clean <- reg_raw |>
  mutate(Rate = as.numeric(Rate),
         LCL = as.numeric(LCL),
         UCL = as.numeric(UCL)
)