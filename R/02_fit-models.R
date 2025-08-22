library(tidyverse)
library(here)
library(glmmTMB)

# read data -------------------------------------------------------------------

data_names <- c("h1_data", "h2_data", "h3_data")
data_list <- set_names(map(
  data_names, ~ readRDS(here("data", "output", paste0(.x, ".rds")))), 
  data_names
)
models <- list()

# Statistics ------------------------------------------------------------------

# HYPOTHESIS 1 ----

# internal_i > generic_masc
# femalale_male > generic_masc

# set contrasts using treatment coding with generic_masc as the base
# so we get contrasts relative to generic_masc as an intercept
contrasts(data_list$h1_data$condition) <- contr.treatment(3, base = 1) # base = generic_masc

# fit model
models$mod_1 <- glmmTMB(
  count ~ 1 + condition + (1 | part_id), 
  family = binomial,
  data = data_list$h1_data
)

# HYPOTHESIS 2 ----

# control < internal_i, female_male and gender_star
# generic_masc < internal_i, female_male and gender_star

# use sum-coding as we need several contrasts that will not print
# from the parameter estimates
contrasts(data_list$h2_dat$condition) <- contr.sum(5)

# fit model
models$mod_2 <- glmmTMB(
  count  ~ 1 + condition + (1 | part_id), 
  family = binomial(link = "logit"),
  data = data_list$h2_dat
)

# HYPOTHESIS 3 ----

# as perceived base_rate increases so does the number of women mentioned
# when controlling for form effect (condition)

# use sum-coding as we need several contrasts that will not print
# from the parameter estimates
contrasts(data_list$h3_dat$condition) <- contr.sum(5)

# fit model with binomial distribution
# condition is an additive factor used as a control to isolate the effect
# of base_rate independently of condition
models$mod_3 <- glmmTMB(
  count ~ 1 + base_rate + condition + (1 | part_id), 
  family = binomial,
  data = data_list$h3_dat
)

# Save models -----------------------------------------------------------------

# loop over mod_1, mod_2, mod_3 and save to file
walk2(models, names(models), ~ saveRDS(.x, here("models", paste0(.y, ".rds"))))

