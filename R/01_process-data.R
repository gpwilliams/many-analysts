library(tidyverse)
library(janitor)
library(here)

# see: https://cran.r-project.org/web/packages/DHARMa/vignettes/DHARMa.html

# data prep -------------------------------------------------------------------

# Each data set is in a long format with each trial logged as either a
# 0 (no woman mentioned) or 1 (woman mentioned). Where no woman or man is
# attmepted these are NA and dropped from the analysis. Note this differs
# to a case where we might classify each set of trials within a domain as
# having a denominator of 3. The former case seems like a fairer representation
# of the number of women mentioned out of mentioned people rather than
# the number of women mentioned out of the possibility of mentioning people.
# This approach therefore analyses counts only when an attempt is made.

# load data and make names consistent (snake_case)
dat <- read_csv(here("data", "input", "BrohmerFull.csv")) |> clean_names()

h1_dat <- dat |> 
  filter(
    validsample == 1,
    sample_h1 == 1
  ) |> 
  dplyr::select(
    part_id,
    condition,
    woman_sport_a01:woman_tvmod_a03 # 4 domains: singer, sports, tv, politician
  ) |> 
  pivot_longer(
    cols = starts_with("woman_"),
    names_to = "domain",
    values_to = "count"
  ) |> 
  mutate(domain = str_remove(domain, "woman_")) |> 
  separate(
    col = domain,
    into = c("domain", "trial"),
    sep = "_"
  ) |> 
  mutate(
    part_id = factor(part_id),
    trial = as.numeric(str_remove(trial, "a0")),
    domain = factor(domain),
    condition = factor(
      condition,
      levels = c(2, 3, 4),
      labels = c("generic_masc", "internal_i", "female_male") # 3 conditions: generic_masc, internal_i, female_male
    )
  )

h2_dat <- dat |> 
  filter(
    validsample == 1,
    sample_h2 == 1
  ) |> 
  dplyr::select(
    part_id,
    condition,
    woman_actor_a01:woman_writ_a01 # ends on a01 rather than a03 for writer
  ) |> 
  pivot_longer(
    cols = starts_with("woman_"),
    names_to = "domain", # 6 domains: singer, sports, tv, politican, actor, writer
    values_to = "count"
  ) |> 
  mutate(domain = str_remove(domain, "woman_")) |> 
  separate(
    col = domain,
    into = c("domain", "trial"),
    sep = "_"
  ) |> 
  mutate(
    part_id = factor(part_id),
    trial = as.numeric(str_remove(trial, "a0")),
    domain = factor(domain),
    condition = factor(
      condition,
      levels = c(1, 2, 3, 4, 5),
      labels = c("control", "generic_masc", "internal_i", "female_male", "gender_star") # 5 conditions
    )
  )

# just keep with the 1 and 0 outcome rather than needing cbind.
h3_dat_a <- dat |> 
  filter(
    validsample == 1,
    sample_h3 == 1
  ) |> 
  dplyr::select(
    part_id,
    condition,
    starts_with("pbr")
  ) |> 
  pivot_longer(
    cols = starts_with("pbr"),
    names_to = "domain",
    names_prefix = "pbr_",
    values_to = "base_rate"
  ) |> 
  mutate(
    # fix mismatching names across data sets
    domain = case_when(
      domain == "sport" ~ "sport",
      domain == "sing" ~ "sing", 
      domain == "pol" ~ "polit",
      domain == "tv" ~ "tvmod",
      domain == "writ" ~ "writ",
      domain == "act" ~ "actor"
    )
  )

h3_dat_b <- dat |> 
  filter(
    validsample == 1,
    sample_h3 == 1
  ) |> 
  dplyr::select(
    part_id,
    condition,
    woman_actor_a01:woman_writ_a01 # ends on a01 rather than a03 for writer
  ) |> 
  pivot_longer(
    cols = starts_with("woman_"),
    names_to = "domain", # 6 domains: singer, sports, tv, politican, actor, writer
    values_to = "count"
  ) |> 
  mutate(domain = str_remove(domain, "woman_")) |> 
  separate(
    col = domain,
    into = c("domain", "trial"),
    sep = "_"
  )

h3_dat <- full_join(
  h3_dat_a, 
  h3_dat_b,
  by = join_by(part_id, condition, domain)
) |>
  mutate(
    condition = factor(
      condition,
      levels = c(1, 2, 3, 4, 5),
      labels = c("control", "generic_masc", "internal_i", "female_male", "gender_star")
    ),
    domain = factor(domain)
  ) |> 
  drop_na()

# save to file ----------------------------------------------------------------

# as csv (for backup) and as rds (for use in data with factors handled already)
map2(
  .x = list(h1_dat, h2_dat, h3_dat),
  .y = c("h1", "h2", "h3"),
  .f = ~ {
    write_csv(.x, here("data", "output", paste0(.y, "_data.csv")))
    write_rds(.x, here("data", "output", paste0(.y, "_data.rds")))
  }
)
