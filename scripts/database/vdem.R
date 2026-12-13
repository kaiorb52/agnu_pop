
library(tidyverse)

vdem_ <- vdemdata::vdem |> 
  filter(year %in% c(1991:2025)) |> 
  select(
    year,
    country_text_id,
    v2x_regime, 
    e_gdppc
  ) |> 
  mutate(
    regime_cat = case_when(
      v2x_regime == 0 ~ "Closed autocracy",
      v2x_regime == 1 ~ "Electoral autocracy",
      v2x_regime == 2 ~ "Electoral democracy",
      v2x_regime == 3 ~ "Liberal democracy",
      TRUE ~ NA
    )
  )

saveRDS(vdem_, "data/raw/vdem.rds")
