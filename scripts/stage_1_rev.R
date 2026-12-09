
library(tidyverse)

complete_votes <- data.table::fread("data/raw/agnu.csv")

complete_votes$year <- stringi::stri_sub(complete_votes$date, to = 4) |> 
  as.numeric()

complete_votes2 <- complete_votes |> 
  filter(year %in% c(1991:2025))

votes_countries <- complete_votes2 |> 
  filter(!is.na(ms_code)) |> 
  select(resolution, ms_vote, ms_name) |> 
  mutate(
    vote_dummy = (ms_vote == "Y") |> 
      as.numeric()
  ) |> 
  select(-ms_vote) |> 
  distinct() |> 
  pivot_wider(
    names_from = resolution,
    names_prefix = "votacao_", 
    values_from = vote_dummy,
    values_fn = first
  ) |> 
  janitor::clean_names()

votes_limpo <- votes_countries |> 
  #select(where(~all(!is.na(.)))) |> 
  column_to_rownames("ms_name") |> 
  drop_na()

pca_r <- FactoMineR::PCA(
  votes_limpo,
  graph = FALSE 
)

plot(pca_r)
