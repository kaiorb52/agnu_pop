
library(tidyverse)

complete_votes <- data.table::fread("data/raw/agnu.csv")
vdem <- readRDS("data/raw/vdem.rds")

##############################################################################
##############################################################################

complete_votes$year <- stringi::stri_sub(complete_votes$date, to = 4) |> 
  as.numeric()

complete_votes2 <- complete_votes |> 
  filter(year %in% c(1991:2025))

rm(complete_votes)

##############################################################################
##############################################################################

vdem2 <- vdem |> 
  mutate(
    period = case_when(
      year %in% c(1991:2008) ~ "Post-Cold War (1991-2008)",
      year %in% c(2009:2025) ~ "Great Power Rivalry (2009-2025)"
    )
  ) |> 
  group_by(period, country_text_id) |> 
  summarise(
    e_gdppc = mean(e_gdppc, na.rm = TRUE),
    v2x_regime = mean(v2x_regime, na.rm = TRUE)
  ) |> 
  mutate(
    v2x_regime_int = as.integer(v2x_regime, 0),
    regime_cat = case_when(
      v2x_regime_int == 0 ~ "Closed autocracy",
      v2x_regime_int == 1 ~ "Electoral autocracy",
      v2x_regime_int == 2 ~ "Electoral democracy",
      v2x_regime_int == 3 ~ "Liberal democracy",
      TRUE ~ "Missing Data"
    )
  )

##############################################################################
##############################################################################
    
list_date <- list(
  '1' = c(1991, 2008),
  '2' = c(2009, 2025)
)

pca_results <- list()
for (x_ in 1:2) {
  year_min = min(list_date[[x_]]) |> as.numeric()
  year_max = max(list_date[[x_]]) |> as.numeric()
  
  votes_years <- complete_votes2 |> 
    filter(year %in% c(year_min:year_max)) |> 
    filter(!is.na(ms_code)) |> 
    select(resolution, ms_vote, ms_code) |> 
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
    janitor::clean_names() |> 
    column_to_rownames("ms_code") |> 
    drop_na()
  
  
  pca_results[[as.character(year_min)]] <- FactoMineR::PCA(
    votes_years,
    graph = FALSE 
  )
  
  rm(votes_countries)
  
}

coord_pca <- bind_rows(
    as.data.frame(pca_results[[as.character(1991)]]$ind$coord) |>
      tibble::rownames_to_column("ms_code") |> 
      mutate(
        period = "Post-Cold War (1991-2008)"
      ),
    as.data.frame(pca_results[[as.character(2009)]]$ind$coord) |>
      tibble::rownames_to_column("ms_code") |> 
      mutate(
        period = "Great Power Rivalry (2009-2025)"
      )
  ) |> 
  left_join(
    vdem2,
    by = c("period" = "period", "ms_code" = "country_text_id")
  )

coord_pca |> 
  ggplot(aes(x = Dim.1, y = Dim.2, fill = regime_cat)) +
  geom_point(shape = 23, color = "white", size = 2.5) +
  facet_wrap(.~period) +
  scale_fill_manual(
    values = c(
      "firebrick2",
      "orange",
      "steelblue3",
      "royalblue1"
    )
  ) + 
  theme_minimal()
