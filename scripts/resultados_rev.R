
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

complete_votes2 <- complete_votes2 |>
  filter(!is.na(ms_code)) |>
  mutate(
    # Padronização necessaria porque alguns estados mudam - 15 dez Kaio
    contr = case_when(
      ms_code == "SUN"              ~ "RUS",
      ms_code %in% c("YUG", "SCG")  ~ "SRB",
      ms_code == "CSK"              ~ "CZE",
      TRUE                          ~ ms_code
    ),
    period = if_else(
      year <= 2008,
      "Post-Cold War (1991-2008)",
      "Great Power Rivalry (2009-2025)"
    )
  ) |> 
  left_join(
    vdem |> 
      select(unit = country_text_id, year, v2x_regime, regime = regime_cat),
    by = c("unit", "year")
  ) |>
  mutate(
    developed = unit %in% c(
      # Europa Ocidental, América do Norte, Oceania, Japão, Israel
      "AND", "AUT", "BEL", "DNK", "FIN", "FRA", "DEU", "GRC", "ISL", "IRL",
      "ITA", "LIE", "LUX", "MCO", "NLD", "NOR", "PRT", "SMR", "ESP", "SWE",
      "CHE", "GBR", "USA", "CAN", "AUS", "NZL", "JPN", "ISR",
      # ex-transição na Europa
      "BGR", "CZE", "EST", "HRV", "HUN", "LVA", "LTU", "POL", "ROU", "SVK",
      "ALB", "BIH", "MNE", "MKD", "SRB", "MDA", "BLR", "RUS", "UKR"
    ) |
      (unit %in% c("CYP", "MLT", "SVN") & year >= 2004) |  # entrada na UE
      (unit == "ZAF" & year <= 2002) |
      (unit == "KOR" & year >= 2022),
    category = case_when(
      is.na(v2x_regime) ~ NA,
      v2x_regime <= 1   ~ "Autocracy",
      developed  == 1   ~ "Developed democracy",
      developed  == 0   ~ "Developing democracy",
      is.na(v2x_regime) ~ NA
    ),
    brics_entry = case_when(
      unit %in% c("BRA", "RUS", "IND", "CHN")               ~ 2009,
      unit == "ZAF"                                         ~ 2010,
      unit %in% c("EGY", "ETH", "IRN", "ARE", "SAU")        ~ 2024,
      unit %in% c("IDN", "BLR", "BOL", "KAZ", "CUB", "MYS",
                  "THA", "UGA", "UZB", "NGA", "VNM")        ~ 2025
    ),
    brics = !is.na(brics_entry)
  )

rm(vdem)

## Categoria do país no período
category_period <- complete_votes2 |>
  filter(ms_vote %in% c("Y", "A", "N"), !is.na(category)) |>
  count(unit, period, category, brics) |>
  slice_max(n, by = c(unit, period), with_ties = FALSE)

##############################################################################
##############################################################################
# PCA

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
    select(resolution, ms_vote, unit) |>
    mutate(
      vote_dummy = case_when(
        ms_vote == "Y" ~ 1,
        ms_vote == "A" ~ 0.5,
        ms_vote == "N" ~ 0,
        TRUE ~ NA
      )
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
    column_to_rownames("unit")
  
  votes_years <- votes_years[rowMeans(!is.na(votes_years)) >= 0.5, ]
  
  pca_results[[as.character(year_min)]] <- FactoMineR::PCA(
    votes_years,
    scale.unit = FALSE,
    graph = FALSE 
  )
  
  rm(votes_years)

}

coord_pca <- bind_rows(
    as.data.frame(pca_results[[as.character(1991)]]$ind$coord) |>
      tibble::rownames_to_column("unit") |>
      mutate(
        period = "Post-Cold War (1991-2008)"
      ),
    as.data.frame(pca_results[[as.character(2009)]]$ind$coord) |>
      tibble::rownames_to_column("unit") |>
      mutate(
        period = "Great Power Rivalry (2009-2025)"
      )
  ) |>
  left_join(category_period, by = c("unit", "period")) |>
  mutate(
    category = replace_na(category, "No V-Dem data"),
    brics    = replace_na(brics, FALSE),
    period   = factor(period, c("Post-Cold War (1991-2008)",
                                "Great Power Rivalry (2009-2025)"))
  )

coord_pca |>
  mutate(
    label = case_match(
      unit,
      "USA" ~ "United States",
      "ISR" ~ "Israel",
      "BRA" ~ "Brazil",
      "CHN" ~ "China",
      "RUS" ~ "Russia",
      "IND" ~ "India",
      "ARE" ~ "United Arab Emirates",
      "FRA" ~ "France",
      "ZAF" ~ "South Africa",
      "DEU" ~ "Germany",
      "GBR" ~ "United Kingdom",
      "EGY" ~ "Egypt",
      "UKR" ~ "Ukraine",
      "ARG" ~ "Argentina"
    )
  ) |>
  ggplot(aes(x = Dim.1, y = Dim.2, fill = category, shape = brics)) +
  geom_point(color = "white", size = 2.5) +
  geom_point(data = \(d) filter(d, !is.na(label)), color = "black", size = 3.5,
             stroke = 0.9, show.legend = FALSE) +
  ggrepel::geom_text_repel(
    aes(label = label),
    size = 3.2, min.segment.length = 0, max.overlaps = Inf,
    box.padding = 0.6, force = 3, bg.color = "white", bg.r = 0.15,
    seed = 2026, na.rm = TRUE
  ) +
  facet_wrap(.~period) +
  guides(
    fill  = guide_legend(override.aes = list(shape = 21, size = 3)),
    shape = guide_legend(override.aes = list(fill = "grey40", size = 3))
  ) +
  scale_shape_manual(
    values = c(`FALSE` = 21, `TRUE` = 24),
    labels = c("Non-member", "BRICS+ (2025)"),
    name = NULL
  ) +
  scale_fill_manual(
    values = c(
      "Developing democracy" = "seagreen",
      "Developed democracy"  = "royalblue4",
      "Autocracy"            = "firebrick3",
      "No V-Dem data"        = "grey75"
    ),
    name = NULL
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    strip.text = element_text(face = "bold", size = 12)
  )

##############################################################################
# Índice de concordância 
##############################################################################

## Áreas temáticas (Voeten): dicionário no título, item de agenda e UNBIS
issue_area <- complete_votes2 |>
  distinct(resolution, title, agenda_title, subjects) |>
  mutate(
    text = str_to_lower(paste(title, agenda_title, subjects)),
    `All recorded votes`      = TRUE,
    `Palestine / Middle East` = str_detect(text, "palestin|israel|occupied arab|syrian golan|jerusalem|middle east|near east|unrwa|occupied territor"),
    `Nuclear weapons`         = str_detect(text, "nuclear"),
    `Arms control`            = str_detect(text, "disarmament|arms|weapon|missile|mines|munition|outer space|military|non-proliferation|armaments"),
    `Colonialism`             = str_detect(text, "colonial|decoloni|self-governing|trust territor|self-determination|western sahara|new caledonia|tokelau|gibraltar|malvinas|falkland|chagos|french polynesia|american samoa|guam|turks and caicos|anguilla|montserrat|cayman|virgin islands|pitcairn|saint helena|bermuda|puerto rico"),
    `Human rights`            = str_detect(text, "human rights|torture|racism|racial|xenophobia|death penalty|women|child|refugee|indigenous|freedom of|extrajudicial|disappearance|genocide|religion|belief|discrimination|democracy|elections"),
    `Economic dev.`           = str_detect(text, "development|economic|trade|debt|financial|poverty|globalization|commodit|investment|industriali|coercive measures|embargo|agricultur|food security")
  ) |>
  select(-title, -agenda_title, -subjects, -text) |>
  pivot_longer(-resolution, names_to = "area") |>
  filter(value) |>
  select(-value)

## Contagem de Y/A/N por votação e grupo (categorias + BRICS+; regimes)
group_counts <- complete_votes2 |>
  filter(ms_vote %in% c("Y", "A", "N")) |>
  mutate(brics_group = if_else(brics, "BRICS+", NA)) |>
  pivot_longer(c(category, brics_group, regime),
               names_to = "scheme", values_to = "group") |>
  filter(!is.na(group)) |>
  mutate(scheme = if_else(scheme == "regime", "regime", "category")) |>
  summarise(
    y  = sum(ms_vote == "Y"),
    a  = sum(ms_vote == "A"),
    n  = sum(ms_vote == "N"),
    nb = sum(brics),               # membros do BRICS+ dentro do grupo
    .by = c(resolution, period, scheme, group)
  )

## Concordância média por par de grupos, área e período
agreement <- group_counts |>
  inner_join(group_counts, by = c("resolution", "period", "scheme"),
             suffix = c("1", "2"), relationship = "many-to-many") |>
  mutate(
    # países presentes nos dois grupos (o par de um país consigo mesmo)
    self = case_when(
      group1 == group2   ~ y1 + a1 + n1,
      group1 == "BRICS+" ~ nb2,
      group2 == "BRICS+" ~ nb1,
      TRUE               ~ 0
    ),
    agree = (y1 * y2 + a1 * a2 + n1 * n2 +
               0.5 * (y1 * a2 + a1 * y2 + n1 * a2 + a1 * n2) - self) /
      ((y1 + a1 + n1) * (y2 + a2 + n2) - self)
  ) |>
  filter(is.finite(agree)) |>
  inner_join(issue_area, by = "resolution", relationship = "many-to-many") |>
  # cada votação entra também no período completo
  uncount(2, .id = "copy") |>
  mutate(period = case_when(
    copy == 2                               ~ "full",
    period == "Post-Cold War (1991-2008)"   ~ "pcw",
    TRUE                                    ~ "gpr"
  )) |>
  summarise(agreement = mean(agree), .by = c(scheme, area, period, group1, group2)) |>
  pivot_wider(names_from = period, values_from = agreement)

rm(group_counts)

## Fig. 3 (categorias) e Fig. A3 (regimes)
for (s in c("category", "regime")) {
  
  groups <- if (s == "category") {
    c("Autocracy", "BRICS+", "Developing democracy", "Developed democracy")
  } else {
    c("Closed autocracy", "Electoral autocracy", "Electoral democracy", "Liberal democracy")
  }
  
  p <- agreement |>
    filter(scheme == s, area == "All recorded votes") |>
    mutate(
      group1 = factor(group1, groups, str_replace(groups, "cy$", "cies")),
      group2 = factor(group2, groups, str_replace(groups, "cy$", "cies"))
    ) |>
    ggplot(aes(x = group1, y = group2, fill = gpr)) +
    geom_tile(color = "white", linewidth = 1.5) +
    geom_text(aes(label = sprintf("%.2f", gpr), color = gpr > 0.75),
              fontface = "bold", size = 7, nudge_y = 0.15) +
    geom_text(aes(label = sprintf("1991–2008: %.2f\nFull period: %.2f", pcw, full),
                  color = gpr > 0.75),
              size = 3.2, lineheight = 1.3, nudge_y = -0.2) +
    scale_fill_distiller(palette = "Blues", direction = 1, limits = c(0.45, 1),
                         name = "Agreement,\n2009–2025") +
    scale_color_manual(values = c(`TRUE` = "white", `FALSE` = "grey15"), guide = "none") +
    coord_equal() +
    labs(
      x = NULL, y = NULL,
      title = paste("Mean voting agreement by", if (s == "category") "category" else "regime type"),
      caption = paste0(
        "Large number and colour: mean agreement in the Great Power Rivalry period (2009–2025).\n",
        "Below: Post-Cold War (1991–2008) and Full Period (1991–2025).",
        if (s == "category") "\nBRICS+ = 2025 members and partners." else ""
      )
    ) +
    theme_minimal() +
    theme(
      panel.grid   = element_blank(),
      axis.text    = element_text(face = "bold", size = 11),
      axis.text.x  = element_text(angle = 30, hjust = 1),
      plot.title   = element_text(hjust = 0.5, size = 15),
      plot.caption = element_text(hjust = 0, size = 10, color = "grey30")
    )
  
  print(p)
}

rm(s, groups, p)

## Fig. 4: pares de categorias por área temática
agreement |>
  filter(scheme == "category") |>
  mutate(
    pair = case_when(
      group1 == "Developing democracy" & group2 == "Developed democracy" ~ 1,
      group1 == "Developing democracy" & group2 == "Autocracy"           ~ 2,
      group1 == "Developing democracy" & group2 == "BRICS+"              ~ 3,
      group1 == "Developed democracy"  & group2 == "Autocracy"           ~ 4,
      group1 == "Developed democracy"  & group2 == "BRICS+"              ~ 5,
      group1 == "Autocracy"            & group2 == "BRICS+"              ~ 6
    ),
    area = factor(area, rev(c("All recorded votes", "Palestine / Middle East",
                              "Nuclear weapons", "Arms control", "Colonialism",
                              "Human rights", "Economic dev.")))
  ) |>
  filter(!is.na(pair)) |>
  ggplot(aes(x = factor(pair), y = area, fill = gpr)) +
  geom_tile(color = "white", linewidth = 1.5) +
  geom_text(aes(label = sub("^0", "", sprintf("%.2f", gpr)), color = gpr > 0.75),
            fontface = "bold", size = 5.5, nudge_y = 0.18) +
  geom_text(aes(label = gsub("0\\.", ".", sprintf("1991–08 %.2f\nFull %.2f", pcw, full)),
                color = gpr > 0.75),
            size = 2.8, lineheight = 1.2, nudge_y = -0.17) +
  scale_x_discrete(
    position = "top",
    labels = c("Developing dem.\nvs.\nDeveloped dem.", "Developing dem.\nvs.\nAutocracies",
               "Developing dem.\nvs.\nBRICS+", "Developed dem.\nvs.\nAutocracies",
               "Developed dem.\nvs.\nBRICS+", "Autocracies\nvs.\nBRICS+")
  ) +
  scale_fill_distiller(palette = "Blues", direction = 1, limits = c(0.45, 1),
                       name = "Agreement, 2009–2025") +
  scale_color_manual(values = c(`TRUE` = "white", `FALSE` = "grey15"), guide = "none") +
  labs(
    x = NULL, y = NULL,
    caption = paste0(
      "BRICS+ = 2025 members and partners.\n",
      "Large number and colour: Great Power Rivalry (2009–2025).\n",
      "Below: Post-Cold War (1991–2008) and Full Period (1991–2025)."
    )
  ) +
  theme_minimal() +
  theme(
    panel.grid      = element_blank(),
    axis.text.x     = element_text(face = "bold", size = 9, color = "grey30"),
    axis.text.y     = element_text(size = 12),
    legend.position = "bottom",
    legend.key.width = unit(1.5, "cm"),
    plot.caption    = element_text(hjust = 0, size = 10, color = "grey30")
  )

##############################################################################
##############################################################################

