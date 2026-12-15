##############################################################################
# Replicação: Developing vs. developed democracies in UNGA voting, 1991-2025
#
# Reproduz, a partir dos dados brutos, os resultados do artigo
# (reference/paper.docx):
#   Stage I  - contagem por categoria (Fig. 1, A1), PCA (Fig. 2, A2),
#              índice de concordância (Fig. 3, 4) e gaps por área temática;
#   Stage II - gap de soberania vs. demais famílias e placebo (Fig. 5),
#              robustez por definição (Fig. 6 / Tabela 1), tipos (Fig. 7),
#              claims por violador (Fig. 8), dimensões e BRICS+ (Fig. 9).
#
# Entradas
#   data/raw/agnu.csv   UN Dag Hammarskjöld Library, versão 6 (15 Oct 2026)
#                       (baixado por scripts/database/agnu.R)
#   vdemdata::vdem      V-Dem, v2x_regime (Regimes of the World)
#   reference/stage2/paper/coding_snapshot_workshop-2026-10.csv
#                       codificação manual das famílias (Stage II)
#   reference/stage2/*.csv  resultados antigos, usados só para comparação
#
# Saídas: output/tables/*.csv, output/figures/*.png|pdf
#
# Limitações conhecidas (ver bloco 9, comparação com o artigo):
#   - a revisão manual dos pares de títulos com distância 0.10-0.25 não está
#     disponível; ela é aproximada (ver `build_families()`), então o número
#     total de famílias "Other" difere um pouco do artigo;
#   - o dicionário "keyword only" e o dicionário de áreas temáticas do
#     Stage I foram reconstruídos a partir da descrição do artigo;
#   - a classificação UNCTAD histórica foi codificada à mão (bloco 2).
##############################################################################

suppressPackageStartupMessages({
  library(tidyverse)
  library(data.table)
})

set.seed(2026)

N_BOOT   <- 2000   # réplicas bootstrap (reamostragem de famílias)
N_DRAWS  <- 50     # sorteios para os grupos de comparação "size-matched" (BRICS+)
AUTO_JAC <- 0.10   # distância Jaccard (trigramas) para fusão automática
REV_JAC  <- 0.25   # limite superior da faixa revisada manualmente

dir_tab <- "output/tables"
dir_fig <- "output/figures"
dir.create(dir_tab, recursive = TRUE, showWarnings = FALSE)
dir.create(dir_fig, recursive = TRUE, showWarnings = FALSE)

PERIODS  <- c("1991-2008", "2009-2025")
CATS     <- c("Developing democracy", "Developed democracy", "Autocracy")
CAT_COLS <- c(
  "Developing democracy" = "#E08214",
  "Developed democracy"  = "#2C7BB6",
  "Autocracy"            = "#C0392B",
  "BRICS+"               = "#7B3294",
  "No V-Dem data"        = "grey70"
)

save_tab <- function(x, name) {
  write_csv(x, file.path(dir_tab, paste0(name, ".csv")))
  invisible(x)
}
save_fig <- function(p, name, w = 9, h = 5.5) {
  ggsave(file.path(dir_fig, paste0(name, ".png")), p, width = w, height = h, dpi = 300, bg = "white")
  ggsave(file.path(dir_fig, paste0(name, ".pdf")), p, width = w, height = h)
  invisible(p)
}
theme_set(theme_minimal(base_size = 11) + theme(legend.position = "bottom"))

##############################################################################
# 1. Votos ------------------------------------------------------------------
##############################################################################

votes <- fread(
  "data/raw/agnu.csv",
  select = c("ms_code", "ms_vote", "date", "resolution", "title",
             "agenda_title", "subjects", "total_no")
)
votes[, year := as.integer(substr(date, 1, 4))]
votes <- votes[year %between% c(1991, 2025)]
votes[, period := fifelse(year <= 2008, PERIODS[1], PERIODS[2])]

# Yes = 1, Abstain = 0.5, No = 0; ausência / não votante (X) = NA
votes[, pos := fcase(ms_vote == "Y", 1, ms_vote == "A", 0.5, ms_vote == "N", 0)]

# Unidade de país: Estados predecessores ligados ao código V-Dem do sucessor
votes[, unit := fcase(
  ms_code == "SUN", "RUS",
  ms_code %in% c("YUG", "SCG"), "SRB",
  ms_code == "CSK", "CZE",
  default = ms_code
)]

res_info <- unique(votes[, .(resolution, year, period, title, agenda_title,
                             subjects, total_no)])
stopifnot(!anyDuplicated(res_info$resolution))
res_info[, contested := as.numeric(total_no >= 10)]

cat(sprintf(
  "Resoluções: %d (%s) | votos registrados (Y/A/N): %d\n",
  nrow(res_info),
  paste(sprintf("%s: %d", PERIODS, table(res_info$period)[PERIODS]), collapse = ", "),
  sum(!is.na(votes$pos))
))

##############################################################################
# 2. Classificação dos países (país-ano) -------------------------------------
##############################################################################

## 2.1 Regime: V-Dem Regimes of the World
vdem <- vdemdata::vdem |>
  filter(year %in% 1991:2025) |>
  transmute(unit = country_text_id, year, v2x_regime) |>
  as.data.table()

## 2.2 Status de desenvolvimento: UNCTAD
# Histórica: cada voto recebe o status do país no ano. A categoria
# "economies in transition" (extinta em 2021) não é mantida: cada país recebe
# o nível para o qual migrou (Europa -> desenvolvida; Cáucaso e Ásia Central
# -> em desenvolvimento). Exceções datadas segundo o artigo: África do Sul
# desenvolvida até 2002, Coreia do Sul desenvolvida a partir de 2022;
# Chipre e Malta desenvolvidos a partir da entrada na UE (2004).
# Atual (robustez): classificação de 2026 aplicada a todos os anos.
developed_always <- c(
  # Europa Ocidental, América do Norte, Oceania, Japão, Israel
  "AND", "AUT", "BEL", "DNK", "FIN", "FRA", "DEU", "GRC", "ISL", "IRL", "ITA",
  "LIE", "LUX", "MCO", "NLD", "NOR", "PRT", "SMR", "ESP", "SWE", "CHE", "GBR",
  "USA", "CAN", "AUS", "NZL", "JPN", "ISR",
  # ex-transição na Europa (UE 2004/2007/2013 ou reclassificados em 2021)
  "BGR", "CZE", "EST", "HRV", "HUN", "LVA", "LTU", "POL", "ROU", "SVK", "SVN",
  "ALB", "BIH", "MNE", "MKD", "SRB", "MDA", "BLR", "RUS", "UKR"
)

dev_status <- function(unit, year, scheme = c("historical", "current")) {
  scheme <- match.arg(scheme)
  developed <- unit %in% developed_always
  if (scheme == "historical") {
    developed <- developed |
      (unit %in% c("CYP", "MLT") & year >= 2004) |
      (unit == "ZAF" & year <= 2002) |
      (unit == "KOR" & year >= 2022)
  } else {
    developed <- developed | unit %in% c("CYP", "MLT", "KOR")
  }
  if_else(developed, "Developed", "Developing")
}

regime_label <- function(x) {
  c("Closed autocracy", "Electoral autocracy",
    "Electoral democracy", "Liberal democracy")[x + 1]
}

make_category <- function(regime, status) {
  case_when(
    is.na(regime)                       ~ NA_character_,
    regime <= 1                         ~ "Autocracy",
    status == "Developed"               ~ "Developed democracy",
    TRUE                                ~ "Developing democracy"
  )
}

## 2.3 BRICS+ (membros e parceiros listados pela presidência indiana, 2026)
brics <- tribble(
  ~unit, ~status,   ~entry,
  "BRA", "member",  2009, "RUS", "member",  2009, "IND", "member",  2009,
  "CHN", "member",  2009, "ZAF", "member",  2010, "EGY", "member",  2024,
  "ETH", "member",  2024, "IRN", "member",  2024, "ARE", "member",  2024,
  "SAU", "member",  2024, "IDN", "member",  2025,
  "BLR", "partner", 2025, "BOL", "partner", 2025, "KAZ", "partner", 2025,
  "CUB", "partner", 2025, "MYS", "partner", 2025, "THA", "partner", 2025,
  "UGA", "partner", 2025, "UZB", "partner", 2025, "NGA", "partner", 2025,
  "VNM", "partner", 2025
)

## 2.4 Painel país-ano
country_year <- unique(votes[, .(unit, year)]) |>
  merge(vdem, by = c("unit", "year"), all.x = TRUE)
country_year[, `:=`(
  regime     = regime_label(v2x_regime),
  status     = dev_status(unit, year, "historical"),
  status_cur = dev_status(unit, year, "current")
)]
country_year[, `:=`(
  category     = make_category(v2x_regime, status),
  category_cur = make_category(v2x_regime, status_cur),
  brics_fixed  = unit %in% brics$unit,
  brics_tv     = unit %in% brics$unit &
                 year >= brics$entry[match(unit, brics$unit)]
)]

votes <- merge(
  votes,
  country_year[, .(unit, year, regime, category, category_cur, brics_fixed)],
  by = c("unit", "year"), all.x = TRUE
)

##############################################################################
# 3. Famílias de resoluções --------------------------------------------------
##############################################################################
# Títulos normalizados (caixa, pontuação, dígitos, grafias britânicas) e
# agrupados por distância de Jaccard entre trigramas de caracteres.
#  - d < AUTO_JAC: fusão automática;
#  - AUTO_JAC <= d < REV_JAC: no artigo, revisão manual. Aqui a decisão é
#    aproximada: os pares são fundidos, exceto quando a fusão juntaria duas
#    famílias distintas da planilha de codificação (que registra o resultado
#    da revisão para todas as famílias candidatas a soberania).

normalize_title <- function(x) {
  x |>
    # sufixo ": resolution / adopted by the General Assembly" e variantes da
    # fonte ("Assemly", "resolultion", "resoultion", "adoped", ponto final,
    # sem dois-pontos, "decision / ...", "submitted by ...")
    str_remove("\\s*:?\\s*(resol\\w*|resoul\\w*|decision)\\s*/.*$") |>
    str_remove("^General\\s*:\\s*") |>
    stringi::stri_trans_general("Latin-ASCII") |>
    str_to_lower() |>
    str_replace_all("[^a-z ]", " ") |>
    str_replace_all("\\b(behavi|fav|lab|hon|neighb|col)our", "\\1or") |>
    str_replace_all("isation", "ization") |>
    str_squish()
}

coding <- read_csv(
  "reference/stage2/paper/coding_snapshot_workshop-2026-10.csv",
  show_col_types = FALSE
)

build_families <- function(titles, anchors) {
  u <- sort(unique(titles))
  d <- stringdist::stringdistmatrix(u, u, method = "jaccard", q = 3)
  idx <- which(upper.tri(d) & d < REV_JAC, arr.ind = TRUE)
  edges <- tibble(i = idx[, 1], j = idx[, 2], d = d[idx]) |> arrange(d)

  # single linkage (union-find) com restrição "cannot-link" entre âncoras
  parent <- seq_along(u)
  anchor <- if_else(u %in% anchors, u, NA_character_)
  find <- function(k) {
    while (parent[k] != k) k <- parent[k]
    k
  }
  for (e in seq_len(nrow(edges))) {
    a <- find(edges$i[e]); b <- find(edges$j[e])
    if (a == b) next
    if (!is.na(anchor[a]) && !is.na(anchor[b])) next
    parent[b] <- a
    if (is.na(anchor[a])) anchor[a] <- anchor[b]
  }
  root <- vapply(seq_along(u), find, integer(1))
  tibble(t = u, root = root, anchor = anchor[root])
}

res_info[, t := normalize_title(title)]
fam_map <- build_families(res_info$t, coding$family)

# rótulo da família: âncora, se houver; senão o título mais frequente
res_info <- merge(res_info, as.data.table(fam_map), by = "t")
res_info[, family := if (any(!is.na(anchor))) anchor[1] else {
  tt <- table(t); names(tt)[which.max(tt)]
}, by = root]
fam_ids <- sort(unique(res_info$family))
res_info[, fam_id := sprintf("F%04d", match(family, fam_ids))]
res_info[, c("t", "root", "anchor") := NULL]

stopifnot(all(coding$family %in% res_info$family))
cat(sprintf(
  "Famílias: %d no total | %s: %d | %s: %d\n",
  uniqueN(res_info$fam_id),
  PERIODS[1], uniqueN(res_info[period == PERIODS[1]]$fam_id),
  PERIODS[2], uniqueN(res_info[period == PERIODS[2]]$fam_id)
))

##############################################################################
# 4. Áreas temáticas (Stage I) -----------------------------------------------
##############################################################################
# Adaptadas de Voeten (Bailey et al. 2017). Dicionário aplicado ao título, ao
# título do item de agenda e aos descritores UNBIS; áreas não excludentes.

issue_dict <- c(
  "Palestine/Middle East" = "palestin|israel|occupied arab|syrian golan|jerusalem|middle east|near east|unrwa|occupied territor",
  "Nuclear weapons"       = "nuclear",
  "Arms control"          = "disarmament|arms|weapon|missile|mines|munition|outer space|military|non-proliferation|armaments",
  "Colonialism"           = "colonial|decoloni|self-governing|trust territor|self-determination|western sahara|new caledonia|tokelau|gibraltar|malvinas|falkland|chagos|french polynesia|american samoa|guam|turks and caicos|anguilla|montserrat|cayman|virgin islands|pitcairn|saint helena|bermuda|puerto rico",
  "Human rights"          = "human rights|torture|racism|racial|xenophobia|death penalty|women|child|refugee|indigenous|freedom of|extrajudicial|disappearance|genocide|religion|belief|discrimination|democracy|elections",
  "Economic development"  = "development|economic|trade|debt|financial|poverty|globalization|commodit|investment|industriali|coercive measures|embargo|agricultur|food security"
)

res_text <- str_to_lower(paste(res_info$title, res_info$agenda_title, res_info$subjects))
res_area <- imap(issue_dict, \(rx, area)
  res_info[str_detect(res_text, rx), .(resolution, area = area)]
) |>
  rbindlist() |>
  rbind(res_info[, .(resolution, area = "All")])
res_area[, area := factor(area, levels = c("All", names(issue_dict)))]

save_tab(res_area[, .N, by = .(area)][order(area)], "stage1_issue_area_counts")

##############################################################################
# 5. Stage I -----------------------------------------------------------------
##############################################################################

## 5.1 Países por categoria e ano (Fig. 1 e A1) -------------------------------
members_year <- country_year |>
  as_tibble() |>
  mutate(category = replace_na(category, "No V-Dem data"),
         regime   = replace_na(regime, "No V-Dem data"))

count_cat <- members_year |>
  count(year, group = category) |>
  bind_rows(members_year |> filter(brics_tv) |> count(year) |> mutate(group = "BRICS+"))
save_tab(count_cat, "fig1_members_by_category")

fig1 <- count_cat |>
  filter(group != "No V-Dem data") |>
  ggplot(aes(year, n, colour = group, linetype = group == "BRICS+")) +
  geom_vline(xintercept = 2008.5, colour = "grey60", linetype = "dashed") +
  geom_line(linewidth = 0.9) +
  scale_colour_manual(values = CAT_COLS, name = NULL) +
  scale_linetype_manual(values = c(`FALSE` = "solid", `TRUE` = "dotted"), guide = "none") +
  labs(x = NULL, y = "Member states")
save_fig(fig1, "fig1_members_by_category")

figA1 <- members_year |>
  count(year, regime) |>
  ggplot(aes(year, n, colour = regime)) +
  geom_vline(xintercept = 2008.5, colour = "grey60", linetype = "dashed") +
  geom_line(linewidth = 0.9) +
  scale_colour_manual(values = c(
    "Closed autocracy" = "#C0392B", "Electoral autocracy" = "#F39C12",
    "Electoral democracy" = "#5DADE2", "Liberal democracy" = "#1F4E79",
    "No V-Dem data" = "grey70"), name = NULL) +
  labs(x = NULL, y = "Member states")
save_fig(figA1, "figA1_members_by_regime")

mean_counts <- count_cat |>
  mutate(period = if_else(year <= 2008, PERIODS[1], PERIODS[2])) |>
  group_by(period, group) |>
  summarise(mean_n = mean(n), .groups = "drop")
save_tab(mean_counts, "stage1_mean_members_by_period")

## 5.2 Tabela A1 -------------------------------------------------------------
tableA1 <- bind_rows(
  res_info |> as_tibble() |> mutate(period = "Total"),
  res_info |> as_tibble()
) |>
  group_by(period) |>
  summarise(
    resolutions = n(),
    families    = n_distinct(fam_id),
    contested   = sum(contested),
    pct_contested = round(100 * mean(contested), 1)
  )
save_tab(tableA1, "tableA1_resolutions")

## 5.3 PCA (Fig. 2 e A2) -----------------------------------------------------
# Matriz país x resolução por período; NA imputado pela média da resolução;
# exclui países que votaram em menos da metade das votações durante sua
# participação; categoria = moda do país no período.

modal <- function(x) {
  x <- x[!is.na(x)]
  if (!length(x)) return(NA_character_)
  names(which.max(table(x)))
}

unit_period <- votes[, .(
  category  = modal(category),
  regime    = modal(regime),
  part      = mean(!is.na(pos))
), by = .(unit, period)]
unit_period[, brics := unit %in% brics$unit]

run_pca <- function(p) {
  keep <- unit_period[period == p & part >= 0.5]$unit
  m <- dcast(votes[period == p & unit %in% keep], unit ~ resolution,
             value.var = "pos", fun.aggregate = \(x) mean(x, na.rm = TRUE),
             fill = NA)
  mat <- as.matrix(m[, -1]); rownames(mat) <- m$unit
  mat[is.nan(mat)] <- NA
  for (j in seq_len(ncol(mat))) {
    mat[is.na(mat[, j]), j] <- mean(mat[, j], na.rm = TRUE)
  }
  mat <- mat[, apply(mat, 2, var) > 0, drop = FALSE]
  pca <- FactoMineR::PCA(mat, scale.unit = TRUE, ncp = 2, graph = FALSE)
  coord <- as_tibble(pca$ind$coord, rownames = "unit") |>
    rename(dim1 = Dim.1, dim2 = Dim.2)
  # orientação como no artigo: EUA no quadrante inferior esquerdo
  usa <- coord |> filter(unit == "USA")
  if (usa$dim1 > 0) coord$dim1 <- -coord$dim1
  if (usa$dim2 > 0) coord$dim2 <- -coord$dim2
  coord |>
    mutate(period = p,
           var1 = pca$eig[1, 2], var2 = pca$eig[2, 2],
           n_res = ncol(mat))
}

pca_coord <- map_dfr(PERIODS, run_pca) |>
  left_join(unit_period, by = c("unit", "period"))
save_tab(pca_coord, "fig2_pca_coordinates")

pca_labels <- c("USA", "ISR", "RUS", "CHN", "BRA", "IND", "ZAF", "KOR", "CHE",
                "CAN", "AUS", "SRB", "ARG", "JPN", "UKR", "MEX", "TUR", "IRN")
pca_facet <- pca_coord |>
  distinct(period, var1, var2) |>
  mutate(lab = sprintf("%s (Dim1 %.1f%%, Dim2 %.1f%%)", period, var1, var2))

plot_pca <- function(colour_var, values) {
  pca_coord |>
    left_join(pca_facet |> select(period, lab), by = "period") |>
    mutate(group = replace_na(.data[[colour_var]], "No V-Dem data")) |>
    ggplot(aes(dim1, dim2)) +
    geom_hline(yintercept = 0, colour = "grey85") +
    geom_vline(xintercept = 0, colour = "grey85") +
    geom_point(aes(fill = group, shape = brics), colour = "white", size = 2.6, stroke = 0.3) +
    ggrepel::geom_text_repel(
      data = \(d) filter(d, unit %in% pca_labels),
      aes(label = unit), size = 2.8, max.overlaps = 30, min.segment.length = 0
    ) +
    facet_wrap(~lab) +
    scale_fill_manual(values = values, name = NULL) +
    scale_shape_manual(values = c(`FALSE` = 21, `TRUE` = 23),
                       labels = c("Non-member", "BRICS+"), name = NULL) +
    guides(fill = guide_legend(override.aes = list(shape = 21, size = 3))) +
    labs(x = "Dimension 1", y = "Dimension 2")
}
save_fig(plot_pca("category", CAT_COLS), "fig2_pca_by_category", w = 11, h = 6)
save_fig(plot_pca("regime", c(
  "Closed autocracy" = "#C0392B", "Electoral autocracy" = "#F39C12",
  "Electoral democracy" = "#5DADE2", "Liberal democracy" = "#1F4E79",
  "No V-Dem data" = "grey70")), "figA2_pca_by_regime", w = 11, h = 6)

## 5.4 Índice de concordância (Fig. 3, 4 e A3) -------------------------------
# Para cada par de países: 1 se votos iguais, 0.5 se um se abstém e o outro
# não, 0 se Yes x No. Média sobre todos os pares entre (ou dentro de) duas
# categorias em cada votação, depois média sobre as votações. Calculado por
# contagens: para grupos G e H, com y, a, n votos Yes/Abstain/No,
#   S = yG*yH + aG*aH + nG*nH + 0.5*(yG*aH + aG*yH + nG*aH + aG*nH)
# descontando os pares de um país consigo mesmo quando os grupos se
# sobrepõem (BRICS+ é atributo adicional, não categoria).

agreement_table <- function(group_var, groups) {
  v <- votes[!is.na(pos)]
  memb <- map(groups, \(g) {
    if (g == "BRICS+") v$brics_fixed else v[[group_var]] %in% g
  }) |> set_names(groups)

  cnt <- function(sel) {
    v[sel, .(y = sum(pos == 1), a = sum(pos == 0.5), n = sum(pos == 0)),
      by = resolution]
  }
  counts <- map(memb, cnt)

  pairs <- expand_grid(g1 = groups, g2 = groups) |>
    filter(match(g1, groups) <= match(g2, groups))

  map2_dfr(pairs$g1, pairs$g2, \(g1, g2) {
    A <- counts[[g1]]; B <- counts[[g2]]
    o <- cnt(memb[[g1]] & memb[[g2]])
    x <- merge(A, B, by = "resolution", suffixes = c("1", "2")) |>
      merge(o, by = "resolution", all.x = TRUE)
    x[is.na(y), `:=`(y = 0L, a = 0L, n = 0L)]
    x[, S := y1 * y2 + a1 * a2 + n1 * n2 +
            0.5 * (y1 * a2 + a1 * y2 + n1 * a2 + a1 * n2) - (y + a + n)]
    x[, P := (y1 + a1 + n1) * (y2 + a2 + n2) - (y + a + n)]
    x <- x[P > 0, .(resolution, agree = S / P)]
    tibble(g1 = g1, g2 = g2, x = list(x))
  }) |>
    mutate(x = map(x, \(d) merge(d, res_area, by = "resolution") |>
                     merge(res_info[, .(resolution, period)], by = "resolution"))) |>
    unnest(x) |>
    (\(d) bind_rows(d, mutate(d, period = "1991-2025")))() |>
    group_by(area, period, g1, g2) |>
    summarise(agreement = mean(agree), n_votes = n(), .groups = "drop")
}

agree_cat <- agreement_table("category", c(CATS, "BRICS+"))
save_tab(agree_cat, "fig3_fig4_agreement_by_category")

agree_reg <- agreement_table("regime", c("Liberal democracy", "Electoral democracy",
                                         "Electoral autocracy", "Closed autocracy"))
save_tab(agree_reg, "figA3_agreement_by_regime")

plot_agreement <- function(d, groups, areas = "All") {
  short <- c("Developing democracy" = "Developing dem.", "Developed democracy" = "Developed dem.",
             "Autocracy" = "Autocracies", "BRICS+" = "BRICS+",
             "Liberal democracy" = "Liberal dem.", "Electoral democracy" = "Electoral dem.",
             "Electoral autocracy" = "Electoral aut.", "Closed autocracy" = "Closed aut.")
  d <- d |> filter(area %in% areas)
  bind_rows(d, d |> rename(g1 = g2, g2 = g1)) |>
    distinct() |>
    mutate(g1 = factor(short[g1], short[groups]),
           g2 = factor(short[g2], rev(short[groups])),
           period = factor(period, c(PERIODS, "1991-2025"))) |>
    ggplot(aes(g1, g2, fill = agreement)) +
    geom_tile(colour = "white") +
    geom_text(aes(label = sprintf("%.2f", agreement)), size = 2.8) +
    scale_fill_distiller(palette = "RdYlBu", direction = 1, limits = c(0.5, 1),
                         oob = scales::squish, name = "Agreement") +
    facet_grid(if (length(areas) > 1) area ~ period else ~period) +
    labs(x = NULL, y = NULL) +
    theme(axis.text.x = element_text(angle = 35, hjust = 1), panel.grid = element_blank())
}
save_fig(plot_agreement(agree_cat, c(CATS, "BRICS+")), "fig3_agreement_by_category", w = 11, h = 4.5)
save_fig(plot_agreement(agree_cat |> filter(period != "1991-2025"), c(CATS, "BRICS+"),
                        names(issue_dict)), "fig4_agreement_by_issue", w = 8, h = 14)
save_fig(plot_agreement(agree_reg, c("Liberal democracy", "Electoral democracy",
                                     "Electoral autocracy", "Closed autocracy")),
         "figA3_agreement_by_regime", w = 11, h = 4.5)

##############################################################################
# 6. Medidas por votação e por família ---------------------------------------
##############################################################################
# Gap = média(developing dem.) - média(developed dem.) em cada resolução;
# médias por família dentro de cada período (cada família tem o mesmo peso).

vote_level <- function(cat_var = "category") {
  v <- votes[!is.na(pos) & !is.na(get(cat_var))]
  v[, cat := get(cat_var)]
  g <- dcast(
    v[, .(m = mean(pos), s = sd(pos), n = .N), by = .(resolution, cat)],
    resolution ~ cat, value.var = c("m", "s", "n")
  )
  setnames(g, \(x) x |>
             str_replace("_Developing democracy", "_dev") |>
             str_replace("_Developed democracy", "_ddm") |>
             str_replace("_Autocracy", "_aut"))
  # eta^2: parcela da variância entre democracias explicada pela categoria
  eta <- v[cat != "Autocracy", {
    tot <- sum((pos - mean(pos))^2)
    btw <- sum(tapply(pos, cat, \(z) length(z) * (mean(z) - mean(pos))^2))
    .(eta2 = if (tot > 0) btw / tot else NA_real_)
  }, by = resolution]
  out <- merge(g, eta, by = "resolution", all.x = TRUE) |>
    merge(res_info[, .(resolution, period, fam_id, family, contested)], by = "resolution")
  out[, `:=`(
    gap        = m_dev - m_ddm,
    abs_gap    = abs(m_dev - m_ddm),
    dev_aut    = abs(m_dev - m_aut),
    ddm_aut    = abs(m_ddm - m_aut),
    opposed    = as.numeric((m_dev - 0.5) * (m_ddm - 0.5) < 0),
    aut_closer = as.numeric(abs(m_dev - m_aut) < abs(m_dev - m_ddm))
  )]
  out[!is.na(m_dev) & !is.na(m_ddm)]
}

METRICS <- c("gap", "abs_gap", "dev_aut", "ddm_aut", "opposed", "aut_closer",
             "contested", "m_dev", "m_ddm", "m_aut", "s_dev", "s_ddm", "s_aut", "eta2")

family_level <- function(vl, extra_by = NULL) {
  pooled <- copy(vl)[, period := "1991-2025"]
  rbind(vl, pooled)[, c(
    list(n_votes = .N),
    lapply(.SD, \(z) mean(z, na.rm = TRUE))
  ), by = c("period", "fam_id", "family", extra_by), .SDcols = METRICS]
}

votes_vl <- vote_level("category")
fam_pl   <- family_level(votes_vl)

## Bootstrap sobre famílias
boot_idx <- function(n) matrix(sample.int(n, n * N_BOOT, replace = TRUE), N_BOOT)
boot_mean <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) < 2) return(matrix(mean(x), N_BOOT))
  rowMeans(matrix(x[boot_idx(length(x))], N_BOOT))
}
ci <- function(est, draws) {
  q <- if (all(is.na(draws)) || var(draws) == 0) c(NA, NA) else
    quantile(draws, c(0.025, 0.975), na.rm = TRUE, names = FALSE)
  tibble(value = est, lo = q[1], hi = q[2])
}
fmt_ci <- function(v, lo, hi) {
  if_else(is.na(lo), sprintf("%.2f", v), sprintf("%.2f [%.2f, %.2f]", v, lo, hi))
}

## Stage I: gaps por área temática (média familiar)
stage1_gaps <- res_area[area %in% levels(area)] |>
  merge(votes_vl, by = "resolution", allow.cartesian = TRUE) |>
  (\(d) rbind(d, copy(d)[, period := "1991-2025"]))() |>
  (\(d) d[, lapply(.SD, \(z) mean(z, na.rm = TRUE)),
          by = .(area, period, fam_id), .SDcols = METRICS])() |>
  as_tibble() |>
  group_by(area, period) |>
  summarise(
    n_families = n(),
    across(c(gap, abs_gap, dev_aut, ddm_aut, s_dev, s_ddm, s_aut, eta2),
           \(z) mean(z, na.rm = TRUE)),
    .groups = "drop"
  )
save_tab(stage1_gaps, "stage1_gaps_by_issue_area")

##############################################################################
# 7. Stage II: soberania -----------------------------------------------------
##############################################################################

## 7.1 Definições do conjunto de soberania
fam_coding <- res_info |>
  distinct(fam_id, family) |>
  as_tibble() |>
  left_join(coding |> select(-family_id), by = "family") |>
  mutate(
    include = replace_na(include, 0),
    placebo = replace_na(placebo, 0),
    block   = replace_na(block, "")
  )

keyword_rx <- paste(
  "sovereign", "territorial integrity", "non.?interference", "non.?intervention",
  "internal affairs", "self.?determination", "coercive", "embargo", "mercenar",
  "aggression", "annex", "occupied", "occupation", "foreign military bases",
  "use of force", "unilateral", "integrity of", "permanent sovereignty",
  sep = "|"
)

definitions <- list(
  main         = with(fam_coding, include == 1 & !block %in% c("palestine", "decolonization")),
  core         = with(fam_coding, include == 1 & !block %in% c("palestine", "decolonization") &
                                  tier %in% "core"),
  with_pal     = with(fam_coding, include == 1 & block != "decolonization"),
  with_decol   = with(fam_coding, include == 1 & block != "palestine"),
  all_blocks   = with(fam_coding, include == 1),
  keyword_only = str_detect(fam_coding$family, keyword_rx) & fam_coding$placebo == 0
) |>
  map(\(sel) fam_coding$fam_id[sel])
def_labels <- c(main = "Main", core = "Core only", with_pal = "Main + Palestine",
                with_decol = "Main + decolonization", all_blocks = "All blocks",
                keyword_only = "Keyword only")
placebo_ids <- fam_coding$fam_id[fam_coding$placebo == 1]

set_sizes <- imap_dfr(definitions, \(ids, d) tibble(
  definition = d,
  n_families = length(ids),
  n_votes    = sum(res_info$fam_id %in% ids)
))
save_tab(set_sizes, "table_set_sizes")

assign_set <- function(fam_id, ids) {
  case_when(fam_id %in% ids         ~ "Sovereignty",
            fam_id %in% placebo_ids ~ "Placebo",
            TRUE                    ~ "Other")
}

## 7.2 Níveis por conjunto (Tabela 2, Fig. 5) e excesso (Tabela 1, Fig. 6)
level_metrics <- c("gap", "abs_gap", "dev_aut", "ddm_aut", "opposed", "aut_closer", "contested")

stage2_levels <- function(fp) {
  imap_dfr(definitions, \(ids, d) {
    fp |>
      as_tibble() |>
      mutate(set = assign_set(fam_id, ids)) |>
      pivot_longer(all_of(level_metrics), names_to = "metric") |>
      group_by(period, set, metric) |>
      summarise(
        n_families = n(), n_votes = sum(n_votes),
        draws = list(boot_mean(value)), est = mean(value, na.rm = TRUE),
        .groups = "drop"
      ) |>
      mutate(definition = d)
  })
}

stage2_differences <- function(lv) {
  lv |>
    select(definition, period, set, metric, n_families, draws, est) |>
    pivot_wider(names_from = set, values_from = c(n_families, draws, est)) |>
    rowwise() |>
    mutate(
      `Sovereignty - Other`   = list(ci(est_Sovereignty - est_Other, draws_Sovereignty - draws_Other)),
      `Sovereignty - Placebo` = list(ci(est_Sovereignty - est_Placebo, draws_Sovereignty - draws_Placebo)),
      d_other   = list(draws_Sovereignty - draws_Other),
      d_placebo = list(draws_Sovereignty - draws_Placebo)
    ) |>
    ungroup()
}

levels_main <- stage2_levels(fam_pl)
diffs_main  <- stage2_differences(levels_main)

tab_levels <- levels_main |>
  rowwise() |>
  mutate(ci(est, draws)) |>
  ungroup() |>
  select(definition, period, set, metric, n_families, n_votes, value, lo, hi)
save_tab(tab_levels, "table_sov_levels")

tab_diffs <- diffs_main |>
  select(definition, period, metric, n_sov = n_families_Sovereignty,
         n_ref_other = n_families_Other, `Sovereignty - Other`, `Sovereignty - Placebo`) |>
  pivot_longer(starts_with("Sovereignty"), names_to = "comparison") |>
  unnest(value) |>
  rename(diff = value)
save_tab(tab_diffs, "table_sov_differences")

# mudança entre períodos do excesso de gap (2009-2025 menos 1991-2008)
tab_change <- diffs_main |>
  filter(period %in% PERIODS) |>
  select(definition, period, metric, d_other) |>
  pivot_wider(names_from = period, values_from = d_other) |>
  rowwise() |>
  mutate(ci(mean(.data[[PERIODS[2]]]) - mean(.data[[PERIODS[1]]]),
            .data[[PERIODS[2]]] - .data[[PERIODS[1]]])) |>
  ungroup() |>
  select(definition, metric, change = value, lo, hi)
save_tab(tab_change, "table_sov_period_change")

# Tabela 1 do relatório de workshop: excesso de gap por definição
table1 <- tab_diffs |>
  filter(metric == "abs_gap", comparison == "Sovereignty - Other", period %in% PERIODS) |>
  select(definition, period, n_sov, diff, lo, hi) |>
  mutate(txt = fmt_ci(diff, lo, hi)) |>
  select(-diff, -lo, -hi) |>
  pivot_wider(names_from = period, values_from = c(n_sov, txt)) |>
  left_join(tab_change |> filter(metric == "abs_gap") |>
              transmute(definition, change = fmt_ci(change, lo, hi)), by = "definition") |>
  mutate(definition = def_labels[definition])
save_tab(table1, "table1_divergence_by_definition")

table2 <- tab_levels |>
  filter(definition == "main", period %in% PERIODS,
         metric %in% c("abs_gap", "gap", "opposed", "contested")) |>
  mutate(txt = fmt_ci(value, lo, hi)) |>
  select(set, period, n_families, metric, txt) |>
  pivot_wider(names_from = metric, values_from = txt) |>
  arrange(set, period)
save_tab(table2, "table2_levels_main")

fig5 <- tab_levels |>
  filter(definition == "main", metric == "abs_gap", period %in% PERIODS) |>
  mutate(set = factor(set, c("Sovereignty", "Other", "Placebo"),
                      c("Sovereignty", "Other families", "North-South placebo"))) |>
  ggplot(aes(period, value, colour = set)) +
  geom_pointrange(aes(ymin = lo, ymax = hi), position = position_dodge(0.4)) +
  scale_colour_manual(values = c("#7B3294", "grey50", "#E08214"), name = NULL) +
  labs(x = NULL, y = "Unsigned gap |developing - developed democracies|")
save_fig(fig5, "fig5_gap_by_set", w = 7, h = 5)

fig6 <- tab_diffs |>
  filter(metric == "abs_gap", comparison == "Sovereignty - Other", period %in% PERIODS) |>
  mutate(definition = factor(def_labels[definition], rev(def_labels))) |>
  ggplot(aes(diff, definition, colour = period)) +
  geom_vline(xintercept = 0, colour = "grey50", linetype = "dashed") +
  geom_pointrange(aes(xmin = lo, xmax = hi), position = position_dodge(0.5)) +
  scale_colour_manual(values = c("#2C7BB6", "#C0392B"), name = NULL) +
  labs(x = "Excess gap (sovereignty minus other families)", y = NULL)
save_fig(fig6, "fig6_robustness_definitions", w = 7, h = 5)

## 7.3 Tipos: shield / claim / scrutiny (Tabela 3, Fig. 7) --------------------
# Posição protetora da soberania: Yes em shield e claim; No/Abstain em
# scrutiny (1 - posição). Todas as famílias incluídas (todos os blocos).
included <- fam_coding |> filter(include == 1)

fam_dir <- fam_pl |>
  as_tibble() |>
  inner_join(included |> select(fam_id, direction, dimension, violator, block, tier),
             by = "fam_id") |>
  mutate(
    prot_dev = if_else(direction == "scrutiny", 1 - m_dev, m_dev),
    prot_ddm = if_else(direction == "scrutiny", 1 - m_ddm, m_ddm),
    prot_aut = if_else(direction == "scrutiny", 1 - m_aut, m_aut)
  )

table3 <- fam_dir |>
  filter(period %in% PERIODS) |>
  group_by(direction, period) |>
  summarise(
    n_families = n(),
    ci(mean(abs_gap), boot_mean(abs_gap)) |> rename_with(~ paste0("abs_gap_", .x)),
    ci(mean(prot_dev), boot_mean(prot_dev)) |> rename_with(~ paste0("prot_dev_", .x)),
    prot_ddm = mean(prot_ddm), prot_aut = mean(prot_aut, na.rm = TRUE),
    .groups = "drop"
  )
save_tab(table3, "table3_direction")

fig7 <- table3 |>
  select(direction, period, prot_dev = prot_dev_value, prot_ddm, prot_aut) |>
  pivot_longer(starts_with("prot"), names_to = "category") |>
  mutate(category = factor(category, c("prot_dev", "prot_ddm", "prot_aut"), CATS),
         direction = str_to_title(direction)) |>
  ggplot(aes(value, period, colour = category)) +
  geom_line(aes(group = period), colour = "grey75") +
  geom_point(size = 3) +
  facet_wrap(~direction, ncol = 1) +
  scale_colour_manual(values = CAT_COLS, name = NULL) +
  scale_x_continuous(limits = c(0, 1)) +
  labs(x = "Mean sovereignty-protective position", y = NULL)
save_fig(fig7, "fig7_direction_positions", w = 7, h = 5.5)

## 7.4 Claims por violador (Tabela 4, Fig. 8) ---------------------------------
table4 <- fam_dir |>
  filter(direction == "claim", period %in% PERIODS) |>
  group_by(period, violator) |>
  summarise(
    n_families = n(),
    yes_dev = mean(m_dev), yes_ddm = mean(m_ddm), yes_aut = mean(m_aut, na.rm = TRUE),
    ci(mean(gap), boot_mean(gap)) |> rename_with(~ paste0("dev_minus_ddm_", .x)),
    .groups = "drop"
  ) |>
  arrange(period, desc(n_families))
save_tab(table4, "table4_claims_by_violator")

fig8 <- table4 |>
  filter(n_families >= 4) |>
  pivot_longer(c(yes_dev, yes_ddm, yes_aut), names_to = "category") |>
  mutate(category = factor(category, c("yes_dev", "yes_ddm", "yes_aut"), CATS),
         violator = fct_reorder(violator, n_families)) |>
  ggplot(aes(value, violator, colour = category)) +
  geom_line(aes(group = violator), colour = "grey75") +
  geom_point(size = 3) +
  facet_wrap(~period) +
  scale_colour_manual(values = CAT_COLS, name = NULL) +
  labs(x = "Mean support for the claim (Yes = 1)", y = "Violator named")
save_fig(fig8, "fig8_claims_by_violator", w = 8, h = 4.5)

## 7.5 Dimensões (Tabela 5), definição principal -----------------------------
table5 <- fam_dir |>
  filter(fam_id %in% definitions$main, period %in% PERIODS) |>
  group_by(dimension, period) |>
  summarise(
    n_families = n(),
    ci(mean(abs_gap), boot_mean(abs_gap)),
    pct_opposed = round(100 * mean(opposed)),
    .groups = "drop"
  ) |>
  mutate(abs_gap = fmt_ci(value, lo, hi)) |>
  select(dimension, period, n_families, abs_gap, pct_opposed) |>
  arrange(period, dimension)
save_tab(table5, "table5_dimension_main")

## 7.6 BRICS+ vs. não membros de tamanho equivalente (Tabela 6, Fig. 9) -------
# Por votação: BRICS+ (lista fixa de 2026) comparado com sorteios de não
# membros da mesma categoria e do mesmo tamanho (N_DRAWS sorteios).
#  - Gap com developed dem.: |média(BRICS+ dem.) - média(developed dem.)|
#    e |média(BRICS+ aut.) - média(developed dem.)|;
#  - distância dem.-aut. dentro do grupo;
#  - dispersão (DP) das posições dentro do grupo.
# Developed democracies de referência excluem membros do BRICS+.

brics_vote <- function(d) {
  ref  <- d$pos[d$category == "Developed democracy" & !d$brics_fixed]
  m_ref <- mean(ref)
  bd <- d$pos[d$brics_fixed & d$category == "Developing democracy"]
  ba <- d$pos[d$brics_fixed & d$category == "Autocracy"]
  pd <- d$pos[!d$brics_fixed & d$category == "Developing democracy"]
  pa <- d$pos[!d$brics_fixed & d$category == "Autocracy"]
  kd <- length(bd); ka <- length(ba)
  if (!length(ref) || kd == 0 || ka == 0 || length(pd) < kd || length(pa) < ka) return(NULL)
  draws <- replicate(N_DRAWS, {
    sd_ <- pd[sample.int(length(pd), kd)]; sa_ <- pa[sample.int(length(pa), ka)]
    c(abs(mean(sd_) - m_ref), abs(mean(sa_) - m_ref),
      abs(mean(sd_) - mean(sa_)), sd(c(sd_, sa_)))
  })
  cm <- rowMeans(draws)
  data.table(
    measure = c("Gap with developed dem.: BRICS+ dem. vs matched non-member dem.",
                "Gap with developed dem.: BRICS+ aut. vs matched non-member aut.",
                "Dem.-aut. distance: inside BRICS+ vs matched non-members",
                "Spread inside the group: BRICS+ vs matched non-members"),
    brics = c(abs(mean(bd) - m_ref), abs(mean(ba) - m_ref),
              abs(mean(bd) - mean(ba)), sd(c(bd, ba))),
    comparison = cm
  )
}

brics_vl <- votes[!is.na(pos) & !is.na(category),
                  brics_vote(.SD), by = resolution,
                  .SDcols = c("pos", "category", "brics_fixed")] |>
  merge(res_info[, .(resolution, period, fam_id)], by = "resolution")
brics_fam <- brics_vl[, .(brics = mean(brics), comparison = mean(comparison)),
                      by = .(measure, period, fam_id)]

table6 <- brics_fam |>
  as_tibble() |>
  mutate(set = assign_set(fam_id, definitions$main), diff = brics - comparison) |>
  group_by(measure, set, period) |>
  summarise(
    n_families = n(), brics = mean(brics), comparison = mean(comparison),
    ci(mean(diff), boot_mean(diff)),
    .groups = "drop"
  ) |>
  rename(difference = value)
save_tab(table6, "table6_brics")

fig9 <- table6 |>
  mutate(measure = str_wrap(measure, 40),
         set = factor(set, c("Sovereignty", "Other", "Placebo"))) |>
  ggplot(aes(difference, set, colour = period)) +
  geom_vline(xintercept = 0, colour = "grey50", linetype = "dashed") +
  geom_pointrange(aes(xmin = lo, xmax = hi), position = position_dodge(0.5)) +
  facet_wrap(~measure, ncol = 2) +
  scale_colour_manual(values = c("#2C7BB6", "#C0392B"), name = NULL) +
  labs(x = "BRICS+ minus size-matched non-members", y = NULL)
save_fig(fig9, "fig9_brics", w = 9, h = 6)

##############################################################################
# 8. Robustez: classificação UNCTAD atual em todos os anos -------------------
##############################################################################
votes_vl_cur <- vote_level("category_cur")
fam_pl_cur   <- family_level(votes_vl_cur)
levels_cur   <- stage2_levels(fam_pl_cur)

tab_robust <- stage2_differences(levels_cur) |>
  filter(metric == "abs_gap") |>
  select(definition, period, `Sovereignty - Other`) |>
  unnest(`Sovereignty - Other`) |>
  mutate(classification = "UNCTAD current (all years)") |>
  bind_rows(tab_diffs |>
              filter(metric == "abs_gap", comparison == "Sovereignty - Other") |>
              transmute(definition, period, value = diff, lo, hi,
                        classification = "UNCTAD historical"))
save_tab(tab_robust, "table_robustness_unctad_current")

##############################################################################
# 9. Comparação com os resultados do artigo ----------------------------------
##############################################################################
ref_dir <- "reference/stage2"

cmp_levels <- read_csv(file.path(ref_dir, "table_sov_levels.csv"), show_col_types = FALSE) |>
  select(definition, period, set, metric, n_fam_paper = n_families, paper = value) |>
  inner_join(tab_levels |> select(definition, period, set, metric,
                                  n_fam_new = n_families, new = value),
             by = c("definition", "period", "set", "metric")) |>
  mutate(diff = new - paper)

cmp_excess <- read_csv(file.path(ref_dir, "table_sov_differences.csv"), show_col_types = FALSE) |>
  filter(metric == "abs_gap", comparison == "Sovereignty - Other") |>
  select(definition, period, paper = diff, paper_lo = lo, paper_hi = hi) |>
  inner_join(tab_diffs |> filter(metric == "abs_gap", comparison == "Sovereignty - Other") |>
               select(definition, period, new = diff, new_lo = lo, new_hi = hi),
             by = c("definition", "period")) |>
  mutate(diff = new - paper)

cmp_claims <- read_csv(file.path(ref_dir, "table_sov_claims_by_violator.csv"), show_col_types = FALSE) |>
  select(period, violator, n_paper = n_families, paper_dev = yes_dev,
         paper_ddm = yes_ddm, paper_aut = yes_aut) |>
  inner_join(table4 |> select(period, violator, n_new = n_families,
                              new_dev = yes_dev, new_ddm = yes_ddm, new_aut = yes_aut),
             by = c("period", "violator"))

cmp_direction <- read_csv(file.path(ref_dir, "table_sov_direction.csv"), show_col_types = FALSE) |>
  filter(families == "all included") |>
  select(period, direction, n_paper = n_families, paper_abs_gap = abs_gap,
         paper_dev = prot_dev, paper_ddm = prot_ddm, paper_aut = prot_aut) |>
  inner_join(table3 |> select(period, direction, n_new = n_families,
                              new_abs_gap = abs_gap_value, new_dev = prot_dev_value,
                              new_ddm = prot_ddm, new_aut = prot_aut),
             by = c("period", "direction"))

# Valores do texto do Stage I
get_agree <- function(a, b, p, area_ = "All") {
  agree_cat |>
    filter(area == area_, period == p,
           (g1 == a & g2 == b) | (g1 == b & g2 == a)) |>
    pull(agreement)
}
mc <- \(p, g) mean_counts$mean_n[mean_counts$period == p & mean_counts$group == g]
cmp_stage1 <- tribble(
  ~quantity,                                         ~paper, ~new,
  "Resolutions 1991-2025",                            2876,  nrow(res_info),
  "Recorded country-votes",                           491041, sum(!is.na(votes$pos)),
  "Families 1991-2025 (Table A1)",                    578,   uniqueN(res_info$fam_id),
  "Contested resolutions (>=10 No)",                  716,   sum(res_info$contested),
  "Mean developing dem. per year, 1991-2008",         45.2,  mc(PERIODS[1], "Developing democracy"),
  "Mean developed dem. per year, 1991-2008",          36.6,  mc(PERIODS[1], "Developed democracy"),
  "Mean autocracies per year, 1991-2008",             86.2,  mc(PERIODS[1], "Autocracy"),
  "Mean developing dem. per year, 2009-2025",         48.6,  mc(PERIODS[2], "Developing democracy"),
  "Mean developed dem. per year, 2009-2025",          41.3,  mc(PERIODS[2], "Developed democracy"),
  "Mean autocracies per year, 2009-2025",             82.0,  mc(PERIODS[2], "Autocracy"),
  "Agreement dev.-developed dem., 1991-2008",         0.74,  get_agree(CATS[1], CATS[2], PERIODS[1]),
  "Agreement dev.-developed dem., 2009-2025",         0.70,  get_agree(CATS[1], CATS[2], PERIODS[2]),
  "Agreement developed dem.-autocracies, 2009-2025",  0.67,  get_agree(CATS[2], CATS[3], PERIODS[2]),
  "Agreement developed dem.-BRICS+, 2009-2025",       0.65,  get_agree(CATS[2], "BRICS+", PERIODS[2]),
  "Agreement within developing dem., 2009-2025",      0.93,  get_agree(CATS[1], CATS[1], PERIODS[2]),
  "Agreement dev.-developed dem., Colonialism, 2009-2025", 0.72,
    get_agree(CATS[1], CATS[2], PERIODS[2], "Colonialism"),
  "Agreement dev.-developed dem., Palestine/ME, 2009-2025", 0.81,
    get_agree(CATS[1], CATS[2], PERIODS[2], "Palestine/Middle East"),
  "Agreement dev. dem.-autocracies, Human rights, 2009-2025", 0.85,
    get_agree(CATS[1], CATS[3], PERIODS[2], "Human rights")
) |>
  mutate(diff = new - paper)

save_tab(cmp_stage1,    "comparison_stage1")
save_tab(cmp_levels,    "comparison_sov_levels")
save_tab(cmp_excess,    "comparison_sov_excess_gap")
save_tab(cmp_direction, "comparison_direction")
save_tab(cmp_claims,    "comparison_claims")

options(width = 160, pillar.sigfig = 3)
cat("\n== Stage I: artigo vs. replicação ==\n");                  print(cmp_stage1, n = Inf)
cat("\n== Stage II, definição principal, níveis ==\n")
print(cmp_levels |> filter(definition == "main", metric %in% c("abs_gap", "gap")), n = Inf)
cat("\n== Excesso de gap (soberania - outras) ==\n");             print(cmp_excess, n = Inf)
cat("\n== Tipos de resolução ==\n");                              print(cmp_direction, n = Inf)
cat("\n== Claims por violador ==\n");                             print(cmp_claims, n = Inf)
cat(sprintf("\nMaior diferença absoluta em níveis (abs_gap, todas as definições): %.3f\n",
            max(abs(cmp_levels$diff[cmp_levels$metric == "abs_gap"]), na.rm = TRUE)))
