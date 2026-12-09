# Script for analysis of old/new AI bathymetry comparison
# Code managed and updated by Rebecca Howard

library(gapindex)
library(dplyr)
library(tidyr)
library(sf)
library(data.table)
library(ggplot2)
library(forcats)
library(akgfmaps)
library(patchwork)
library(officer)
library(rvg)
library(ggpattern)

## Connect to Oracle
channel <- gapindex::get_connected()

## Load report species list and complex definitions
ai_spp_list <- read.csv(here::here("analysis/ai_analysis_2030/data", "ai_report_specieslist.csv"))
complex_lookup <- read.csv(here::here("analysis/ai_analysis_2030/data", "complex_lookup.csv"))

## Extract individual species codes and complex constituent species codes for AI
single_spp <- ai_spp_list |>
  filter(report == 1, !is.na(as.numeric(species_code))) |>
  pull(species_code) |>
  as.numeric()

complex_spp <- complex_lookup |>
  filter(
    region == "AI",
    complex %in% (ai_spp_list |> filter(report == 1, is.na(as.numeric(species_code))) |> pull(species_code))
  ) |>
  pull(species_code) |>
  as.numeric()

report_spp_codes <- sort(unique(c(single_spp, complex_spp)))

## Pull data from 1991-2026 for all report species & complex constituents (69 species)
gapindex_data <- gapindex::get_data(
  year_set = c(1991:2026),
  survey_set = "AI",
  spp_codes = report_spp_codes,
  haul_type = 3,
  abundance_haul = "Y",
  pull_lengths = FALSE,
  channel = channel)

## Pull new strata
ai_strata_2030 <-
  sf::st_read(
    dsn = here::here("analysis/ai_analysis_2030/data", "ai_strata_2030.gpkg")
  ) |>
  dplyr::mutate(AREA_TYPE = "STRATUM") 

## Fill in zeros and calculate CPUE
cpue <- gapindex::calc_cpue(gapdata = gapindex_data)

## Calculate stratum-level biomass, population abundance, mean CPUE and 
## associated variances
biomass_stratum <- gapindex::calc_biomass_stratum(
  gapdata = gapindex_data,
  cpue = cpue)

## Calculate aggregated biomass and population abundance across subareas,
## management areas, and regions
biomass_subareas <- gapindex::calc_biomass_subarea(
  gapdata = gapindex_data,
  biomass_stratum = biomass_stratum)


##  Calculate area added to the AI footprint from Unimak - from Zack

## Original 1984 Design Year GOA survey footprint
goa_footprint_1984 <-
  akgfmaps::get_base_layers(select.region = "goa",
                            design.year = 1984,
                            set.crs = "EPSG:3338")$survey.area
## Import SBS Strata
sbs_strata <-
  sf::st_read(dsn = here::here("analysis/ai_analysis_2030/data", "ai_strata_2030.gpkg")) |>
  subset(subset = grepl(pattern = "Southern Bering Sea", x = DESCRIPTION))

## Trim
sbs_strata_trimmed <-
    sf::st_difference(x = sbs_strata, y = goa_footprint_1984)
sbs_strata_trimmed$AREA_KM2 <- sf::st_area(sbs_strata_trimmed) |> as.numeric() / 1e6

## Merge and Compare
merge(x = sbs_strata[, c("AREA_ID", "AREA_KM2")] |> sf::st_drop_geometry(),
      y = sbs_strata_trimmed[, c("AREA_ID", "AREA_KM2")] |> sf::st_drop_geometry(),
      by = "AREA_ID", suffixes = c("_ORIG", "_TRIMMED")) |>
  transform(DIFF = round(AREA_KM2_ORIG - AREA_KM2_TRIMMED, 4))

# AREA_ID AREA_KM2_ORIG AREA_KM2_TRIMMED     DIFF
# 1   711     1561.9121              1561.8940                           0.0181
# 2   712      658.5140               658.4259                           0.0881
# 3   721     2875.6636              2393.1103                           482.5532
# 4   722     1609.3806              1229.0588                           380.3218
# 5   793      560.6589               560.5745                           0.0844
# 6   794     1047.2741              1047.2782                           -0.0041

## -------------------------------------------------------------------------
## 1. Footprint comparison (2026 vs. 2030 design)
## -------------------------------------------------------------------------

## Stratum-level area comparison
strata_comparison <- gapindex_data$strata |>
  as_tibble() |>
  select(STRATUM, AREA_NAME, DESCRIPTION, AREA_KM2_2026 = AREA_KM2) |>
  left_join(
    gapindex_data$subarea |>
      as_tibble() |>
      filter(AREA_TYPE == "INPFC") |>
      select(AREA_ID, SUBAREA = AREA_NAME) |>
      inner_join(
        as_tibble(gapindex_data$stratum_groups) |> select(AREA_ID, STRATUM),
        by = "AREA_ID"
      ) |>
      select(STRATUM, SUBAREA),
    by = "STRATUM"
  ) |>
  left_join(
    ai_strata_2030 |>
      sf::st_drop_geometry() |>
      select(
        STRATUM = AREA_ID,
        DEPTH_MIN_M,
        DEPTH_MAX_M,
        AREA_KM2_2030 = AREA_KM2
      ),
    by = "STRATUM"
  ) |>
  mutate(
    SUBAREA = factor(
      SUBAREA,
      levels = c(
        "Western Aleutians",
        "Central Aleutians",
        "Eastern Aleutians",
        "Southern Bering Sea"
      )
    ),
    DEPTH_RANGE = factor(
      paste0(DEPTH_MIN_M, "-", DEPTH_MAX_M, " m"),
      levels = c("1-100 m", "101-200 m", "201-300 m", "301-500 m")
    ),
    STRATUM_LABEL = paste0(STRATUM, " (", AREA_NAME, ")"),
    DIFF_KM2 = AREA_KM2_2030 - AREA_KM2_2026,
    PCT_CHANGE = 100 * DIFF_KM2 / AREA_KM2_2026
  )

## Subarea, depth range, and total region area comparison
subarea_comparison <- gapindex_data$subarea |>
  as_tibble() |>
  select(AREA_TYPE, AREA_ID, AREA_NAME, DESCRIPTION) |>
  inner_join(as_tibble(gapindex_data$stratum_groups), by = "AREA_ID") |>
  inner_join(
    strata_comparison |> select(STRATUM, AREA_KM2_2026, AREA_KM2_2030),
    by = "STRATUM"
  ) |>
  group_by(AREA_TYPE, AREA_ID, AREA_NAME, DESCRIPTION) |>
  summarise(
    N_STRATA = n(),
    AREA_KM2_2026 = sum(AREA_KM2_2026),
    AREA_KM2_2030 = sum(AREA_KM2_2030),
    DIFF_KM2 = AREA_KM2_2030 - AREA_KM2_2026,
    PCT_CHANGE = 100 * DIFF_KM2 / AREA_KM2_2026,
    .groups = "drop"
  )

## -------------------------------------------------------------------------
## 2. 2030 biomass comparison workflow
## -------------------------------------------------------------------------

gapindex_data_2030 <- data.table::copy(gapindex_data)

## Replace 2026 stratum areas with 2030 stratum areas
gapindex_data_2030$strata <- gapindex_data_2030$strata |>
  rows_update(
    ai_strata_2030 |>
      sf::st_drop_geometry() |>
      select(STRATUM = AREA_ID, AREA_KM2),
    by = "STRATUM"
  ) |>
  as.data.table()

cpue_2030 <- gapindex::calc_cpue(gapdata = gapindex_data_2030)

biomass_stratum_2030 <- gapindex::calc_biomass_stratum(
  gapdata = gapindex_data_2030,
  cpue = cpue_2030
)

biomass_subareas_2030 <- gapindex::calc_biomass_subarea(
  gapdata = gapindex_data_2030,
  biomass_stratum = biomass_stratum_2030
)

## Compare stratum-level biomass across all survey years (1991-2026)
biomass_stratum_comparison <- biomass_stratum |>
  as_tibble() |>
  select(
    YEAR,
    SPECIES_CODE,
    STRATUM,
    BIOMASS_MT_CURRENT = BIOMASS_MT,
    BIOMASS_VAR_CURRENT = BIOMASS_VAR
  ) |>
  inner_join(
    biomass_stratum_2030 |>
      as_tibble() |>
      select(
        YEAR,
        SPECIES_CODE,
        STRATUM,
        BIOMASS_MT_2030 = BIOMASS_MT,
        BIOMASS_VAR_2030 = BIOMASS_VAR
      ),
    by = c("YEAR", "SPECIES_CODE", "STRATUM")
  ) |>
  left_join(
    strata_comparison |> select(STRATUM, AREA_NAME, DEPTH_RANGE),
    by = "STRATUM"
  ) |>
  mutate(
    DIFF_BIOMASS_MT = BIOMASS_MT_2030 - BIOMASS_MT_CURRENT,
    PCT_CHANGE_BIOMASS = if_else(
      BIOMASS_MT_CURRENT > 0,
      100 * DIFF_BIOMASS_MT / BIOMASS_MT_CURRENT,
      NA_real_
    )
  )

## Compare subarea/regional biomass across all survey years (1991-2026)
biomass_subarea_comparison <- biomass_subareas |>
  as_tibble() |>
  select(
    YEAR,
    SPECIES_CODE,
    AREA_ID,
    BIOMASS_MT_CURRENT = BIOMASS_MT,
    BIOMASS_VAR_CURRENT = BIOMASS_VAR
  ) |>
  inner_join(
    biomass_subareas_2030 |>
      as_tibble() |>
      select(
        YEAR,
        SPECIES_CODE,
        AREA_ID,
        BIOMASS_MT_2030 = BIOMASS_MT,
        BIOMASS_VAR_2030 = BIOMASS_VAR
      ),
    by = c("YEAR", "SPECIES_CODE", "AREA_ID")
  ) |>
  left_join(
    subarea_comparison |> select(AREA_ID, AREA_TYPE, AREA_NAME, DESCRIPTION),
    by = "AREA_ID"
  ) |>
  mutate(
    DIFF_BIOMASS_MT = BIOMASS_MT_2030 - BIOMASS_MT_CURRENT,
    PCT_CHANGE_BIOMASS = if_else(
      BIOMASS_MT_CURRENT > 0,
      100 * DIFF_BIOMASS_MT / BIOMASS_MT_CURRENT,
      NA_real_
    )
  )

## -------------------------------------------------------------------------
## Map constituent species to 33 report taxa (single species + complexes)
## -------------------------------------------------------------------------

single_map <- ai_spp_list |>
  filter(report == 1, !is.na(as.numeric(species_code))) |>
  mutate(SPECIES_CODE = as.integer(species_code)) |>
  select(reportorder, group, REPORT_CODE = species_code, REPORT_NAME = spp_name_informal, SPECIES_CODE)

complex_map <- ai_spp_list |>
  filter(report == 1, is.na(as.numeric(species_code))) |>
  inner_join(
    complex_lookup |> filter(region == "AI") |> select(complex, SPECIES_CODE = species_code),
    by = c("species_code" = "complex")
  ) |>
  mutate(SPECIES_CODE = as.integer(SPECIES_CODE)) |>
  select(reportorder, group, REPORT_CODE = species_code, REPORT_NAME = spp_name_informal, SPECIES_CODE)

all_report_map <- bind_rows(single_map, complex_map) |>
  arrange(reportorder, SPECIES_CODE)

## Aggregate subarea and depth-level biomass by report taxa (single species & complexes)
biomass_report_comparison <- all_report_map |>
  inner_join(
    as_tibble(biomass_subareas) |>
      select(YEAR, SPECIES_CODE, AREA_ID, BIOMASS_MT_CURRENT = BIOMASS_MT, BIOMASS_VAR_CURRENT = BIOMASS_VAR),
    by = "SPECIES_CODE",
    relationship = "many-to-many"
  ) |>
  inner_join(
    as_tibble(biomass_subareas_2030) |>
      select(YEAR, SPECIES_CODE, AREA_ID, BIOMASS_MT_2030 = BIOMASS_MT, BIOMASS_VAR_2030 = BIOMASS_VAR),
    by = c("YEAR", "SPECIES_CODE", "AREA_ID")
  ) |>
  group_by(reportorder, group, REPORT_CODE, REPORT_NAME, YEAR, AREA_ID) |>
  summarise(
    BIOMASS_MT_CURRENT = sum(BIOMASS_MT_CURRENT, na.rm = TRUE),
    BIOMASS_MT_2030 = sum(BIOMASS_MT_2030, na.rm = TRUE),
    BIOMASS_VAR_CURRENT = sum(BIOMASS_VAR_CURRENT, na.rm = TRUE),
    BIOMASS_VAR_2030 = sum(BIOMASS_VAR_2030, na.rm = TRUE),
    .groups = "drop"
  ) |>
  left_join(
    subarea_comparison |> select(AREA_ID, AREA_TYPE, AREA_NAME, DESCRIPTION),
    by = "AREA_ID"
  ) |>
  mutate(
    DIFF_BIOMASS_MT = BIOMASS_MT_2030 - BIOMASS_MT_CURRENT,
    PCT_CHANGE_BIOMASS = if_else(
      BIOMASS_MT_CURRENT > 0,
      100 * DIFF_BIOMASS_MT / BIOMASS_MT_CURRENT,
      NA_real_
    )
  )

## -------------------------------------------------------------------------
## 3. Visualizations of area changes (2026 vs. 2030)
## -------------------------------------------------------------------------

## Plot 1: Subarea by INPFC area changes (Southern Bering Sea stacked by area IDs 721/722 vs remaining area IDs)
sbs_breakdown <- strata_comparison |>
  filter(grepl("Southern Bering Sea", SUBAREA) | grepl("^7", as.character(STRATUM))) |>
  mutate(
    CATEGORY = if_else(
      STRATUM %in% c(721, 722),
      "Area IDs 721 & 722",
      "Remaining area IDs (711, 712, 793, 794)"
    )
  ) |>
  group_by(CATEGORY) |>
  summarise(
    DIFF_KM2 = sum(DIFF_KM2),
    .groups = "drop"
  ) |>
  mutate(
    AREA_NAME = "Southern Bering Sea",
    DESCRIPTION = "Southern Bering Sea"
  )

subarea_plot_df <- subarea_comparison |>
  filter(AREA_TYPE %in% "INPFC", AREA_NAME != "Southern Bering Sea") |>
  select(AREA_NAME, DESCRIPTION, DIFF_KM2) |>
  mutate(CATEGORY = "Total change") |>
  bind_rows(sbs_breakdown) |>
  mutate(
    AREA_NAME = factor(
      AREA_NAME,
      levels = c(
        "Western Aleutians",
        "Central Aleutians",
        "Eastern Aleutians",
        "Southern Bering Sea"
      )
    ),
    DESCRIPTION = factor(
      DESCRIPTION,
      levels = c(
        "Western Aleutians",
        "Central Aleutians",
        "Eastern Aleutians",
        "Southern Bering Sea"
      )
    ),
    CATEGORY = factor(
      CATEGORY,
      levels = c(
        "Total change",
        "Area IDs 721 & 722",
        "Remaining area IDs (711, 712, 793, 794)"
      )
    )
  )

subarea_labels_df <- subarea_comparison |>
  filter(AREA_TYPE %in% "INPFC") |>
  mutate(
    x_pos = if_else(
      AREA_NAME == "Southern Bering Sea",
      max(subarea_plot_df$DIFF_KM2[subarea_plot_df$AREA_NAME == "Southern Bering Sea"]),
      DIFF_KM2
    ),
    label_text = if_else(
      AREA_NAME == "Southern Bering Sea",
      sprintf("%+.2f%% (net)", PCT_CHANGE),
      sprintf("%+.2f%%", PCT_CHANGE)
    ),
    hjust_val = if_else(DIFF_KM2 >= 0, -0.15, 1.15)
  )

ggplot(
  subarea_plot_df,
  aes(
    x = DIFF_KM2,
    y = DESCRIPTION,
    fill = AREA_NAME,
    pattern = CATEGORY
  )
) +
  geom_col_pattern(
    position = "stack",
    pattern_fill = "black",
    pattern_color = "black",
    pattern_density = 0.2,
    pattern_spacing = 0.04,
    pattern_angle = 45,
    pattern_key_scale_factor = 0.8,
    color = "black",
    linewidth = 0.5
  ) +
  geom_text(
    data = subarea_labels_df,
    aes(x = x_pos, y = DESCRIPTION, label = label_text, hjust = hjust_val),
    inherit.aes = FALSE,
    size = 8
  ) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  scale_fill_manual(
    values = c(
      "Western Aleutians" = "#9ae4bf",
      "Central Aleutians" = "#7cc4ee",
      "Eastern Aleutians" = "#ebafe1",
      "Southern Bering Sea" = "#e2c586"
    ),
    guide = "none"
  ) +
  scale_pattern_manual(
    name = "SBS breakdown",
    values = c(
      "Total change" = "none",
      "Area IDs 721 & 722" = "stripe",
      "Remaining area IDs (711, 712, 793, 794)" = "none"
    ),
    breaks = c("Area IDs 721 & 722", "Remaining area IDs (711, 712, 793, 794)"),
    labels = c("Unimak Pass - 721 + 722 (+866 km²)", "Other Strata (-34 km²)")
  ) +
  guides(
    pattern = guide_legend(
      override.aes = list(
        fill = "#e2c586",
        pattern_fill = "black",
        pattern_color = "black"
      )
    )
  ) +
  scale_x_continuous(expand = expansion(mult = c(0.25, 0.40))) +
  labs(
    x = "Area change (1991 to 2030, km²)",
    y = NULL,
    title = "Footprint Change by Subareas"
  ) +
  theme_linedraw(base_size = 24) +
  theme(
    legend.position = "bottom",
    legend.title = element_text(size = 18, face = "bold"),
    legend.text = element_text(size = 16)
  )

## Plot 1b: Footprint change by depth bin (with percentage labels)
ggplot(
  subarea_comparison |>
    filter(AREA_TYPE == "DEPTH") |>
    mutate(
      DESCRIPTION = fct_reorder(DESCRIPTION, DIFF_KM2),
      PCT_LABEL = sprintf("%+.2f%%", PCT_CHANGE)
    ),
  aes(x = DIFF_KM2, y = DESCRIPTION)
) +
  geom_col() +
  geom_text(
    aes(
      label = PCT_LABEL,
      hjust = if_else(DIFF_KM2 >= 0, -0.15, 1.15)
    ),
    size = 8
  ) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  scale_x_continuous(expand = expansion(mult = c(0.40, 0.40))) +
  labs(
    x = "Area change (1991 to 2030, km²)",
    y = NULL,
    title = "Footprint Change by Depth Bin"
  ) +
  theme_linedraw(base_size = 24)

## Plot 2: Subarea by INPFC by depth changes (colored and patterned by subarea)
ggplot(
  subarea_comparison |>
    filter(AREA_TYPE %in% "INPFC BY DEPTH") |>
    mutate(
      AREA_NAME = factor(
        AREA_NAME,
        levels = c(
          "Western Aleutians",
          "Central Aleutians",
          "Eastern Aleutians",
          "Southern Bering Sea"
        )
      ),
      DESCRIPTION = fct_reorder(DESCRIPTION, DIFF_KM2)
    ),
  aes(
    x = DIFF_KM2,
    y = DESCRIPTION,
    fill = AREA_NAME,
    pattern = AREA_NAME
  )
) +
  geom_col_pattern(
    pattern_fill = "#f5f2f5",
    pattern_color = "#f5f2f5",
    pattern_density = 0.12,
    pattern_spacing = 0.03,
    pattern_key_scale_factor = 0.8,
    color = "black",
    linewidth = 0.25
  ) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  scale_fill_manual(
    name = "Subarea",
    values = c(
      "Western Aleutians" = "#9ae4bf",
      "Central Aleutians" = "#7cc4ee",
      "Eastern Aleutians" = "#ebafe1",
      "Southern Bering Sea" = "#e2c586"
    )
  ) +
  scale_pattern_manual(
    name = "Subarea",
    values = c(
      "Western Aleutians" = "crosshatch",
      "Central Aleutians" = "none",
      "Eastern Aleutians" = "circle",
      "Southern Bering Sea" = "stripe"
    )
  ) +
    scale_x_continuous(
      expand = expansion(mult = c(0.05, 0.12)
    )
      ) +
  labs(
    x = "Area change (1991 to 2030, km²)",
    y = NULL
  ) +
  theme_linedraw(base_size = 13) +
  theme(
    axis.text.y = element_text(size = 15),
    axis.text.x = element_text(size = 16),
    axis.title.x = element_text(size = 16),
    plot.title.position = "plot",
    plot.title = element_text(size = 19, face = "bold"),
    legend.position = "bottom",
    legend.box = "horizontal",
    legend.margin = margin(t = 2, r = 5, b = 2, l = 5),
    legend.text = element_text(size = 15),
    legend.title = element_text(size = 16, face = "bold"),
    legend.key.size = unit(19, "pt"),
    legend.key.spacing.x = unit(15, "pt")
  ) +
  guides(
    fill = guide_legend(
      nrow = 2,
      byrow = TRUE,
      title.position = "top",
      override.aes = list(
        fill = c("#9ae4bf", "#7cc4ee", "#ebafe1", "#e2c586"),
        pattern = c("crosshatch", "none", "circle", "stripe"),
        pattern_fill = "#f5f2f5",
        pattern_color = "#f5f2f5",
        pattern_density = 0.2,
        pattern_spacing = 0.035,
        color = "black",
        linewidth = 0.25
      )
    ),
    pattern = "none"
  )
ggsave(
  filename = here::here("analysis", "ai_analysis_2030", "plots", "footprint_change_subarea.png"),
  width = 14,
  height = 8,
  dpi = 300
)

## Plot 2_sbs: Subarea by INPFC by depth changes (Southern Bering Sea highlighted)
ggplot(
  subarea_comparison |>
    filter(AREA_TYPE %in% "INPFC BY DEPTH") |>
    mutate(
      AREA_NAME = factor(
        AREA_NAME,
        levels = c(
          "Western Aleutians",
          "Central Aleutians",
          "Eastern Aleutians",
          "Southern Bering Sea"
        )
      ),
      DESCRIPTION = fct_reorder(DESCRIPTION, DIFF_KM2)
    ),
  aes(
    x = DIFF_KM2,
    y = DESCRIPTION,
    fill = AREA_NAME,
    pattern = AREA_NAME
  )
) +
  geom_col_pattern(
    show.legend = FALSE,
    pattern_fill = "#f5f2f5",
    pattern_color = "#f5f2f5",
    pattern_density = 0.12,
    pattern_spacing = 0.03,
    pattern_key_scale_factor = 0.8,
    color = "black",
    linewidth = 0.25
  ) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  scale_fill_manual(
    values = c(
      "Western Aleutians" = "grey75",
      "Central Aleutians" = "grey75",
      "Eastern Aleutians" = "grey75",
      "Southern Bering Sea" = "#e2c586"
    )
  ) +
  scale_pattern_manual(
    values = c(
      "Western Aleutians" = "none",
      "Central Aleutians" = "none",
      "Eastern Aleutians" = "none",
      "Southern Bering Sea" = "stripe"
    )
  ) +
  scale_x_continuous(
      expand = expansion(mult = c(0.05, 0.12)
    )
      ) +
  labs(
    x = "Area change (1991 to 2030, km²)",
    y = NULL
  ) +
  theme_linedraw(base_size = 13) +
  theme(
    axis.text.y = element_text(size = 17),
    axis.text.x = element_text(size = 17),
    axis.title.x = element_text(size = 19),
    plot.title = element_text(size = 20, face = "bold")
  ) 
ggsave(
  filename = here::here("analysis", "ai_analysis_2030", "plots", "footprint_change_sbs.png"),
  width = 9,
  height = 8,
  dpi = 300
)

## Plot 2_ea: Subarea by INPFC by depth changes (Eastern Aleutians highlighted)
ggplot(
  subarea_comparison |>
    filter(AREA_TYPE %in% "INPFC BY DEPTH") |>
    mutate(
      AREA_NAME = factor(
        AREA_NAME,
        levels = c(
          "Western Aleutians",
          "Central Aleutians",
          "Eastern Aleutians",
          "Southern Bering Sea"
        )
      ),
      DESCRIPTION = fct_reorder(DESCRIPTION, DIFF_KM2)
    ),
  aes(
    x = DIFF_KM2,
    y = DESCRIPTION,
    fill = AREA_NAME,
    pattern = AREA_NAME
  )
) +
  geom_col_pattern(
    show.legend = FALSE,
    pattern_fill = "#f5f2f5",
    pattern_color = "#f5f2f5",
    pattern_density = 0.12,
    pattern_spacing = 0.03,
    pattern_key_scale_factor = 0.8,
    color = "black",
    linewidth = 0.25
  ) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  scale_fill_manual(
    values = c(
      "Western Aleutians" = "grey75",
      "Central Aleutians" = "grey75",
      "Eastern Aleutians" = "#ebafe1",
      "Southern Bering Sea" = "grey75"
    )
  ) +
  scale_pattern_manual(
    values = c(
      "Western Aleutians" = "none",
      "Central Aleutians" = "none",
      "Eastern Aleutians" = "circle",
      "Southern Bering Sea" = "none"
    )
  ) +
  scale_x_continuous(
    expand = expansion(mult = c(0.05, 0.12)
      )
          ) +
  labs(
    x = "Area change (1991 to 2030, km²)",
    y = NULL
  ) +
  theme_linedraw(base_size = 13) +
  theme(
    axis.text.y = element_text(size = 17),
    axis.text.x = element_text(size = 17),
    axis.title.x = element_text(size = 19),
    plot.title = element_text(size = 20, face = "bold")
  )
ggsave(
  filename = here::here("analysis", "ai_analysis_2030", "plots", "footprint_change_ea.png"),
  width = 9,
  height = 8,
  dpi = 300
)

## Plot 2a_depth: Subarea by INPFC by depth changes (colored by depth bin)
ggplot(
  subarea_comparison |>
    filter(AREA_TYPE == "INPFC BY DEPTH") |>
    mutate(
      DEPTH_BIN = factor(
        sub(".*\\s(\\d+\\sm\\s-\\s\\d+\\sm)$", "\\1", DESCRIPTION),
        levels = c(
          "1 m - 100 m",
          "101 m - 200 m",
          "201 m - 300 m",
          "301 m - 500 m"
        )
      ),
      DESCRIPTION = fct_reorder(DESCRIPTION, DIFF_KM2)
    ),
  aes(x = DIFF_KM2, y = DESCRIPTION, fill = DEPTH_BIN)
) +
  geom_col() +
  geom_vline(xintercept = 0, linetype = "dashed") +
  labs(
    x = "Area change (1991 to 2030, km²)",
    y = NULL,
    fill = "Depth bin",
    title = "Footprint Change by Subarea and Depth (Colored by Depth Bin)"
  ) +
  theme_linedraw(base_size = 13) +
  theme(
    axis.text.y = element_text(size = 9.5),
    axis.title.x = element_text(size = 11),
    plot.title = element_text(size = 12, face = "bold"),
    legend.position = "bottom"
  )

## Plot 2b: Stratum-level area changes faceted by depth range
ggplot(
  strata_comparison |>
    mutate(STRATUM = fct_reorder(as.character(STRATUM), DIFF_KM2)),
  aes(x = DIFF_KM2, y = STRATUM, fill = SUBAREA)
) +
  geom_col() +
  geom_vline(xintercept = 0, linetype = "dashed") +
  facet_wrap(~ DEPTH_RANGE, scales = "free_y", ncol = 2) +
  scale_fill_manual(values = c("#E69F00", "#56B4E9", "#009E73", "#CC79A7")) +
  labs(
    x = "Area change (1991 to 2030, km²)",
    y = "Stratum ID",
    fill = "Subarea",
    title = "Stratum Area Change by Depth Range"
  ) +
  theme_bw(base_size = 16)

## Plot 3a: Combined report-species biomass estimates across every survey year (1991-2026) by region and INPFC subarea
ggplot(
  biomass_report_comparison |>
    filter(AREA_TYPE %in% c("REGION", "INPFC")) |>
    group_by(YEAR, AREA_ID, AREA_TYPE, DESCRIPTION) |>
    summarise(
      BIOMASS_MT_CURRENT = sum(BIOMASS_MT_CURRENT, na.rm = TRUE),
      BIOMASS_MT_2030 = sum(BIOMASS_MT_2030, na.rm = TRUE),
      .groups = "drop"
    ) |>
    pivot_longer(
      cols = c(BIOMASS_MT_CURRENT, BIOMASS_MT_2030),
      names_to = "DESIGN",
      values_to = "BIOMASS_MT"
    ) |>
    mutate(
      DESIGN = recode(
        DESIGN,
        "BIOMASS_MT_CURRENT" = "Current design (1991-2026)",
        "BIOMASS_MT_2030" = "New design (2030)"
      )
    ),
  aes(x = YEAR, y = BIOMASS_MT / 1000, color = DESIGN, linetype = DESIGN)
) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.6) +
  scale_x_continuous(breaks = unique(biomass_report_comparison$YEAR)) +
  facet_wrap(~ DESCRIPTION, scales = "free_y", ncol = 2) +
  labs(
    x = "Survey year",
    y = "Combined biomass (1,000 mt)",
    color = "Stratum design",
    linetype = "Stratum design",
    title = "Combined Report-Species Biomass (1991-2026): Current vs. 2030 Design"
  ) +
  theme_bw(base_size = 16) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "bottom"
  ) 


## -------------------------------------------------------------------------
## Focal species biomass & percent change plots (subareas & total region)
## -------------------------------------------------------------------------

focal_species <- c(
  "walleye pollock",
  "Pacific cod",
  "Pacific ocean perch",
  "Atka mackerel"
)

subarea_order <- c(
  "Western Aleutians",
  "Central Aleutians",
  "Eastern Aleutians",
  "Southern Bering Sea"
)

depth_order <- c(
  "All areas 1-100 meters",
  "All areas 101-200 meters",
  "All areas 201-300 meters",
  "All areas 301-500 meters"
)

## Area-specific biomass plot (four panels: INPFC subareas)
plot_species_subarea_biomass <- function(species_name = NULL) {
  if (is.null(species_name)) {
    species_name <- biomass_report_comparison |>
      distinct(reportorder, REPORT_NAME) |>
      arrange(reportorder) |>
      pull(REPORT_NAME)
  }

  plots <- lapply(species_name, function(spp) {
    p <- biomass_report_comparison |>
      filter(
        REPORT_NAME == spp,
        AREA_TYPE == "INPFC"
      ) |>
      mutate(AREA_NAME = factor(AREA_NAME, levels = subarea_order)) |>
      pivot_longer(
        cols = c(BIOMASS_MT_CURRENT, BIOMASS_MT_2030),
        names_to = "BATHYMETRY",
        values_to = "BIOMASS_MT"
      ) |>
      mutate(
        BATHYMETRY = recode(
          BATHYMETRY,
          "BIOMASS_MT_CURRENT" = "Current bathymetry",
          "BIOMASS_MT_2030" = "New bathymetry (2030)"
        )
      ) |>
      ggplot(aes(x = YEAR, y = BIOMASS_MT / 1000, color = BATHYMETRY, linetype = BATHYMETRY)) +
      geom_line(linewidth = 1) +
      geom_point(size = 1.6) +
      scale_x_continuous(breaks = unique(biomass_report_comparison$YEAR)) +
      scale_color_manual(values = c("#0072B2", "#D55E00")) +
      facet_wrap(~ AREA_NAME, ncol = 2) +
      labs(
        x = "Survey year",
        y = "Biomass (1,000 mt)",
        color = "Bathymetry",
        linetype = "Bathymetry",
        title = "Subarea Biomass"
      ) +
      theme_bw(base_size = 24) +
      theme(
        axis.text.x = element_text(angle = 60, hjust = 1, size = 12),
        legend.position = "bottom"
      )
    p
  })

  if (length(plots) == 1) {
    plots[[1]]
  } else {
    for (p in plots) {
      print(p)
    }
    invisible(plots)
  }
}

## Area-specific percent change in biomass plot (four panels: INPFC subareas)
plot_species_subarea_pct_change <- function(species_name = NULL, ylim = NULL) {
  if (is.null(species_name)) {
    species_name <- biomass_report_comparison |>
      distinct(reportorder, REPORT_NAME) |>
      arrange(reportorder) |>
      pull(REPORT_NAME)
  }

  plots <- lapply(species_name, function(spp) {
    p <- biomass_report_comparison |>
      filter(
        REPORT_NAME == spp,
        AREA_TYPE == "INPFC"
      ) |>
      mutate(AREA_NAME = factor(AREA_NAME, levels = subarea_order)) |>
      ggplot(aes(x = YEAR, y = PCT_CHANGE_BIOMASS)) +
      geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
      geom_line(linewidth = 1, na.rm = TRUE) +
      geom_point(size = 1.6, na.rm = TRUE) +
      scale_x_continuous(breaks = unique(biomass_report_comparison$YEAR)) +
      facet_wrap(~ AREA_NAME, ncol = 2) +
      labs(
        x = "Survey year",
        y = "Biomass percent change (%)",
        title = "Percent Change in Biomass by Subarea"
      ) +
      theme_bw(base_size = 24) +
      theme(
        axis.text.x = element_text(angle = 60, hjust = 1, size = 12)
      )

    if (!is.null(ylim)) {
      p <- p + coord_cartesian(ylim = ylim)
    }
    p
  })

  if (length(plots) == 1) {
    plots[[1]]
  } else {
    for (p in plots) {
      print(p)
    }
    invisible(plots)
  }
}

## Depth-specific biomass plot (four panels: depth bins)
plot_species_depth_biomass <- function(species_name = NULL) {
  if (is.null(species_name)) {
    species_name <- biomass_report_comparison |>
      distinct(reportorder, REPORT_NAME) |>
      arrange(reportorder) |>
      pull(REPORT_NAME)
  }

  plots <- lapply(species_name, function(spp) {
    p <- biomass_report_comparison |>
      filter(
        REPORT_NAME == spp,
        AREA_TYPE == "DEPTH"
      ) |>
      mutate(DESCRIPTION = factor(DESCRIPTION, levels = depth_order)) |>
      pivot_longer(
        cols = c(BIOMASS_MT_CURRENT, BIOMASS_MT_2030),
        names_to = "BATHYMETRY",
        values_to = "BIOMASS_MT"
      ) |>
      mutate(
        BATHYMETRY = recode(
          BATHYMETRY,
          "BIOMASS_MT_CURRENT" = "Current bathymetry",
          "BIOMASS_MT_2030" = "New bathymetry (2030)"
        )
      ) |>
      ggplot(aes(x = YEAR, y = BIOMASS_MT / 1000, color = BATHYMETRY, linetype = BATHYMETRY)) +
      geom_line(linewidth = 1) +
      geom_point(size = 1.6) +
      scale_x_continuous(breaks = unique(biomass_report_comparison$YEAR)) +
      facet_wrap(~ DESCRIPTION, ncol = 2) +
      scale_color_manual(values = c("#0072B2", "#D55E00")) +
      labs(
        x = "Survey year",
        y = "Biomass (1,000 mt)",
        color = "Bathymetry",
        linetype = "Bathymetry",
        title = "Depth Bin Biomass"
      ) +
      theme_bw(base_size = 20) +
      theme(
        axis.text.x = element_text(angle = 60, hjust = 1, size = 12),
        legend.position = "bottom"
      )
    p
  })

  if (length(plots) == 1) {
    plots[[1]]
  } else {
    for (p in plots) {
      print(p)
    }
    invisible(plots)
  }
}

## Depth-specific percent change in biomass plot (four panels: depth bins)
plot_species_depth_pct_change <- function(species_name = NULL, ylim = NULL) {
  if (is.null(species_name)) {
    species_name <- biomass_report_comparison |>
      distinct(reportorder, REPORT_NAME) |>
      arrange(reportorder) |>
      pull(REPORT_NAME)
  }

  plots <- lapply(species_name, function(spp) {
    p <- biomass_report_comparison |>
      filter(
        REPORT_NAME == spp,
        AREA_TYPE == "DEPTH"
      ) |>
      mutate(DESCRIPTION = factor(DESCRIPTION, levels = depth_order)) |>
      ggplot(aes(x = YEAR, y = PCT_CHANGE_BIOMASS)) +
      geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
      geom_line(linewidth = 1, na.rm = TRUE) +
      geom_point(size = 1.6, na.rm = TRUE) +
      scale_x_continuous(breaks = unique(biomass_report_comparison$YEAR)) +
      facet_wrap(~ DESCRIPTION, ncol = 2) +
      labs(
        x = "Survey year",
        y = "Biomass percent change (%)",
        title = "Percent Change in Biomass by Depth Bin"
      ) +
      theme_bw(base_size = 20) +
      theme(
        axis.text.x = element_text(angle = 60, hjust = 1, size = 12)
      )

    if (!is.null(ylim)) {
      p <- p + coord_cartesian(ylim = ylim)
    }
    p
  })

  if (length(plots) == 1) {
    plots[[1]]
  } else {
    for (p in plots) {
      print(p)
    }
    invisible(plots)
  }
}

## Total region biomass plot (single panel: entire AI region)
plot_species_region_biomass <- function(species_name) {
  biomass_report_comparison |>
    filter(
      REPORT_NAME == species_name,
      AREA_TYPE == "REGION"
    ) |>
    pivot_longer(
      cols = c(BIOMASS_MT_CURRENT, BIOMASS_MT_2030),
      names_to = "BATHYMETRY",
      values_to = "BIOMASS_MT"
    ) |>
    mutate(
      BATHYMETRY = recode(
        BATHYMETRY,
        "BIOMASS_MT_CURRENT" = "Current bathymetry",
        "BIOMASS_MT_2030" = "New bathymetry (2030)"
      )
    ) |>
    ggplot(aes(x = YEAR, y = BIOMASS_MT / 1000, color = BATHYMETRY, linetype = BATHYMETRY)) +
    geom_line(linewidth = 1) +
    geom_point(size = 1.8) +
    scale_x_continuous(breaks = unique(biomass_report_comparison$YEAR)) +
    scale_color_manual(values = c("#0072B2", "#D55E00")) +
    labs(
      x = "Survey year",
      y = "Biomass (1,000 mt)",
      color = "Bathymetry",
      linetype = "Bathymetry",
      title = "Total AI Region Biomass"
    ) +
    theme_bw(base_size = 20) +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1),
      legend.position = "bottom"
    )
}

## Total region percent change in biomass plot (single panel: entire AI region)
plot_species_region_pct_change <- function(species_name) {
  biomass_report_comparison |>
    filter(
      REPORT_NAME == species_name,
      AREA_TYPE == "REGION"
    ) |>
    ggplot(aes(x = YEAR, y = PCT_CHANGE_BIOMASS)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
    geom_line(linewidth = 1) +
    geom_point(size = 1.8) +
    scale_x_continuous(breaks = unique(biomass_report_comparison$YEAR)) +
    labs(
      x = "Survey year",
      y = "Biomass percent change (%)",
      title = "Percent Change in Total AI Region Biomass"
    ) +
    theme_bw(base_size = 20) +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1)
    )
}

## Generate biomass and percent change plots for the four focal species
for (spp in focal_species) {
  print(plot_species_subarea_biomass(spp))
  print(plot_species_subarea_pct_change(spp))
  print(plot_species_depth_biomass(spp))
  print(plot_species_depth_pct_change(spp))
  print(plot_species_region_biomass(spp))
  print(plot_species_region_pct_change(spp))
}

## Generate subarea percent change plots for all 33 report species (four panels, scaled per species)
plot_species_subarea_pct_change()

## Generate depth percent change plots for all 33 report species (four panels, scaled per species)
plot_species_depth_pct_change()


## -------------------------------------------------------------------------
## PowerPoint Slide Deck Generation (Non-Focal Species)
## -------------------------------------------------------------------------

make_full_region_slide <- function(spp, df, base_size = 13) {
  p1 <- df |>
    filter(REPORT_NAME == spp, AREA_TYPE == "REGION") |>
    pivot_longer(
      cols = c(BIOMASS_MT_CURRENT, BIOMASS_MT_2030),
      names_to = "BATHYMETRY",
      values_to = "BIOMASS_MT"
    ) |>
    mutate(
      BATHYMETRY = recode(
        BATHYMETRY,
        "BIOMASS_MT_CURRENT" = "Current bathymetry",
        "BIOMASS_MT_2030" = "New bathymetry (2030)"
      )
    ) |>
    ggplot(aes(x = YEAR, y = BIOMASS_MT / 1000, color = BATHYMETRY, linetype = BATHYMETRY)) +
    geom_line(linewidth = 0.9) +
    geom_point(size = 1.8) +
    scale_x_continuous(breaks = unique(df$YEAR)) +
    scale_color_manual(values = c("#0072B2", "#D55E00")) +
    labs(
      x = "Survey year",
      y = "Biomass (1,000 mt)",
      color = "Bathymetry",
      linetype = "Bathymetry",
      title = "Biomass Estimates (1,000 mt)"
    ) +
    theme_bw(base_size = base_size) +
    theme(
      axis.text.x = element_text(angle = 60, hjust = 1, size = 10),
      legend.position = "bottom"
    )

  p2 <- df |>
    filter(REPORT_NAME == spp, AREA_TYPE == "REGION") |>
    ggplot(aes(x = YEAR, y = PCT_CHANGE_BIOMASS)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
    geom_line(linewidth = 0.9) +
    geom_point(size = 1.8) +
    scale_x_continuous(breaks = unique(df$YEAR)) +
    labs(
      x = "Survey year",
      y = "Biomass percent change (%)",
      title = "Percent Change in Biomass (%)"
    ) +
    theme_bw(base_size = base_size) +
    theme(
      axis.text.x = element_text(angle = 60, hjust = 1, size = 10)
    )

  (p1 + p2) +
    plot_annotation(
      title = spp,
      subtitle = "Full Region",
      theme = theme(
        plot.title = element_text(size = 20, face = "bold"),
        plot.subtitle = element_text(size = 16, color = "grey30", margin = margin(b = 10))
      )
    )
}

make_subarea_slide <- function(spp, df, base_size = 12) {
  p1 <- df |>
    filter(REPORT_NAME == spp, AREA_TYPE == "INPFC") |>
    mutate(AREA_NAME = factor(AREA_NAME, levels = subarea_order)) |>
    pivot_longer(
      cols = c(BIOMASS_MT_CURRENT, BIOMASS_MT_2030),
      names_to = "BATHYMETRY",
      values_to = "BIOMASS_MT"
    ) |>
    mutate(
      BATHYMETRY = recode(
        BATHYMETRY,
        "BIOMASS_MT_CURRENT" = "Current bathymetry",
        "BIOMASS_MT_2030" = "New bathymetry (2030)"
      )
    ) |>
    ggplot(aes(x = YEAR, y = BIOMASS_MT / 1000, color = BATHYMETRY, linetype = BATHYMETRY)) +
    geom_line(linewidth = 0.8) +
    geom_point(size = 1.4) +
    scale_x_continuous(breaks = unique(df$YEAR)) +
    scale_color_manual(values = c("#0072B2", "#D55E00")) +
    facet_wrap(~ AREA_NAME, ncol = 2) +
    labs(
      x = "Survey year",
      y = "Biomass (1,000 mt)",
      color = "Bathymetry",
      linetype = "Bathymetry",
      title = "Subarea Biomass (1,000 mt)"
    ) +
    theme_bw(base_size = base_size) +
    theme(
      axis.text.x = element_text(angle = 60, hjust = 1, size = 8),
      legend.position = "bottom"
    )

  p2 <- df |>
    filter(REPORT_NAME == spp, AREA_TYPE == "INPFC") |>
    mutate(AREA_NAME = factor(AREA_NAME, levels = subarea_order)) |>
    ggplot(aes(x = YEAR, y = PCT_CHANGE_BIOMASS)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
    geom_line(linewidth = 0.8, na.rm = TRUE) +
    geom_point(size = 1.4, na.rm = TRUE) +
    scale_x_continuous(breaks = unique(df$YEAR)) +
    facet_wrap(~ AREA_NAME, ncol = 2) +
    labs(
      x = "Survey year",
      y = "Biomass percent change (%)",
      title = "Subarea Percent Change (%)"
    ) +
    theme_bw(base_size = base_size) +
    theme(
      axis.text.x = element_text(angle = 60, hjust = 1, size = 8)
    )

  (p1 + p2) +
    plot_annotation(
      title = spp,
      subtitle = "Subarea",
      theme = theme(
        plot.title = element_text(size = 20, face = "bold"),
        plot.subtitle = element_text(size = 16, color = "grey30", margin = margin(b = 10))
      )
    )
}

make_depth_slide <- function(spp, df, base_size = 12) {
  p1 <- df |>
    filter(REPORT_NAME == spp, AREA_TYPE == "DEPTH") |>
    mutate(DESCRIPTION = factor(DESCRIPTION, levels = depth_order)) |>
    pivot_longer(
      cols = c(BIOMASS_MT_CURRENT, BIOMASS_MT_2030),
      names_to = "BATHYMETRY",
      values_to = "BIOMASS_MT"
    ) |>
    mutate(
      BATHYMETRY = recode(
        BATHYMETRY,
        "BIOMASS_MT_CURRENT" = "Current bathymetry",
        "BIOMASS_MT_2030" = "New bathymetry (2030)"
      )
    ) |>
    ggplot(aes(x = YEAR, y = BIOMASS_MT / 1000, color = BATHYMETRY, linetype = BATHYMETRY)) +
    geom_line(linewidth = 0.8) +
    geom_point(size = 1.4) +
    scale_x_continuous(breaks = unique(df$YEAR)) +
    scale_color_manual(values = c("#0072B2", "#D55E00")) +
    facet_wrap(~ DESCRIPTION, ncol = 2) +
    labs(
      x = "Survey year",
      y = "Biomass (1,000 mt)",
      color = "Bathymetry",
      linetype = "Bathymetry",
      title = "Depth Bin Biomass (1,000 mt)"
    ) +
    theme_bw(base_size = base_size) +
    theme(
      axis.text.x = element_text(angle = 60, hjust = 1, size = 8),
      legend.position = "bottom"
    )

  p2 <- df |>
    filter(REPORT_NAME == spp, AREA_TYPE == "DEPTH") |>
    mutate(DESCRIPTION = factor(DESCRIPTION, levels = depth_order)) |>
    ggplot(aes(x = YEAR, y = PCT_CHANGE_BIOMASS)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
    geom_line(linewidth = 0.8, na.rm = TRUE) +
    geom_point(size = 1.4, na.rm = TRUE) +
    scale_x_continuous(breaks = unique(df$YEAR)) +
    facet_wrap(~ DESCRIPTION, ncol = 2) +
    labs(
      x = "Survey year",
      y = "Biomass percent change (%)",
      title = "Depth Bin Percent Change (%)"
    ) +
    theme_bw(base_size = base_size) +
    theme(
      axis.text.x = element_text(angle = 60, hjust = 1, size = 8)
    )

  (p1 + p2) +
    plot_annotation(
      title = spp,
      subtitle = "Depth",
      theme = theme(
        plot.title = element_text(size = 20, face = "bold"),
        plot.subtitle = element_text(size = 16, color = "grey30", margin = margin(b = 10))
      )
    )
}

## Helper to set 16:9 widescreen slide dimensions for Google Slides compatibility
set_slide_size_widescreen <- function(doc, width = 13.333333, height = 7.5) {
  sld_sz <- xml2::xml_find_first(doc$presentation$get(), "p:sldSz")
  cx <- as.integer(round(width * 914400))
  cy <- as.integer(round(height * 914400))
  xml2::xml_set_attr(sld_sz, "cx", as.character(cx))
  xml2::xml_set_attr(sld_sz, "cy", as.character(cy))
  xml2::xml_set_attr(sld_sz, "type", "screen16x9")
  doc
}

## Non-focal species 
nonfocal_species <- biomass_report_comparison |>
  distinct(reportorder, REPORT_NAME) |>
  arrange(reportorder) |>
  filter(!REPORT_NAME %in% focal_species) |>
  pull(REPORT_NAME)

output_pptx <- here::here("analysis", "ai_analysis_2030", "plots", "ai_biomass_nonfocal_species.pptx")
ppt_doc <- read_pptx() |> set_slide_size_widescreen()

for (spp_name in nonfocal_species) {
  # Slide 1: Full Region
  p_reg <- make_full_region_slide(spp_name, biomass_report_comparison)
  ppt_doc <- add_slide(ppt_doc, layout = "Blank", master = "Office Theme")
  ppt_doc <- ph_with(ppt_doc, value = dml(ggobj = p_reg), location = ph_location_fullsize())

  # Slide 2: Subarea
  p_sub <- make_subarea_slide(spp_name, biomass_report_comparison)
  ppt_doc <- add_slide(ppt_doc, layout = "Blank", master = "Office Theme")
  ppt_doc <- ph_with(ppt_doc, value = dml(ggobj = p_sub), location = ph_location_fullsize())

  # Slide 3: Depth
  p_dep <- make_depth_slide(spp_name, biomass_report_comparison)
  ppt_doc <- add_slide(ppt_doc, layout = "Blank", master = "Office Theme")
  ppt_doc <- ph_with(ppt_doc, value = dml(ggobj = p_dep), location = ph_location_fullsize())
}

print(ppt_doc, target = output_pptx)

## Focal species slide deck
output_focal_pptx <- here::here("analysis", "ai_analysis_2030", "plots", "ai_biomass_focal_species.pptx")
focal_ppt_doc <- read_pptx() |> set_slide_size_widescreen()

for (spp_name in focal_species) {
  # Slide 1: Full Region
  p_reg <- make_full_region_slide(spp_name, biomass_report_comparison)
  focal_ppt_doc <- add_slide(focal_ppt_doc, layout = "Blank", master = "Office Theme")
  focal_ppt_doc <- ph_with(focal_ppt_doc, value = dml(ggobj = p_reg), location = ph_location_fullsize())

  # Slide 2: Subarea
  p_sub <- make_subarea_slide(spp_name, biomass_report_comparison)
  focal_ppt_doc <- add_slide(focal_ppt_doc, layout = "Blank", master = "Office Theme")
  focal_ppt_doc <- ph_with(focal_ppt_doc, value = dml(ggobj = p_sub), location = ph_location_fullsize())

  # Slide 3: Depth
  p_dep <- make_depth_slide(spp_name, biomass_report_comparison)
  focal_ppt_doc <- add_slide(focal_ppt_doc, layout = "Blank", master = "Office Theme")
  focal_ppt_doc <- ph_with(focal_ppt_doc, value = dml(ggobj = p_dep), location = ph_location_fullsize())
}

print(focal_ppt_doc, target = output_focal_pptx)


## -------------------------------------------------------------------------
## Multi-species comparison panels across focal species
## -------------------------------------------------------------------------

## Multi-species comparison 1: Total AI region biomass (4 panels, 1 per species)
ggplot(
  biomass_report_comparison |>
    filter(
      REPORT_NAME %in% focal_species,
      AREA_TYPE == "REGION"
    ) |>
    pivot_longer(
      cols = c(BIOMASS_MT_CURRENT, BIOMASS_MT_2030),
      names_to = "BATHYMETRY",
      values_to = "BIOMASS_MT"
    ) |>
    mutate(
      BATHYMETRY = recode(
        BATHYMETRY,
        "BIOMASS_MT_CURRENT" = "Old bathymetry (1991)",
        "BIOMASS_MT_2030" = "New bathymetry (2030)"
      ),
      REPORT_NAME = factor(REPORT_NAME, levels = focal_species)
    ),
  aes(x = YEAR, y = BIOMASS_MT / 1000, color = BATHYMETRY, linetype = BATHYMETRY)
) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.4) +
  scale_x_continuous(breaks = unique(biomass_report_comparison$YEAR)) +
  facet_wrap(~ REPORT_NAME, scales = "free_y", ncol = 2) +
  labs(
    x = "Survey year",
    y = "Biomass (1,000 mt)",
    color = "Bathymetry",
    linetype = "Bathymetry",
    title = "Total AI Region Biomass Across Focal Species (1991-2026)",
    subtitle = "Old (1991) vs. New (2030) Bathymetry"
  ) +
  theme_bw(base_size = 14) +
  theme(
    axis.text.x = element_text(angle = 60, hjust = 1, size = 8),
    legend.position = "bottom"
  )

## Multi-species comparison 2: Total AI region percent change (4 panels, 1 per species)
ggplot(
  biomass_report_comparison |>
    filter(
      REPORT_NAME %in% focal_species,
      AREA_TYPE == "REGION"
    ) |>
    mutate(REPORT_NAME = factor(REPORT_NAME, levels = focal_species)),
  aes(x = YEAR, y = PCT_CHANGE_BIOMASS)
) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.4) +
  scale_x_continuous(breaks = unique(biomass_report_comparison$YEAR)) +
  facet_wrap(~ REPORT_NAME, ncol = 2) +
  coord_cartesian(ylim = c(-20, 35)) +
  labs(
    x = "Survey year",
    y = "Biomass percent change (%)",
    title = "Percent Change in Total AI Region Biomass Across Focal Species",
    subtitle = "New bathymetry (2030) relative to old bathymetry (1991)"
  ) +
  theme_bw(base_size = 14) +
  theme(
    axis.text.x = element_text(angle = 60, hjust = 1, size = 8)
  )

## Multi-species comparison 3: Subarea percent change (4 panels, 1 per INPFC subarea)
ggplot(
  biomass_report_comparison |>
    filter(
      REPORT_NAME %in% focal_species,
      AREA_TYPE == "INPFC"
    ) |>
    mutate(
      AREA_NAME = factor(AREA_NAME, levels = subarea_order),
      REPORT_NAME = factor(REPORT_NAME, levels = focal_species)
    ),
  aes(x = YEAR, y = PCT_CHANGE_BIOMASS, color = REPORT_NAME)
) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.4) +
  scale_x_continuous(breaks = unique(biomass_report_comparison$YEAR)) +
  facet_wrap(~ AREA_NAME, ncol = 2) +
  coord_cartesian(ylim = c(-20, 35)) +
  labs(
    x = "Survey year",
    y = "Biomass percent change (%)",
    color = "Species",
    title = "Focal Species Percent Change in Biomass by Subarea",
    subtitle = "New bathymetry (2030) relative to old bathymetry (1991)"
  ) +
  theme_bw(base_size = 14) +
  theme(
    axis.text.x = element_text(angle = 60, hjust = 1, size = 8),
    legend.position = "bottom"
  )

## Multi-species comparison 4: Depth percent change across focal species (4 panels, 1 per depth bin)
ggplot(
  biomass_report_comparison |>
    filter(
      REPORT_NAME %in% focal_species,
      AREA_TYPE == "DEPTH"
    ) |>
    mutate(
      DESCRIPTION = factor(DESCRIPTION, levels = depth_order),
      REPORT_NAME = factor(REPORT_NAME, levels = focal_species)
    ),
  aes(x = YEAR, y = PCT_CHANGE_BIOMASS, color = REPORT_NAME)
) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
  geom_line(linewidth = 0.8, na.rm = TRUE) +
  geom_point(size = 1.4, na.rm = TRUE) +
  scale_x_continuous(breaks = unique(biomass_report_comparison$YEAR)) +
  facet_wrap(~ DESCRIPTION, ncol = 2) +
  coord_cartesian(ylim = c(-20, 85)) +
  labs(
    x = "Survey year",
    y = "Biomass percent change (%)",
    color = "Species",
    title = "Focal Species Percent Change in Biomass by Depth Bin",
    subtitle = "New bathymetry (2030) relative to Old bathymetry (1991)"
  ) +
  theme_bw(base_size = 14) +
  theme(
    axis.text.x = element_text(angle = 60, hjust = 1, size = 8),
    legend.position = "bottom"
  )

## -------------------------------------------------------------------------
## Summary statistics: Percent change across focal species
## -------------------------------------------------------------------------

## Summary by species for Total AI Region
focal_species_region_summary <- biomass_report_comparison |>
  filter(
    REPORT_NAME %in% focal_species,
    AREA_TYPE == "REGION"
  ) |>
  group_by(REPORT_NAME) |>
  summarise(
    MEAN_PCT_CHANGE = mean(PCT_CHANGE_BIOMASS, na.rm = TRUE),
    MEDIAN_PCT_CHANGE = median(PCT_CHANGE_BIOMASS, na.rm = TRUE),
    MIN_PCT_CHANGE = min(PCT_CHANGE_BIOMASS, na.rm = TRUE),
    MAX_PCT_CHANGE = max(PCT_CHANGE_BIOMASS, na.rm = TRUE),
    MAX_ABS_PCT_CHANGE = max(abs(PCT_CHANGE_BIOMASS), na.rm = TRUE),
    .groups = "drop"
  )

## Summary by species and INPFC subarea
focal_species_subarea_summary <- biomass_report_comparison |>
  filter(
    REPORT_NAME %in% focal_species,
    AREA_TYPE == "INPFC"
  ) |>
  mutate(AREA_NAME = factor(AREA_NAME, levels = subarea_order)) |>
  group_by(REPORT_NAME, AREA_NAME) |>
  summarise(
    MEAN_PCT_CHANGE = mean(PCT_CHANGE_BIOMASS, na.rm = TRUE),
    MEDIAN_PCT_CHANGE = median(PCT_CHANGE_BIOMASS, na.rm = TRUE),
    MIN_PCT_CHANGE = min(PCT_CHANGE_BIOMASS, na.rm = TRUE),
    MAX_PCT_CHANGE = max(PCT_CHANGE_BIOMASS, na.rm = TRUE),
    MAX_ABS_PCT_CHANGE = max(abs(PCT_CHANGE_BIOMASS), na.rm = TRUE),
    .groups = "drop"
  ) |>
  arrange(REPORT_NAME, AREA_NAME)

## Summary by species and depth bin
focal_species_depth_summary <- biomass_report_comparison |>
  filter(
    REPORT_NAME %in% focal_species,
    AREA_TYPE == "DEPTH"
  ) |>
  mutate(DESCRIPTION = factor(DESCRIPTION, levels = depth_order)) |>
  group_by(REPORT_NAME, DESCRIPTION) |>
  summarise(
    MEAN_PCT_CHANGE = mean(PCT_CHANGE_BIOMASS, na.rm = TRUE),
    MEDIAN_PCT_CHANGE = median(PCT_CHANGE_BIOMASS, na.rm = TRUE),
    MIN_PCT_CHANGE = min(PCT_CHANGE_BIOMASS, na.rm = TRUE),
    MAX_PCT_CHANGE = max(PCT_CHANGE_BIOMASS, na.rm = TRUE),
    MAX_ABS_PCT_CHANGE = max(abs(PCT_CHANGE_BIOMASS), na.rm = TRUE),
    .groups = "drop"
  ) |>
  arrange(REPORT_NAME, DESCRIPTION)

## Overall summary across all 4 focal species combined
focal_species_overall_summary <- biomass_report_comparison |>
  filter(
    REPORT_NAME %in% focal_species,
    AREA_TYPE %in% c("INPFC", "REGION")
  ) |>
  group_by(AREA_TYPE) |>
  summarise(
    MEAN_PCT_CHANGE = mean(PCT_CHANGE_BIOMASS, na.rm = TRUE),
    MEDIAN_PCT_CHANGE = median(PCT_CHANGE_BIOMASS, na.rm = TRUE),
    MIN_PCT_CHANGE = min(PCT_CHANGE_BIOMASS, na.rm = TRUE),
    MAX_PCT_CHANGE = max(PCT_CHANGE_BIOMASS, na.rm = TRUE),
    MAX_ABS_PCT_CHANGE = max(abs(PCT_CHANGE_BIOMASS), na.rm = TRUE),
    .groups = "drop"
  )


## -------------------------------------------------------------------------
## Separate species biomass plots by subarea
## -------------------------------------------------------------------------

plot_subarea_species_biomass <- function(subarea_name, species_per_plot = 11) {
  ranked_species <- biomass_report_comparison |>
    filter(AREA_TYPE == "INPFC", AREA_NAME == subarea_name) |>
    group_by(REPORT_NAME) |>
    summarise(MEAN_BIOMASS = mean(BIOMASS_MT_CURRENT, na.rm = TRUE), .groups = "drop") |>
    arrange(desc(MEAN_BIOMASS)) |>
    pull(REPORT_NAME)

  species_chunks <- split(
    ranked_species,
    ceiling(seq_along(ranked_species) / species_per_plot)
  )

  plots <- lapply(seq_along(species_chunks), function(i) {
    chunk_spp <- species_chunks[[i]]
    sub_df <- biomass_report_comparison |>
      filter(AREA_TYPE == "INPFC", AREA_NAME == subarea_name, REPORT_NAME %in% chunk_spp) |>
      pivot_longer(
        cols = c(BIOMASS_MT_CURRENT, BIOMASS_MT_2030),
        names_to = "DESIGN",
        values_to = "BIOMASS_MT"
      ) |>
      mutate(
        DESIGN = recode(
          DESIGN,
          "BIOMASS_MT_CURRENT" = "Current design (1991-2026)",
          "BIOMASS_MT_2030" = "New design (2030)"
        ),
        REPORT_NAME = factor(REPORT_NAME, levels = chunk_spp)
      )

    ggplot(sub_df, aes(x = YEAR, y = BIOMASS_MT / 1000, color = DESIGN, linetype = DESIGN)) +
      geom_line(linewidth = 0.8) +
      geom_point(size = 1.3) +
      scale_x_continuous(breaks = c(1991, 2000, 2010, 2020, 2026)) +
      facet_wrap(~ REPORT_NAME, scales = "free_y", ncol = 3) +
      labs(
        x = "Survey year",
        y = "Biomass (1,000 mt)",
        color = "Stratum design",
        linetype = "Stratum design",
        title = paste0(subarea_name, " - Taxa Biomass (1991-2026)"),
        subtitle = paste0(
          "Set ", i, " of ", length(species_chunks),
          " (Species ", (i - 1) * species_per_plot + 1, "-",
          min(i * species_per_plot, length(ranked_species)),
          " ranked by mean biomass)"
        )
      ) +
      theme_bw() +
      theme(
        plot.margin = margin(t = 20, r = 15, b = 10, l = 10),
        axis.text.x = element_text(angle = 45, hjust = 1, size = 9),
        axis.text.y = element_text(size = 9),
        strip.text = element_text(size = 10),
        panel.spacing.y = unit(1.2, "lines"),
        legend.position = "bottom"
      )
  })

  for (p in plots) {
    print(p)
  }

  invisible(plots)
}

## Generate separate biomass plots for each of the four INPFC subareas
plot_subarea_species_biomass("Western Aleutians")
plot_subarea_species_biomass("Central Aleutians")
plot_subarea_species_biomass("Eastern Aleutians")
plot_subarea_species_biomass("Southern Bering Sea")

## -------------------------------------------------------------------------
## Separate species biomass plots by depth bin
## -------------------------------------------------------------------------

plot_depth_species_biomass <- function(depth_name, species_per_plot = 11) {
  ranked_species <- biomass_report_comparison |>
    filter(AREA_TYPE == "DEPTH", DESCRIPTION == depth_name) |>
    group_by(REPORT_NAME) |>
    summarise(MEAN_BIOMASS = mean(BIOMASS_MT_CURRENT, na.rm = TRUE), .groups = "drop") |>
    arrange(desc(MEAN_BIOMASS)) |>
    pull(REPORT_NAME)

  species_chunks <- split(
    ranked_species,
    ceiling(seq_along(ranked_species) / species_per_plot)
  )

  plots <- lapply(seq_along(species_chunks), function(i) {
    chunk_spp <- species_chunks[[i]]
    depth_df <- biomass_report_comparison |>
      filter(AREA_TYPE == "DEPTH", DESCRIPTION == depth_name, REPORT_NAME %in% chunk_spp) |>
      pivot_longer(
        cols = c(BIOMASS_MT_CURRENT, BIOMASS_MT_2030),
        names_to = "DESIGN",
        values_to = "BIOMASS_MT"
      ) |>
      mutate(
        DESIGN = recode(
          DESIGN,
          "BIOMASS_MT_CURRENT" = "Current design (1991-2026)",
          "BIOMASS_MT_2030" = "New design (2030)"
        ),
        REPORT_NAME = factor(REPORT_NAME, levels = chunk_spp)
      )

    ggplot(depth_df, aes(x = YEAR, y = BIOMASS_MT / 1000, color = DESIGN, linetype = DESIGN)) +
      geom_line(linewidth = 0.8) +
      geom_point(size = 1.3) +
      scale_x_continuous(breaks = c(1991, 2000, 2010, 2020, 2026)) +
      facet_wrap(~ REPORT_NAME, scales = "free_y", ncol = 3) +
      labs(
        x = "Survey year",
        y = "Biomass (1,000 mt)",
        color = "Stratum design",
        linetype = "Stratum design",
        title = paste0(depth_name, " - Taxa Biomass (1991-2026)"),
        subtitle = paste0(
          "Set ", i, " of ", length(species_chunks),
          " (Species ", (i - 1) * species_per_plot + 1, "-",
          min(i * species_per_plot, length(ranked_species)),
          " ranked by mean biomass)"
        )
      ) +
      theme_bw() +
      theme(
        plot.margin = margin(t = 20, r = 15, b = 10, l = 10),
        axis.text.x = element_text(angle = 45, hjust = 1, size = 9),
        axis.text.y = element_text(size = 9),
        strip.text = element_text(size = 10),
        panel.spacing.y = unit(1.2, "lines"),
        legend.position = "bottom"
      )
  })

  for (p in plots) {
    print(p)
  }

  invisible(plots)
}

## Generate separate biomass plots for each of the four depth bins
plot_depth_species_biomass("All areas 1-100 meters")
plot_depth_species_biomass("All areas 101-200 meters")
plot_depth_species_biomass("All areas 201-300 meters")
plot_depth_species_biomass("All areas 301-500 meters")

## -------------------------------------------------------------------------
## Separate species biomass plots for the entire AI region
## -------------------------------------------------------------------------

plot_region_species_biomass <- function(species_per_plot = 11) {
  ranked_species <- biomass_report_comparison |>
    filter(AREA_TYPE == "REGION") |>
    group_by(REPORT_NAME) |>
    summarise(MEAN_BIOMASS = mean(BIOMASS_MT_CURRENT, na.rm = TRUE), .groups = "drop") |>
    arrange(desc(MEAN_BIOMASS)) |>
    pull(REPORT_NAME)

  species_chunks <- split(
    ranked_species,
    ceiling(seq_along(ranked_species) / species_per_plot)
  )

  plots <- lapply(seq_along(species_chunks), function(i) {
    chunk_spp <- species_chunks[[i]]
    reg_df <- biomass_report_comparison |>
      filter(AREA_TYPE == "REGION", REPORT_NAME %in% chunk_spp) |>
      pivot_longer(
        cols = c(BIOMASS_MT_CURRENT, BIOMASS_MT_2030),
        names_to = "DESIGN",
        values_to = "BIOMASS_MT"
      ) |>
      mutate(
        DESIGN = recode(
          DESIGN,
          "BIOMASS_MT_CURRENT" = "Current design (1991-2026)",
          "BIOMASS_MT_2030" = "New design (2030)"
        ),
        REPORT_NAME = factor(REPORT_NAME, levels = chunk_spp)
      )

    ggplot(reg_df, aes(x = YEAR, y = BIOMASS_MT / 1000, color = DESIGN, linetype = DESIGN)) +
      geom_line(linewidth = 0.8) +
      geom_point(size = 1.3) +
      scale_x_continuous(breaks = c(1991, 2000, 2010, 2020, 2026)) +
      facet_wrap(~ REPORT_NAME, scales = "free_y", ncol = 3) +
      labs(
        x = "Survey year",
        y = "Biomass (1,000 mt)",
        color = "Stratum design",
        linetype = "Stratum design",
        title = "AI Region - Taxa Biomass (1991-2026)",
        subtitle = paste0(
          "Set ", i, " of ", length(species_chunks),
          " (Species ", (i - 1) * species_per_plot + 1, "-",
          min(i * species_per_plot, length(ranked_species)),
          " ranked by mean biomass)"
        )
      ) +
      theme(
        plot.margin = margin(t = 20, r = 15, b = 10, l = 10),
        axis.text.x = element_text(angle = 45, hjust = 1, size = 9),
        axis.text.y = element_text(size = 9),
        strip.text = element_text(size = 10),
        panel.spacing.y = unit(1.2, "lines"),
        legend.position = "bottom"
      )
  })

  for (p in plots) {
    print(p)
  }

  invisible(plots)
}

## Generate separate biomass plots for the entire AI region
plot_region_species_biomass()

## -------------------------------------------------------------------------
## 4. Spatial polygon boundary comparison (2026 akgfmaps vs. ai_strata_2030)
## -------------------------------------------------------------------------

ai_base_2026 <- akgfmaps::get_base_layers(
  select.region = "ai",
  set.crs = sf::st_crs(ai_strata_2030)
)

ai_strata_2026 <- ai_base_2026$survey.strata |>
  sf::st_make_valid() |>
  mutate(STRATUM = as.integer(STRATUM))

ai_strata_2030_valid <- ai_strata_2030 |>
  sf::st_make_valid() |>
  mutate(STRATUM = as.integer(AREA_ID))

## Pairwise polygon intersection across all 2026 and 2030 strata
strata_ix <- suppressWarnings(
  sf::st_intersection(
    ai_strata_2026 |> select(STRATUM_2026 = STRATUM),
    ai_strata_2030_valid |> select(STRATUM_2030 = STRATUM)
  )
) |>
  mutate(IX_AREA_KM2 = as.numeric(sf::st_area(geometry)) / 1e6) |>
  sf::st_drop_geometry()

## Per-stratum spatial boundary breakdown
strata_spatial_comparison <- strata_comparison |>
  select(STRATUM, AREA_NAME, DEPTH_RANGE) |>
  left_join(
    ai_strata_2026 |>
      mutate(POLY_KM2_2026 = as.numeric(sf::st_area(ai_strata_2026)) / 1e6) |>
      sf::st_drop_geometry() |>
      select(STRATUM, POLY_KM2_2026),
    by = "STRATUM"
  ) |>
  left_join(
    ai_strata_2030_valid |>
      mutate(POLY_KM2_2030 = as.numeric(sf::st_area(ai_strata_2030_valid)) / 1e6) |>
      sf::st_drop_geometry() |>
      select(STRATUM, POLY_KM2_2030),
    by = "STRATUM"
  ) |>
  left_join(
    strata_ix |>
      filter(STRATUM_2026 == STRATUM_2030) |>
      select(STRATUM = STRATUM_2026, SAME_STRATUM_KM2 = IX_AREA_KM2),
    by = "STRATUM"
  ) |>
  left_join(
    strata_ix |>
      filter(STRATUM_2026 != STRATUM_2030) |>
      group_by(STRATUM = STRATUM_2026) |>
      summarise(LOST_TO_OTHER_STRATA_KM2 = sum(IX_AREA_KM2), .groups = "drop"),
    by = "STRATUM"
  ) |>
  left_join(
    strata_ix |>
      filter(STRATUM_2026 != STRATUM_2030) |>
      group_by(STRATUM = STRATUM_2030) |>
      summarise(GAINED_FROM_OTHER_STRATA_KM2 = sum(IX_AREA_KM2), .groups = "drop"),
    by = "STRATUM"
  ) |>
  mutate(
    across(
      c(SAME_STRATUM_KM2, LOST_TO_OTHER_STRATA_KM2, GAINED_FROM_OTHER_STRATA_KM2),
      ~ replace_na(.x, 0)
    ),
    LOST_OUTSIDE_FOOTPRINT_KM2 = pmax(
      0,
      POLY_KM2_2026 - SAME_STRATUM_KM2 - LOST_TO_OTHER_STRATA_KM2
    ),
    GAINED_OUTSIDE_FOOTPRINT_KM2 = pmax(
      0,
      POLY_KM2_2030 - SAME_STRATUM_KM2 - GAINED_FROM_OTHER_STRATA_KM2
    ),
    PCT_2026_RETAINED = 100 * SAME_STRATUM_KM2 / POLY_KM2_2026
  )

## Plot 4: Spatial boundary turnover per stratum (Gained vs. Lost components)
ggplot(
  strata_spatial_comparison |>
    mutate(
      LOST_TO_OTHER_STRATA_KM2 = -LOST_TO_OTHER_STRATA_KM2,
      LOST_OUTSIDE_FOOTPRINT_KM2 = -LOST_OUTSIDE_FOOTPRINT_KM2,
      NET_DIFF_KM2 = POLY_KM2_2030 - POLY_KM2_2026,
      STRATUM = fct_reorder(as.character(STRATUM), NET_DIFF_KM2)
    ) |>
    pivot_longer(
      cols = c(
        GAINED_FROM_OTHER_STRATA_KM2,
        GAINED_OUTSIDE_FOOTPRINT_KM2,
        LOST_TO_OTHER_STRATA_KM2,
        LOST_OUTSIDE_FOOTPRINT_KM2
      ),
      names_to = "CHANGE_TYPE",
      values_to = "AREA_KM2"
    ) |>
    mutate(
      CHANGE_TYPE = recode(
        CHANGE_TYPE,
        "GAINED_FROM_OTHER_STRATA_KM2" = "Gained from adjacent strata",
        "GAINED_OUTSIDE_FOOTPRINT_KM2" = "Added outside 1991 footprint",
        "LOST_TO_OTHER_STRATA_KM2" = "Lost to adjacent strata",
        "LOST_OUTSIDE_FOOTPRINT_KM2" = "Removed outside 2030 footprint"
      )
    ),
  aes(x = AREA_KM2, y = STRATUM, fill = CHANGE_TYPE)
) +
  geom_col() +
  geom_vline(xintercept = 0, linetype = "dashed") +
  facet_wrap(~ DEPTH_RANGE, scales = "free_y", ncol = 2) +
  labs(
    x = "Polygon area gained (+) or lost (-), km²",
    y = "Stratum ID",
    fill = "Boundary change",
    title = "Spatial Polygon Boundary Turnover (1991 vs. 2030)"
  ) +
  theme_bw(base_size = 16)

## Build spatial polygon layer classifying footprint changes
ix_sf <- suppressWarnings(
  sf::st_intersection(
    ai_strata_2026 |> select(STRATUM_2026 = STRATUM),
    ai_strata_2030_valid |> select(STRATUM_2030 = STRATUM, AREA_NAME)
  )
) |>
  mutate(
    CHANGE_CATEGORY = if_else(
      STRATUM_2026 == STRATUM_2030,
      "Unchanged stratum",
      "Reclassified between strata"
    )
  ) |>
  select(STRATUM = STRATUM_2030, CHANGE_CATEGORY) |>
  sf::st_make_valid()

footprint_2026_union <- sf::st_union(ai_strata_2026)
footprint_2030_union <- sf::st_union(ai_strata_2030_valid)

added_sf <- suppressWarnings(
  sf::st_difference(
    ai_strata_2030_valid |> select(STRATUM),
    footprint_2026_union
  )
) |>
  mutate(CHANGE_CATEGORY = "Added outside 1991 footprint") |>
  select(STRATUM, CHANGE_CATEGORY) |>
  sf::st_make_valid()

removed_sf <- suppressWarnings(
  sf::st_difference(
    ai_strata_2026 |> select(STRATUM),
    footprint_2030_union
  )
) |>
  mutate(CHANGE_CATEGORY = "Removed outside 2030 footprint") |>
  select(STRATUM, CHANGE_CATEGORY) |>
  sf::st_make_valid()

sf::st_geometry(ix_sf) <- "geometry"
sf::st_geometry(added_sf) <- "geometry"
sf::st_geometry(removed_sf) <- "geometry"

stratum_inpfc <- gapindex_data$subarea |>
  as_tibble() |>
  filter(AREA_TYPE == "INPFC") |>
  select(AREA_ID, INPFC_AREA = AREA_NAME) |>
  inner_join(
    as_tibble(gapindex_data$stratum_groups) |> select(AREA_ID, STRATUM),
    by = "AREA_ID"
  ) |>
  select(STRATUM, INPFC_AREA)

footprint_change_sf <- bind_rows(ix_sf, added_sf, removed_sf) |>
  filter(!sf::st_is_empty(geometry)) |>
  left_join(stratum_inpfc, by = "STRATUM") |>
  mutate(
    CHANGE_CATEGORY = factor(
      CHANGE_CATEGORY,
      levels = c(
        "Unchanged stratum",
        "Reclassified between strata",
        "Added outside 1991 footprint",
        "Removed outside 2030 footprint"
      )
    )
  )

## Calculate area and percentage for each boundary change category across the full AI region
region_spatial_comparison <- footprint_change_sf |>
  mutate(AREA_KM2 = as.numeric(sf::st_area(geometry)) / 1e6) |>
  sf::st_drop_geometry() |>
  group_by(CHANGE_CATEGORY) |>
  summarise(AREA_KM2 = sum(AREA_KM2), .groups = "drop") |>
  mutate(
    AREA_KM2_2026 = subarea_comparison$AREA_KM2_2026[subarea_comparison$AREA_TYPE == "REGION"],
    AREA_KM2_2030 = subarea_comparison$AREA_KM2_2030[subarea_comparison$AREA_TYPE == "REGION"],
    PCT_OF_2026 = 100 * AREA_KM2 / AREA_KM2_2026,
    PCT_OF_2030 = 100 * AREA_KM2 / AREA_KM2_2030,
    CATEGORY_LABEL = sprintf(
      "%s: %s km² (%.1f%%)",
      CHANGE_CATEGORY,
      format(round(AREA_KM2, 0), big.mark = ",", trim = TRUE),
      PCT_OF_2026
    )
  )

## Plot 5: Full-region map of added, removed, and reclassified polygons with area and % labels
ggplot(
  footprint_change_sf |>
    left_join(
      region_spatial_comparison |> select(CHANGE_CATEGORY, CATEGORY_LABEL),
      by = "CHANGE_CATEGORY"
    ) |>
    mutate(
      CATEGORY_LABEL = factor(
        CATEGORY_LABEL,
        levels = region_spatial_comparison$CATEGORY_LABEL[
          region_spatial_comparison$CHANGE_CATEGORY != "Unchanged stratum"
        ]
      )
    )
) +
  geom_sf(
    data = ai_base_2026$akland,
    fill = "grey35",
    color = NA
  ) +
  geom_sf(
    data = footprint_change_sf |> filter(CHANGE_CATEGORY == "Unchanged stratum"),
    fill = "grey82",
    color = NA
  ) +
  geom_sf(
    data = footprint_change_sf |>
      filter(CHANGE_CATEGORY != "Unchanged stratum") |>
      left_join(
        region_spatial_comparison |> select(CHANGE_CATEGORY, CATEGORY_LABEL),
        by = "CHANGE_CATEGORY"
      ) |>
      mutate(
        CATEGORY_LABEL = factor(
          CATEGORY_LABEL,
          levels = region_spatial_comparison$CATEGORY_LABEL[
            region_spatial_comparison$CHANGE_CATEGORY != "Unchanged stratum"
          ]
        )
      ),
    aes(fill = CATEGORY_LABEL),
    color = NA
  ) +
  coord_sf(
    xlim = ai_base_2026$plot.boundary$x,
    ylim = ai_base_2026$plot.boundary$y
  ) +
  scale_fill_manual(values = c("#1B9E77", "#D95F02", "#7570B3")) +
  guides(fill = guide_legend(ncol = 1, title.position = "top")) +
  labs(
    fill = "Boundary change (% of 1991 regional footprint)",
    title = "AI Survey Footprint Changes (1991 vs. 2030)",
    subtitle = sprintf(
      "Unchanged stratum (light grey): %s km² (%.1f%% of 1991 area)",
      format(
        round(
          region_spatial_comparison$AREA_KM2[
            region_spatial_comparison$CHANGE_CATEGORY == "Unchanged stratum"
          ],
          0
        ),
        big.mark = ",",
        trim = TRUE
      ),
      region_spatial_comparison$PCT_OF_2026[
        region_spatial_comparison$CHANGE_CATEGORY == "Unchanged stratum"
      ]
    )
  ) +
  theme_minimal(base_size = 14) +
  theme(legend.position = "bottom")

dir.create(here::here("analysis", "ai_analysis_2030", "plots"), showWarnings = FALSE, recursive = TRUE)

ggsave(
  filename = here::here("analysis", "ai_analysis_2030", "plots", "footprint_change_region.png"),
  width = 14,
  height = 8,
  dpi = 300
)

## Calculate area and percentage for each boundary change category by INPFC subarea
subarea_spatial_comparison <- footprint_change_sf |>
  mutate(AREA_KM2 = as.numeric(sf::st_area(geometry)) / 1e6) |>
  sf::st_drop_geometry() |>
  group_by(INPFC_AREA, CHANGE_CATEGORY) |>
  summarise(AREA_KM2 = sum(AREA_KM2), .groups = "drop") |>
  left_join(
    subarea_comparison |>
      filter(AREA_TYPE == "INPFC") |>
      select(INPFC_AREA = AREA_NAME, AREA_KM2_2026, AREA_KM2_2030),
    by = "INPFC_AREA"
  ) |>
  mutate(
    INPFC_AREA = factor(
      INPFC_AREA,
      levels = c(
        "Western Aleutians",
        "Central Aleutians",
        "Eastern Aleutians",
        "Southern Bering Sea"
      )
    ),
    PCT_OF_2026 = 100 * AREA_KM2 / AREA_KM2_2026,
    PCT_OF_2030 = 100 * AREA_KM2 / AREA_KM2_2030
  ) |>
  arrange(INPFC_AREA, CHANGE_CATEGORY)

## Helper to map footprint changes for a single INPFC subarea with area and % labels
plot_subarea_footprint <- function(subarea_name, save_plot = TRUE, width = 12, height = 7, dpi = 300) {
  subarea_stats <- subarea_spatial_comparison |>
    filter(INPFC_AREA == subarea_name) |>
    mutate(
      CATEGORY_LABEL = sprintf(
        "%s: %s km² (%.1f%%)",
        CHANGE_CATEGORY,
        format(round(AREA_KM2, 0), big.mark = ",", trim = TRUE),
        PCT_OF_2026
      )
    )

  unchanged_stat <- subarea_stats |>
    filter(CHANGE_CATEGORY == "Unchanged stratum")

  subarea_sf <- footprint_change_sf |>
    filter(INPFC_AREA == subarea_name) |>
    left_join(
      subarea_stats |> select(CHANGE_CATEGORY, CATEGORY_LABEL),
      by = "CHANGE_CATEGORY"
    ) |>
    mutate(
      CATEGORY_LABEL = factor(
        CATEGORY_LABEL,
        levels = subarea_stats$CATEGORY_LABEL[
          subarea_stats$CHANGE_CATEGORY != "Unchanged stratum"
        ]
      )
    )

  bbox <- sf::st_bbox(subarea_sf)

  p <- ggplot(subarea_sf) +
    geom_sf(
      data = ai_base_2026$akland,
      fill = "grey35",
      color = NA
    ) +
    geom_sf(
      data = subarea_sf |> filter(CHANGE_CATEGORY == "Unchanged stratum"),
      fill = "grey82",
      color = NA
    ) +
    geom_sf(
      data = subarea_sf |> filter(CHANGE_CATEGORY != "Unchanged stratum"),
      aes(fill = CATEGORY_LABEL),
      color = NA
    ) +
    coord_sf(
      xlim = c(bbox["xmin"], bbox["xmax"]),
      ylim = c(bbox["ymin"], bbox["ymax"])
    ) +
    scale_fill_manual(values = c("#1B9E77", "#D95F02", "#7570B3")) +
    guides(fill = guide_legend(ncol = 1, title.position = "top")) +
    labs(
      fill = "Boundary change (% of 1991 subarea)",
      title = paste0(subarea_name, ": Footprint Changes (1991 vs. 2030)"),
      subtitle = sprintf(
        "Unchanged stratum (light grey): %s km² (%.1f%% of 1991 area)",
        format(round(unchanged_stat$AREA_KM2, 0), big.mark = ",", trim = TRUE),
        unchanged_stat$PCT_OF_2026
      )
    ) +
    theme_minimal(base_size = 14) +
    theme(legend.position = "bottom")

  if (save_plot) {
    fname <- tolower(gsub(" ", "_", subarea_name))
    ggsave(
      filename = here::here(
        "analysis", "ai_analysis_2030", "plots",
        paste0("footprint_change_", fname, ".png")
      ),
      plot = p,
      width = width,
      height = height,
      dpi = dpi
    )
  }

  p
}

## Separate spatial maps for each of the four subareas
plot_subarea_footprint("Western Aleutians")
plot_subarea_footprint("Central Aleutians")
plot_subarea_footprint("Eastern Aleutians")
plot_subarea_footprint("Southern Bering Sea")

## -------------------------------------------------------------------------
## 5. Trawlability status comparison (2026 vs. 2030 station grids)
## -------------------------------------------------------------------------

ai_stations_2026 <- sf::st_read(
  dsn = here::here("data", "current_ai_stations.gpkg"),
  quiet = TRUE
)

ai_stations_2030 <- sf::st_read(
  dsn = here::here("data", "ai_stations_2030.gpkg"),
  quiet = TRUE
)

stns_2026_df <- ai_stations_2026 |>
  sf::st_drop_geometry() |>
  as_tibble() |>
  mutate(
    TRAWLABLE = coalesce(TRAWLABLE, "UNK"),
    AREA_KM2 = AREA_M2 / 1e6
  )

stns_2030_df <- ai_stations_2030 |>
  sf::st_drop_geometry() |>
  as_tibble() |>
  mutate(
    TRAWLABLE = coalesce(TRAWLABLE, "UNK"),
    AREA_KM2 = as.numeric(AREA_KM2)
  )

## Regional and subarea trawlability comparison
trawl_region_comparison <- stns_2026_df |>
  group_by(TRAWLABLE) |>
  summarise(
    N_STATIONS_2026 = n(),
    AREA_KM2_2026 = sum(AREA_KM2),
    .groups = "drop"
  ) |>
  full_join(
    stns_2030_df |>
      group_by(TRAWLABLE) |>
      summarise(
        N_STATIONS_2030 = n(),
        AREA_KM2_2030 = sum(AREA_KM2),
        .groups = "drop"
      ),
    by = "TRAWLABLE"
  ) |>
  mutate(
    SUBAREA = "All AI Region",
    TRAWLABLE_STATUS = factor(
      recode(
        TRAWLABLE,
        "Y" = "Trawlable (Y)",
        "N" = "Untrawlable (N)",
        "UNK" = "Unknown (UNK)"
      ),
      levels = c("Trawlable (Y)", "Untrawlable (N)", "Unknown (UNK)")
    ),
    DIFF_STATIONS = N_STATIONS_2030 - N_STATIONS_2026,
    PCT_CHANGE_STATIONS = 100 * DIFF_STATIONS / N_STATIONS_2026,
    DIFF_KM2 = AREA_KM2_2030 - AREA_KM2_2026,
    PCT_CHANGE_KM2 = 100 * DIFF_KM2 / AREA_KM2_2026
  )

trawl_subarea_comparison <- stns_2026_df |>
  left_join(
    strata_comparison |> select(STRATUM, SUBAREA, DEPTH_RANGE),
    by = "STRATUM"
  ) |>
  group_by(SUBAREA, TRAWLABLE) |>
  summarise(
    N_STATIONS_2026 = n(),
    AREA_KM2_2026 = sum(AREA_KM2),
    .groups = "drop"
  ) |>
  full_join(
    stns_2030_df |>
      left_join(
        strata_comparison |> select(STRATUM, SUBAREA, DEPTH_RANGE),
        by = "STRATUM"
      ) |>
      group_by(SUBAREA, TRAWLABLE) |>
      summarise(
        N_STATIONS_2030 = n(),
        AREA_KM2_2030 = sum(AREA_KM2),
        .groups = "drop"
      ),
    by = c("SUBAREA", "TRAWLABLE")
  ) |>
  mutate(
    TRAWLABLE_STATUS = factor(
      recode(
        TRAWLABLE,
        "Y" = "Trawlable (Y)",
        "N" = "Untrawlable (N)",
        "UNK" = "Unknown (UNK)"
      ),
      levels = c("Trawlable (Y)", "Untrawlable (N)", "Unknown (UNK)")
    ),
    DIFF_STATIONS = N_STATIONS_2030 - N_STATIONS_2026,
    PCT_CHANGE_STATIONS = 100 * DIFF_STATIONS / N_STATIONS_2026,
    DIFF_KM2 = AREA_KM2_2030 - AREA_KM2_2026,
    PCT_CHANGE_KM2 = 100 * DIFF_KM2 / AREA_KM2_2026
  )

## Depth range trawlability comparison
trawl_depth_comparison <- stns_2026_df |>
  left_join(
    strata_comparison |> select(STRATUM, SUBAREA, DEPTH_RANGE),
    by = "STRATUM"
  ) |>
  group_by(DEPTH_RANGE, TRAWLABLE) |>
  summarise(
    N_STATIONS_2026 = n(),
    AREA_KM2_2026 = sum(AREA_KM2),
    .groups = "drop"
  ) |>
  full_join(
    stns_2030_df |>
      left_join(
        strata_comparison |> select(STRATUM, SUBAREA, DEPTH_RANGE),
        by = "STRATUM"
      ) |>
      group_by(DEPTH_RANGE, TRAWLABLE) |>
      summarise(
        N_STATIONS_2030 = n(),
        AREA_KM2_2030 = sum(AREA_KM2),
        .groups = "drop"
      ),
    by = c("DEPTH_RANGE", "TRAWLABLE")
  ) |>
  mutate(
    TRAWLABLE_STATUS = factor(
      recode(
        TRAWLABLE,
        "Y" = "Trawlable (Y)",
        "N" = "Untrawlable (N)",
        "UNK" = "Unknown (UNK)"
      ),
      levels = c("Trawlable (Y)", "Untrawlable (N)", "Unknown (UNK)")
    ),
    DIFF_STATIONS = N_STATIONS_2030 - N_STATIONS_2026,
    PCT_CHANGE_STATIONS = 100 * DIFF_STATIONS / N_STATIONS_2026,
    DIFF_KM2 = AREA_KM2_2030 - AREA_KM2_2026,
    PCT_CHANGE_KM2 = 100 * DIFF_KM2 / AREA_KM2_2026
  )

## Plot 7a: Regional and subarea area change (km² and %) by trawlability status
ggplot(
  bind_rows(
    trawl_region_comparison |> mutate(SUBAREA = as.character(SUBAREA)),
    trawl_subarea_comparison |> mutate(SUBAREA = as.character(SUBAREA))
  ) |>
    mutate(
      SUBAREA = factor(
        SUBAREA,
        levels = rev(c(
          "All AI Region",
          "Western Aleutians",
          "Central Aleutians",
          "Eastern Aleutians",
          "Southern Bering Sea"
        ))
      ),
      CHANGE_LABEL = sprintf("%+.0f km² (%+.1f%%)", DIFF_KM2, PCT_CHANGE_KM2)
    ),
  aes(x = DIFF_KM2, y = SUBAREA)
) +
  geom_col() +
  geom_text(
    aes(
      label = CHANGE_LABEL,
      hjust = if_else(DIFF_KM2 >= 0, -0.06, 1.06)
    ),
    size = 5.0
  ) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  scale_x_continuous(expand = expansion(mult = c(0.60, 0.60))) +
  facet_wrap(~ TRAWLABLE_STATUS, scales = "free_x", ncol = 1) +
  labs(
    x = "Area change (1991 to 2030, km²)",
    y = NULL,
    title = "Footprint Change by Trawlability Status Across Region and Subareas"
  ) +
  theme_bw(base_size = 16)

## Plot 7b: Depth range area change (km² and %) by trawlability status
ggplot(
  trawl_depth_comparison |>
    mutate(
      DEPTH_RANGE = fct_rev(DEPTH_RANGE),
      CHANGE_LABEL = sprintf("%+.0f km² (%+.1f%%)", DIFF_KM2, PCT_CHANGE_KM2)
    ),
  aes(x = DIFF_KM2, y = DEPTH_RANGE)
) +
  geom_col() +
  geom_text(
    aes(
      label = CHANGE_LABEL,
      hjust = if_else(DIFF_KM2 >= 0, -0.06, 1.06)
    ),
    size = 5.0
  ) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  scale_x_continuous(expand = expansion(mult = c(0.60, 0.60))) +
  facet_wrap(~ TRAWLABLE_STATUS, scales = "free_x", ncol = 1) +
  labs(
    x = "Area change (1991 to 2030, km²)",
    y = "Depth range",
    title = "Footprint Change by Trawlability Status and Depth Range"
  ) +
  theme_bw(base_size = 16)

## Individual stratum trawlability comparison
trawl_stratum_comparison <- expand_grid(
  STRATUM = unique(strata_comparison$STRATUM),
  TRAWLABLE = c("Y", "N", "UNK")
) |>
  left_join(
    strata_comparison |> select(STRATUM, AREA_NAME, SUBAREA, DEPTH_RANGE),
    by = "STRATUM"
  ) |>
  left_join(
    stns_2026_df |>
      group_by(STRATUM, TRAWLABLE) |>
      summarise(
        N_STATIONS_2026 = n(),
        AREA_KM2_2026 = sum(AREA_KM2),
        .groups = "drop"
      ),
    by = c("STRATUM", "TRAWLABLE")
  ) |>
  left_join(
    stns_2030_df |>
      group_by(STRATUM, TRAWLABLE) |>
      summarise(
        N_STATIONS_2030 = n(),
        AREA_KM2_2030 = sum(AREA_KM2),
        .groups = "drop"
      ),
    by = c("STRATUM", "TRAWLABLE")
  ) |>
  mutate(
    across(c(N_STATIONS_2026, N_STATIONS_2030), ~ replace_na(.x, 0L)),
    across(c(AREA_KM2_2026, AREA_KM2_2030), ~ replace_na(.x, 0)),
    TRAWLABLE_STATUS = factor(
      recode(
        TRAWLABLE,
        "Y" = "Trawlable (Y)",
        "N" = "Untrawlable (N)",
        "UNK" = "Unknown (UNK)"
      ),
      levels = c("Trawlable (Y)", "Untrawlable (N)", "Unknown (UNK)")
    ),
    DIFF_STATIONS = N_STATIONS_2030 - N_STATIONS_2026,
    PCT_CHANGE_STATIONS = if_else(
      N_STATIONS_2026 > 0,
      100 * DIFF_STATIONS / N_STATIONS_2026,
      NA_real_
    ),
    DIFF_KM2 = AREA_KM2_2030 - AREA_KM2_2026,
    PCT_CHANGE_KM2 = if_else(
      AREA_KM2_2026 > 0,
      100 * DIFF_KM2 / AREA_KM2_2026,
      NA_real_
    )
  )

## Plot 7c: Stratum-level area change (km²) broken down by trawlability status
ggplot(
  trawl_stratum_comparison |>
    group_by(STRATUM) |>
    mutate(NET_DIFF_KM2 = sum(DIFF_KM2)) |>
    ungroup() |>
    mutate(STRATUM = fct_reorder(as.character(STRATUM), NET_DIFF_KM2)),
  aes(x = DIFF_KM2, y = STRATUM, fill = TRAWLABLE_STATUS)
) +
  geom_col() +
  geom_vline(xintercept = 0, linetype = "dashed") +
  facet_wrap(~ DEPTH_RANGE, scales = "free_y", ncol = 2) +
  labs(
    x = "Area change (1991 to 2030, km²)",
    y = "Stratum ID",
    fill = "Trawlability",
    title = "Stratum Footprint Change by Trawlability Status and Depth Range"
  ) +
  theme_bw(base_size = 16) +
  theme(legend.position = "bottom")

## Plot 7d: Stratum-level percentage change in Trawlable (Y) area colored by subarea
ggplot(
  trawl_stratum_comparison |>
    filter(TRAWLABLE == "Y") |>
    mutate(STRATUM = fct_reorder(as.character(STRATUM), PCT_CHANGE_KM2)),
  aes(x = PCT_CHANGE_KM2, y = STRATUM, fill = SUBAREA)
) +
  geom_col() +
  geom_vline(xintercept = 0, linetype = "dashed") +
  facet_wrap(~ DEPTH_RANGE, scales = "free_y", ncol = 2) +
  scale_fill_manual(values = c("#E69F00", "#56B4E9", "#009E73", "#CC79A7")) +
  labs(
    x = "Trawlable (Y) area change (%)",
    y = "Stratum ID",
    fill = "Subarea",
    title = "Stratum Percentage Change in Trawlable (Y) Area by Depth Range"
  ) +
  theme_bw(base_size = 16) +
  theme(legend.position = "bottom")

## -------------------------------------------------------------------------
## 6. Haul depth range, footprint, and performance code evaluation
## -------------------------------------------------------------------------

racebase_haul <- read.csv(here::here("data", "racebase_ai_haul.csv"))

stratum_depths <- ai_strata_2030 |>
  sf::st_drop_geometry() |>
  as_tibble() |>
  select(STRATUM = AREA_ID, DEPTH_MIN_M, DEPTH_MAX_M)

hauls_coords <- racebase_haul |>
  as_tibble() |>
  mutate(
    YEAR = floor(CRUISE / 100),
    LON_START = coalesce(START_LONGITUDE, END_LONGITUDE),
    LAT_START = coalesce(START_LATITUDE, END_LATITUDE),
    HAS_COORDS = !is.na(LON_START) & !is.na(LAT_START)
  ) |>
  filter(HAS_COORDS) |>
  left_join(
    stratum_depths |>
      rename(ORIG_DEPTH_MIN = DEPTH_MIN_M, ORIG_DEPTH_MAX = DEPTH_MAX_M),
    by = "STRATUM"
  )

pts_start <- sf::st_as_sf(
  hauls_coords,
  coords = c("START_LONGITUDE", "START_LATITUDE"),
  crs = 4326
) |>
  sf::st_transform(sf::st_crs(ai_strata_2030_valid))

pts_end <- hauls_coords |>
  mutate(
    END_LON = coalesce(END_LONGITUDE, START_LONGITUDE),
    END_LAT = coalesce(END_LATITUDE, START_LATITUDE)
  ) |>
  sf::st_as_sf(coords = c("END_LON", "END_LAT"), crs = 4326) |>
  sf::st_transform(sf::st_crs(ai_strata_2030_valid))

coords_mid_mat <- (sf::st_coordinates(pts_start) + sf::st_coordinates(pts_end)) / 2

pts_mid <- hauls_coords |>
  mutate(X_MID = coords_mid_mat[, 1], Y_MID = coords_mid_mat[, 2]) |>
  sf::st_as_sf(
    coords = c("X_MID", "Y_MID"),
    crs = sf::st_crs(ai_strata_2030_valid)
  )

join_2026_mid <- sf::st_join(
  pts_mid |> select(HAULJOIN),
  ai_strata_2026 |> select(STRATUM_2026_MID = STRATUM)
) |>
  sf::st_drop_geometry() |>
  distinct(HAULJOIN, .keep_all = TRUE)

join_2030_mid <- sf::st_join(
  pts_mid |> select(HAULJOIN),
  ai_strata_2030_valid |>
    select(
      STRATUM_2030_MID = STRATUM,
      NEW_MIN_MID = DEPTH_MIN_M,
      NEW_MAX_MID = DEPTH_MAX_M
    )
) |>
  sf::st_drop_geometry() |>
  distinct(HAULJOIN, .keep_all = TRUE)

hauls_eval <- hauls_coords |>
  left_join(join_2026_mid, by = "HAULJOIN") |>
  left_join(join_2030_mid, by = "HAULJOIN") |>
  mutate(
    IN_ORIG_DEPTH_BOT = !is.na(BOTTOM_DEPTH) & !is.na(ORIG_DEPTH_MIN) &
      BOTTOM_DEPTH >= ORIG_DEPTH_MIN & BOTTOM_DEPTH <= ORIG_DEPTH_MAX,
    IN_NEW_DEPTH_BOT = !is.na(BOTTOM_DEPTH) & !is.na(NEW_MIN_MID) &
      BOTTOM_DEPTH >= NEW_MIN_MID & BOTTOM_DEPTH <= NEW_MAX_MID,
    IN_ORIG_DEPTH_GEAR = !is.na(GEAR_DEPTH) & !is.na(ORIG_DEPTH_MIN) &
      GEAR_DEPTH >= ORIG_DEPTH_MIN & GEAR_DEPTH <= ORIG_DEPTH_MAX,
    IN_NEW_DEPTH_GEAR = !is.na(GEAR_DEPTH) & !is.na(NEW_MIN_MID) &
      GEAR_DEPTH >= NEW_MIN_MID & GEAR_DEPTH <= NEW_MAX_MID
  )

hauls_abund <- hauls_eval |>
  filter(HAULJOIN %in% gapindex_data$haul$HAULJOIN)

## Classify flagged survey tows from Questions 1-4 (1991-2026 HAUL_TYPE == 3)
flagged_tows_sf <- pts_mid |>
  select(HAULJOIN) |>
  inner_join(
    hauls_eval |>
      filter(
        CRUISE >= 199100 & HAUL_TYPE == 3 & !is.na(STRATUM)
      ) |>
      mutate(
        TOW_CATEGORY = case_when(
          PERFORMANCE %in% c(-6.12) & IN_NEW_DEPTH_BOT ~
            "Q4: Neg. depth performance, in 2030 depth range",
          is.na(STRATUM_2030_MID) ~
            "Q3: Still outside 2030 footprint",
          is.na(STRATUM_2026_MID) & !is.na(STRATUM_2030_MID) ~
            "Q2: Outside 2026 footprint, now in 2030 footprint",
          IN_ORIG_DEPTH_BOT & !is.na(STRATUM_2030_MID) & !IN_NEW_DEPTH_BOT ~
            "Q1: In assigned depth range, outside 2030 depth range",
          TRUE ~ NA_character_
        ),
        ANY_STRATUM = coalesce(STRATUM_2030_MID, STRATUM_2026_MID, STRATUM)
      ) |>
      filter(!is.na(TOW_CATEGORY)) |>
      left_join(
        strata_comparison |> select(ANY_STRATUM = STRATUM, SUBAREA),
        by = "ANY_STRATUM"
      ),
    by = "HAULJOIN"
  ) |>
  mutate(
    TOW_CATEGORY = factor(
      TOW_CATEGORY,
      levels = c(
        "Q1: In assigned depth range, outside 2030 depth range",
        "Q2: Outside 1991 footprint, now in 2030 footprint",
        "Q3: Still outside 2030 footprint",
        "Q4: Neg. depth performance, in 2030 depth range"
      )
    )
  )

## Helper to map flagged tows on individual INPFC subareas
plot_subarea_flagged_tows <- function(subarea_name, save_plot = TRUE, width = 12, height = 7, dpi = 300) {
  subarea_poly <- ai_strata_2030_valid |>
    left_join(stratum_inpfc, by = "STRATUM") |>
    filter(INPFC_AREA == subarea_name)

  subarea_tows <- flagged_tows_sf |>
    filter(SUBAREA == subarea_name)

  bbox <- sf::st_bbox(bind_rows(
    subarea_poly |> select(geometry = geom),
    subarea_tows |> select(geometry)
  ))

  p <- ggplot(subarea_poly) +
    geom_sf(
      data = ai_base_2026$akland,
      fill = "grey35",
      color = NA
    ) +
    geom_sf(
      fill = "grey85",
      color = "grey60",
      linewidth = 0.2
    ) +
    geom_sf(
      data = subarea_tows,
      aes(color = TOW_CATEGORY),
      size = 2.6
    ) +
    scale_color_discrete(drop = FALSE) +
    coord_sf(
      xlim = c(bbox["xmin"], bbox["xmax"]),
      ylim = c(bbox["ymin"], bbox["ymax"])
    ) +
    guides(color = guide_legend(ncol = 1, title.position = "top")) +
    labs(
      color = "Flagged tow category",
      title = paste0(subarea_name, ": Flagged Tows (1991-2026 Survey Hauls)"),
      subtitle = sprintf("Total flagged tows in subarea: %d", nrow(subarea_tows))
    ) +
    theme_minimal(base_size = 14) +
    theme(legend.position = "bottom")

  if (save_plot) {
    fname <- tolower(gsub(" ", "_", subarea_name))
    ggsave(
      filename = here::here(
        "analysis", "ai_analysis_2030", "plots",
        paste0("flagged_tows_", fname, ".png")
      ),
      plot = p,
      width = width,
      height = height,
      dpi = dpi
    )
  }

  p
}

## Plot 8: Subarea maps of flagged tows from Questions 1-4
plot_subarea_flagged_tows("Western Aleutians")
plot_subarea_flagged_tows("Central Aleutians")
plot_subarea_flagged_tows("Eastern Aleutians")
plot_subarea_flagged_tows("Southern Bering Sea")
