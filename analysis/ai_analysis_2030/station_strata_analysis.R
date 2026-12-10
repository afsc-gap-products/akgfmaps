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

## -------------------------------------------------------------------------
## 0. Constants, Palettes, and Helper Functions
## -------------------------------------------------------------------------

plot_dir <- here::here("analysis", "ai_analysis_2030", "plots")
dir.create(plot_dir, showWarnings = FALSE, recursive = TRUE)

subarea_order <- c(
  "Western Aleutians",
  "Central Aleutians",
  "Eastern Aleutians",
  "Southern Bering Sea"
)

depth_range_order <- c("1-100 m", "101-200 m", "201-300 m", "301-500 m")

depth_order <- c(
  "All areas 1-100 meters",
  "All areas 101-200 meters",
  "All areas 201-300 meters",
  "All areas 301-500 meters"
)

focal_species <- c(
  "walleye pollock",
  "Pacific cod",
  "Pacific ocean perch",
  "Atka mackerel",
  "northern rockfish"
)

roundfishes <- c(
  "walleye pollock",
  "Pacific cod",
  "Atka mackerel",
  "sablefish"
)

rockfishes <- c(
  "northern rockfish",
  "Pacific ocean perch",
  "shortspine thornyhead",
  "blackspotted rockfish",
  "shortraker rockfish"
)

flatfishes <- c(
  "arrowtooth flounder",
  "northern rock sole",
  "Pacific halibut",
  "Kamchatka flounder",
  "flathead sole"
)

skates <- c(
  "Skates complex",
  "Alaska skate"
)

species_groups <- list(
  "Roundfishes" = roundfishes,
  "Rockfishes" = rockfishes,
  "Flatfishes" = flatfishes,
  "Skates" = skates
)

## Species-specific start years for taxonomic identification in the survey time series
species_start_years <- tibble::tribble(
  ~SPECIES_CODE, ~START_YEAR,
  10110L,        1992L, # arrowtooth flounder
  10112L,        1992L, # Kamchatka flounder
  10261L,        1996L, # northern rock sole
  10262L,        1996L, # southern rock sole
  30151L,        1996L, # dark rockfish
  30152L,        1996L, # dusky rockfish
  471L,          1999L, # Alaska skate
  30051L,        2006L, # rougheye rockfish
  30052L,        2006L  # blackspotted rockfish
)

## Color palettes
bathymetry_palette <- c("#0072B2", "#D55E00")
group_palette <- c("#0072B2", "#D55E00", "#009E73", "#CC79A7", "#E69F00")
subarea_fill_palette <- c(
  "Western Aleutians" = "#9ae4bf",
  "Central Aleutians" = "#7cc4ee",
  "Eastern Aleutians" = "#ebafe1",
  "Southern Bering Sea" = "#e2c586"
)
subarea_pattern_palette <- c(
  "Western Aleutians" = "crosshatch",
  "Central Aleutians" = "none",
  "Eastern Aleutians" = "circle",
  "Southern Bering Sea" = "stripe"
)
subarea_okabe_palette <- c("#E69F00", "#56B4E9", "#009E73", "#CC79A7")
boundary_change_palette <- c("#1B9E77", "#D95F02", "#7570B3")

## Filter out records prior to each species' start year
filter_species_start_years <- function(df, start_years = species_start_years) {
  df |>
    left_join(start_years, by = "SPECIES_CODE") |>
    filter(is.na(START_YEAR) | YEAR >= START_YEAR) |>
    select(-START_YEAR) |>
    as.data.table()
}

## Compute difference and percent change between current and 2030 biomass
add_biomass_diff_cols <- function(df) {
  df |>
    mutate(
      DIFF_BIOMASS_MT = BIOMASS_MT_2030 - BIOMASS_MT_CURRENT,
      PCT_CHANGE_BIOMASS = if_else(
        BIOMASS_MT_CURRENT > 0,
        100 * DIFF_BIOMASS_MT / BIOMASS_MT_CURRENT,
        NA_real_
      )
    )
}

## Pivot current and 2030 biomass columns to long format for plotting
pivot_bathymetry_long <- function(df) {
  df |>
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
    )
}


## -------------------------------------------------------------------------
## 1. Data Pull & Footprint Comparison (2026 vs. 2030 design)
## -------------------------------------------------------------------------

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
  channel = channel
)

## Pull new 2030 strata polygons once
ai_strata_2030 <- sf::st_read(
  dsn = here::here("analysis/ai_analysis_2030/data", "ai_strata_2030.gpkg")
) |>
  dplyr::mutate(AREA_TYPE = "STRATUM")

## Fill in zeros, calculate CPUE, and remove records prior to species start years
cpue <- gapindex::calc_cpue(gapdata = gapindex_data) |>
  filter_species_start_years()

## Calculate stratum-level and subarea-level biomass for current design
biomass_stratum <- gapindex::calc_biomass_stratum(
  gapdata = gapindex_data,
  cpue = cpue
)

biomass_subareas <- gapindex::calc_biomass_subarea(
  gapdata = gapindex_data,
  biomass_stratum = biomass_stratum
)

## Calculate area added to the AI footprint from Unimak - from Zack
goa_footprint_1984 <- akgfmaps::get_base_layers(
  select.region = "goa",
  design.year = 1984,
  set.crs = "EPSG:3338"
)$survey.area

sbs_strata <- ai_strata_2030 |>
  subset(subset = grepl(pattern = "Southern Bering Sea", x = DESCRIPTION))

sbs_strata_trimmed <- sf::st_difference(x = sbs_strata, y = goa_footprint_1984)
sbs_strata_trimmed$AREA_KM2 <- sf::st_area(sbs_strata_trimmed) |> as.numeric() / 1e6

merge(
  x = sbs_strata[, c("AREA_ID", "AREA_KM2")] |> sf::st_drop_geometry(),
  y = sbs_strata_trimmed[, c("AREA_ID", "AREA_KM2")] |> sf::st_drop_geometry(),
  by = "AREA_ID",
  suffixes = c("_ORIG", "_TRIMMED")
) |>
  transform(DIFF = round(AREA_KM2_ORIG - AREA_KM2_TRIMMED, 4))

## Lookup mapping each stratum to its INPFC subarea
stratum_inpfc <- gapindex_data$subarea |>
  as_tibble() |>
  filter(AREA_TYPE == "INPFC") |>
  select(AREA_ID, INPFC_AREA = AREA_NAME) |>
  inner_join(
    as_tibble(gapindex_data$stratum_groups) |> select(AREA_ID, STRATUM),
    by = "AREA_ID"
  ) |>
  select(STRATUM, INPFC_AREA)

## Stratum-level area comparison
strata_comparison <- gapindex_data$strata |>
  as_tibble() |>
  select(STRATUM, AREA_NAME, DESCRIPTION, AREA_KM2_2026 = AREA_KM2) |>
  left_join(
    stratum_inpfc |> rename(SUBAREA = INPFC_AREA),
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
    SUBAREA = factor(SUBAREA, levels = subarea_order),
    DEPTH_RANGE = factor(
      paste0(DEPTH_MIN_M, "-", DEPTH_MAX_M, " m"),
      levels = depth_range_order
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
## 2. 2030 Biomass Comparison Workflow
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

## CPUE depends only on haul/catch/cruise (not stratum area), so reuse cpue
cpue_2030 <- cpue

biomass_stratum_2030 <- gapindex::calc_biomass_stratum(
  gapdata = gapindex_data_2030,
  cpue = cpue_2030
)

biomass_subareas_2030 <- gapindex::calc_biomass_subarea(
  gapdata = gapindex_data_2030,
  biomass_stratum = biomass_stratum_2030
)

## Compare stratum-level biomass across survey years (1991-2026)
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
  add_biomass_diff_cols()

## Compare subarea/regional biomass across survey years (1991-2026)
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
  add_biomass_diff_cols()

## Map species to 33 report taxa (single species + complexes)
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
  add_biomass_diff_cols()


## -------------------------------------------------------------------------
## 3. Visualizations of Area Changes (2026 vs. 2030)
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
  summarise(DIFF_KM2 = sum(DIFF_KM2), .groups = "drop") |>
  mutate(
    AREA_NAME = "Southern Bering Sea",
    DESCRIPTION = "Southern Bering Sea"
  )

subarea_plot_df <- subarea_comparison |>
  filter(AREA_TYPE == "INPFC", AREA_NAME != "Southern Bering Sea") |>
  select(AREA_NAME, DESCRIPTION, DIFF_KM2) |>
  mutate(CATEGORY = "Total change") |>
  bind_rows(sbs_breakdown) |>
  mutate(
    AREA_NAME = factor(AREA_NAME, levels = subarea_order),
    DESCRIPTION = factor(DESCRIPTION, levels = subarea_order),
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
  filter(AREA_TYPE == "INPFC") |>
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
  aes(x = DIFF_KM2, y = DESCRIPTION, fill = AREA_NAME, pattern = CATEGORY)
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
  scale_fill_manual(values = subarea_fill_palette, guide = "none") +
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

## Helper for INPFC-by-depth footprint change bar plots (all subareas or single highlighted subarea)
plot_inpfc_depth_footprint <- function(df, highlight_subarea = NULL) {
  plot_df <- df |>
    filter(AREA_TYPE == "INPFC BY DEPTH") |>
    mutate(
      AREA_NAME = factor(AREA_NAME, levels = subarea_order),
      DESCRIPTION = fct_reorder(DESCRIPTION, DIFF_KM2)
    )

  if (is.null(highlight_subarea)) {
    fill_vals <- subarea_fill_palette
    pat_vals <- subarea_pattern_palette
    show_leg <- TRUE
  } else {
    fill_vals <- setNames(rep("grey75", length(subarea_order)), subarea_order)
    fill_vals[highlight_subarea] <- subarea_fill_palette[highlight_subarea]
    pat_vals <- setNames(rep("none", length(subarea_order)), subarea_order)
    pat_vals[highlight_subarea] <- subarea_pattern_palette[highlight_subarea]
    show_leg <- FALSE
  }

  p <- ggplot(
    plot_df,
    aes(x = DIFF_KM2, y = DESCRIPTION, fill = AREA_NAME, pattern = AREA_NAME)
  ) +
    geom_col_pattern(
      show.legend = show_leg,
      pattern_fill = "#f5f2f5",
      pattern_color = "#f5f2f5",
      pattern_density = 0.12,
      pattern_spacing = 0.03,
      pattern_key_scale_factor = 0.8,
      color = "black",
      linewidth = 0.25
    ) +
    geom_vline(xintercept = 0, linetype = "dashed") +
    scale_fill_manual(name = "Subarea", values = fill_vals) +
    scale_pattern_manual(name = "Subarea", values = pat_vals) +
    scale_x_continuous(expand = expansion(mult = c(0.05, 0.12))) +
    labs(
      x = "Area change (1991 to 2030, km²)",
      y = NULL
    ) +
    theme_linedraw(base_size = 13)

  if (show_leg) {
    p <- p +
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
            fill = unname(subarea_fill_palette),
            pattern = unname(subarea_pattern_palette),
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
  } else {
    p <- p +
      theme(
        axis.text.y = element_text(size = 17),
        axis.text.x = element_text(size = 17),
        axis.title.x = element_text(size = 19),
        plot.title = element_text(size = 20, face = "bold")
      )
  }

  p
}

## Plot 2: Subarea by INPFC by depth changes (all subareas, SBS highlighted, EA highlighted)
p_footprint_subarea <- plot_inpfc_depth_footprint(subarea_comparison)
print(p_footprint_subarea)
ggsave(
  filename = file.path(plot_dir, "footprint_change_subarea.png"),
  plot = p_footprint_subarea,
  width = 14,
  height = 8,
  dpi = 300
)

p_footprint_sbs <- plot_inpfc_depth_footprint(subarea_comparison, "Southern Bering Sea")
print(p_footprint_sbs)
ggsave(
  filename = file.path(plot_dir, "footprint_change_sbs.png"),
  plot = p_footprint_sbs,
  width = 9,
  height = 8,
  dpi = 300
)

p_footprint_ea <- plot_inpfc_depth_footprint(subarea_comparison, "Eastern Aleutians")
print(p_footprint_ea)
ggsave(
  filename = file.path(plot_dir, "footprint_change_ea.png"),
  plot = p_footprint_ea,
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
  scale_fill_manual(values = subarea_okabe_palette) +
  labs(
    x = "Area change (1991 to 2030, km²)",
    y = "Stratum ID",
    fill = "Subarea",
    title = "Stratum Area Change by Depth Range"
  ) +
  theme_bw(base_size = 16)


## -------------------------------------------------------------------------
## 3b. Species Biomass & Percent Change Plots and Slide Generation
## -------------------------------------------------------------------------

## Core single-species biomass time series builder (REGION, INPFC, or DEPTH)
build_species_biomass_panel <- function(
  df,
  spp,
  area_type = c("REGION", "INPFC", "DEPTH"),
  title = NULL,
  base_size = 20,
  x_text_size = 12,
  x_angle = 60,
  line_width = 1,
  point_size = 1.6
) {
  area_type <- match.arg(area_type)
  spp_years <- sort(unique(df$YEAR[df$REPORT_NAME == spp]))

  sub_df <- df |>
    filter(REPORT_NAME == spp, AREA_TYPE == area_type) |>
    pivot_bathymetry_long()

  if (area_type == "INPFC") {
    sub_df <- sub_df |> mutate(FACET_VAR = factor(AREA_NAME, levels = subarea_order))
  } else if (area_type == "DEPTH") {
    sub_df <- sub_df |> mutate(FACET_VAR = factor(DESCRIPTION, levels = depth_order))
  }

  p <- ggplot(sub_df, aes(x = YEAR, y = BIOMASS_MT / 1000, color = BATHYMETRY, linetype = BATHYMETRY)) +
    geom_line(linewidth = line_width) +
    geom_point(size = point_size) +
    scale_x_continuous(breaks = spp_years, limits = range(spp_years)) +
    scale_color_manual(values = bathymetry_palette) +
    labs(
      x = "Survey year",
      y = "Biomass (1,000 mt)",
      color = "Bathymetry",
      linetype = "Bathymetry",
      title = title
    ) +
    theme_bw(base_size = base_size) +
    theme(
      axis.text.x = element_text(angle = x_angle, hjust = 1, size = x_text_size),
      legend.position = "bottom"
    )

  if (area_type %in% c("INPFC", "DEPTH")) {
    p <- p + facet_wrap(~ FACET_VAR, ncol = 2)
  }

  p
}

## Core single-species percent change time series builder (REGION, INPFC, or DEPTH)
build_species_pct_change_panel <- function(
  df,
  spp,
  area_type = c("REGION", "INPFC", "DEPTH"),
  title = NULL,
  ylim = NULL,
  base_size = 20,
  x_text_size = 12,
  x_angle = 60,
  line_width = 1,
  point_size = 1.6
) {
  area_type <- match.arg(area_type)
  spp_years <- sort(unique(df$YEAR[df$REPORT_NAME == spp]))

  sub_df <- df |>
    filter(REPORT_NAME == spp, AREA_TYPE == area_type)

  if (area_type == "INPFC") {
    sub_df <- sub_df |> mutate(FACET_VAR = factor(AREA_NAME, levels = subarea_order))
  } else if (area_type == "DEPTH") {
    sub_df <- sub_df |> mutate(FACET_VAR = factor(DESCRIPTION, levels = depth_order))
  }

  p <- ggplot(sub_df, aes(x = YEAR, y = PCT_CHANGE_BIOMASS)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
    geom_line(linewidth = line_width, na.rm = TRUE) +
    geom_point(size = point_size, na.rm = TRUE) +
    scale_x_continuous(breaks = spp_years, limits = range(spp_years)) +
    labs(
      x = "Survey year",
      y = "Biomass percent change (%)",
      title = title
    ) +
    theme_bw(base_size = base_size) +
    theme(
      axis.text.x = element_text(angle = x_angle, hjust = 1, size = x_text_size)
    )

  if (area_type %in% c("INPFC", "DEPTH")) {
    p <- p + facet_wrap(~ FACET_VAR, ncol = 2)
  }

  if (!is.null(ylim)) {
    p <- p + coord_cartesian(ylim = ylim)
  }

  p
}

## Helper to iterate a single-species plot builder across one or all 33 report species
run_species_plots <- function(species_name, plot_fn) {
  if (is.null(species_name)) {
    species_name <- biomass_report_comparison |>
      distinct(reportorder, REPORT_NAME) |>
      arrange(reportorder) |>
      pull(REPORT_NAME)
  }

  plots <- lapply(species_name, plot_fn)

  if (length(plots) == 1) {
    plots[[1]]
  } else {
    for (p in plots) {
      print(p)
    }
    invisible(plots)
  }
}

plot_species_subarea_biomass <- function(species_name = NULL) {
  run_species_plots(species_name, function(spp) {
    build_species_biomass_panel(
      biomass_report_comparison, spp, "INPFC",
      title = "Subarea Biomass", base_size = 24, x_text_size = 12
    )
  })
}

plot_species_subarea_pct_change <- function(species_name = NULL, ylim = NULL) {
  run_species_plots(species_name, function(spp) {
    build_species_pct_change_panel(
      biomass_report_comparison, spp, "INPFC",
      title = "Percent Change in Biomass by Subarea", ylim = ylim, base_size = 24, x_text_size = 12
    )
  })
}

plot_species_depth_biomass <- function(species_name = NULL) {
  run_species_plots(species_name, function(spp) {
    build_species_biomass_panel(
      biomass_report_comparison, spp, "DEPTH",
      title = "Depth Bin Biomass", base_size = 20, x_text_size = 12
    )
  })
}

plot_species_depth_pct_change <- function(species_name = NULL, ylim = NULL) {
  run_species_plots(species_name, function(spp) {
    build_species_pct_change_panel(
      biomass_report_comparison, spp, "DEPTH",
      title = "Percent Change in Biomass by Depth Bin", ylim = ylim, base_size = 20, x_text_size = 12
    )
  })
}

plot_species_region_biomass <- function(species_name) {
  build_species_biomass_panel(
    biomass_report_comparison, species_name, "REGION",
    title = "Total AI Region Biomass", base_size = 20, x_text_size = NULL, x_angle = 45, point_size = 1.8
  )
}

plot_species_region_pct_change <- function(species_name) {
  build_species_pct_change_panel(
    biomass_report_comparison, species_name, "REGION",
    title = "Percent Change in Total AI Region Biomass", base_size = 20, x_text_size = NULL, x_angle = 45, point_size = 1.8
  )
}

## Generate biomass and percent change plots for the focal species
for (spp in focal_species) {
  print(plot_species_subarea_biomass(spp))
  print(plot_species_subarea_pct_change(spp))
  print(plot_species_depth_biomass(spp))
  print(plot_species_depth_pct_change(spp))
  print(plot_species_region_biomass(spp))
  print(plot_species_region_pct_change(spp))
}

## Generate subarea and depth percent change plots for all 33 report species
plot_species_subarea_pct_change()
plot_species_depth_pct_change()


## -------------------------------------------------------------------------
## 3c. PowerPoint Slide Generation (Individual Species & Species Groups)
## -------------------------------------------------------------------------

## Combine a species' biomass and percent change panels into a 2-column slide
make_species_comparison_slide <- function(
  spp,
  df,
  area_type = c("REGION", "INPFC", "DEPTH"),
  subtitle_label,
  title_left,
  title_right,
  base_size = 12,
  x_text_size = 8,
  line_width = 0.8,
  point_size = 1.4
) {
  area_type <- match.arg(area_type)

  p1 <- build_species_biomass_panel(
    df, spp, area_type,
    title = title_left,
    base_size = base_size,
    x_text_size = x_text_size,
    line_width = line_width,
    point_size = point_size
  )

  p2 <- build_species_pct_change_panel(
    df, spp, area_type,
    title = title_right,
    base_size = base_size,
    x_text_size = x_text_size,
    line_width = line_width,
    point_size = point_size
  )

  (p1 + p2) +
    plot_annotation(
      title = spp,
      subtitle = subtitle_label,
      theme = theme(
        plot.title = element_text(size = 20, face = "bold"),
        plot.subtitle = element_text(size = 16, color = "grey30", margin = margin(b = 10))
      )
    )
}

make_full_region_slide <- function(spp, df, base_size = 13) {
  make_species_comparison_slide(
    spp, df,
    area_type = "REGION",
    subtitle_label = "Full Region",
    title_left = "Biomass Estimates (1,000 mt)",
    title_right = "Percent Change in Biomass (%)",
    base_size = base_size,
    x_text_size = 10,
    line_width = 0.9,
    point_size = 1.8
  )
}

make_subarea_slide <- function(spp, df, base_size = 12) {
  make_species_comparison_slide(
    spp, df,
    area_type = "INPFC",
    subtitle_label = "Subarea",
    title_left = "Subarea Biomass (1,000 mt)",
    title_right = "Subarea Percent Change (%)",
    base_size = base_size
  )
}

make_depth_slide <- function(spp, df, base_size = 12) {
  make_species_comparison_slide(
    spp, df,
    area_type = "DEPTH",
    subtitle_label = "Depth",
    title_left = "Depth Bin Biomass (1,000 mt)",
    title_right = "Depth Bin Percent Change (%)",
    base_size = base_size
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

## Helper to append a ggplot object as a full-size slide
add_plot_slide <- function(doc, plot_obj) {
  doc |>
    add_slide(layout = "Blank", master = "Office Theme") |>
    ph_with(value = dml(ggobj = plot_obj), location = ph_location_fullsize())
}

## Helper to generate a 3-slide-per-species PowerPoint deck (Region, Subarea, Depth)
save_species_pptx <- function(species_vec, df, output_path) {
  doc <- read_pptx() |> set_slide_size_widescreen()

  for (spp_name in species_vec) {
    doc <- doc |>
      add_plot_slide(make_full_region_slide(spp_name, df)) |>
      add_plot_slide(make_subarea_slide(spp_name, df)) |>
      add_plot_slide(make_depth_slide(spp_name, df))
  }

  print(doc, target = output_path)
  invisible(doc)
}

## Non-focal species slides
nonfocal_species <- biomass_report_comparison |>
  distinct(reportorder, REPORT_NAME) |>
  arrange(reportorder) |>
  filter(!REPORT_NAME %in% focal_species) |>
  pull(REPORT_NAME)

output_pptx <- file.path(plot_dir, "ai_biomass_nonfocal_species.pptx")
ppt_doc <- save_species_pptx(nonfocal_species, biomass_report_comparison, output_pptx)

## Focal species slides
output_focal_pptx <- file.path(plot_dir, "ai_biomass_focal_species.pptx")
focal_ppt_doc <- save_species_pptx(focal_species, biomass_report_comparison, output_focal_pptx)


## -------------------------------------------------------------------------
## 3d. Multi-Species Comparison Panels Across Species Groups
## -------------------------------------------------------------------------

species_group_lookup <- bind_rows(
  lapply(names(species_groups), function(grp) {
    tibble(
      GROUP = grp,
      REPORT_NAME = species_groups[[grp]]
    )
  })
) |>
  mutate(
    GROUP = factor(GROUP, levels = names(species_groups)),
    REPORT_NAME = factor(REPORT_NAME, levels = unlist(species_groups, use.names = FALSE))
  )

## Shared 4-panel subarea percent change plot builder for species groups
build_multi_species_subarea_plot <- function(
  sub_df,
  color_col,
  color_label,
  palette_vals,
  title_text,
  base_size = 15,
  line_alpha = 1
) {
  all_years <- sort(unique(biomass_report_comparison$YEAR))
  band_df <- tibble(
    BAND = factor(c("\u00b110%", "\u00b15%"), levels = c("\u00b15%", "\u00b110%")),
    ymin = c(-10, -5),
    ymax = c(10, 5)
  )

  ggplot(
    sub_df,
    aes(x = YEAR, y = PCT_CHANGE_BIOMASS, group = REPORT_NAME, color = .data[[color_col]])
  ) +
    geom_rect(
      data = band_df,
      aes(xmin = -Inf, xmax = Inf, ymin = ymin, ymax = ymax, fill = BAND),
      inherit.aes = FALSE,
      alpha = 0.45
    ) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "grey40") +
    geom_line(linewidth = 0.8, alpha = line_alpha, na.rm = TRUE) +
    geom_point(size = 1.4, alpha = line_alpha, na.rm = TRUE) +
    scale_x_continuous(breaks = all_years, limits = range(all_years)) +
    scale_color_manual(values = palette_vals) +
    scale_fill_manual(
      name = "Percent change band",
      values = c("\u00b15%" = "grey65", "\u00b110%" = "grey85")
    ) +
    guides(
      color = guide_legend(order = 1),
      fill = guide_legend(order = 2)
    ) +
    facet_wrap(~ AREA_NAME, ncol = 2) +
    labs(
      x = "Survey year",
      y = "Biomass percent change (%)",
      color = color_label,
      title = title_text
    ) +
    theme_bw(base_size = base_size) +
    theme(
      plot.title = element_text(size = 16, face = "bold"),
      plot.subtitle = element_text(size = 12, color = "grey30"),
      axis.text.x = element_text(angle = 60, hjust = 1, size = 8),
      legend.position = "bottom",
      legend.box = "vertical"
    )
}

make_group_subarea_slide <- function(group_name, group_spp, df, base_size = 14) {
  sub_df <- df |>
    filter(REPORT_NAME %in% group_spp, AREA_TYPE == "INPFC") |>
    mutate(
      AREA_NAME = factor(AREA_NAME, levels = subarea_order),
      REPORT_NAME = factor(REPORT_NAME, levels = group_spp)
    )

  build_multi_species_subarea_plot(
    sub_df = sub_df,
    color_col = "REPORT_NAME",
    color_label = "Species",
    palette_vals = group_palette[seq_along(group_spp)],
    title_text = paste0(group_name, ": Subarea Percent Change (%)"),
    base_size = base_size
  )
}

make_all_groups_subarea_slide <- function(df, group_lookup = species_group_lookup, base_size = 14) {
  sub_df <- df |>
    filter(AREA_TYPE == "INPFC") |>
    inner_join(group_lookup, by = "REPORT_NAME") |>
    mutate(AREA_NAME = factor(AREA_NAME, levels = subarea_order))

  build_multi_species_subarea_plot(
    sub_df = sub_df,
    color_col = "GROUP",
    color_label = "Species group",
    palette_vals = group_palette[seq_along(species_groups)],
    title_text = "All Species Groups: Subarea Percent Change (%)",
    base_size = base_size,
    line_alpha = 0.85
  )
}

## Generate and print group comparison plots and save to PowerPoint slides
output_groups_pptx <- file.path(plot_dir, "ai_biomass_species_groups.pptx")
groups_ppt_doc <- read_pptx() |> set_slide_size_widescreen()

for (grp_name in names(species_groups)) {
  p_grp <- make_group_subarea_slide(grp_name, species_groups[[grp_name]], biomass_report_comparison)
  print(p_grp)
  groups_ppt_doc <- add_plot_slide(groups_ppt_doc, p_grp)
}

p_all_groups <- make_all_groups_subarea_slide(biomass_report_comparison)
print(p_all_groups)
groups_ppt_doc <- add_plot_slide(groups_ppt_doc, p_all_groups)

print(groups_ppt_doc, target = output_groups_pptx)


## -------------------------------------------------------------------------
## 4. Spatial Polygon Boundary Comparison (2026 akgfmaps vs. ai_strata_2030)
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

## Compute pairwise polygon intersection once and reuse for both tabular and map outputs
ix_raw_sf <- suppressWarnings(
  sf::st_intersection(
    ai_strata_2026 |> select(STRATUM_2026 = STRATUM),
    ai_strata_2030_valid |> select(STRATUM_2030 = STRATUM, AREA_NAME)
  )
) |>
  sf::st_make_valid()

sf::st_geometry(ix_raw_sf) <- "geometry"

strata_ix <- ix_raw_sf |>
  mutate(IX_AREA_KM2 = as.numeric(sf::st_area(geometry)) / 1e6) |>
  sf::st_drop_geometry() |>
  select(STRATUM_2026, STRATUM_2030, IX_AREA_KM2)

## Per-stratum spatial boundary breakdown
strata_spatial_comparison <- strata_comparison |>
  select(STRATUM, AREA_NAME, DEPTH_RANGE) |>
  left_join(
    ai_strata_2026 |>
      mutate(POLY_KM2_2026 = as.numeric(sf::st_area(geometry)) / 1e6) |>
      sf::st_drop_geometry() |>
      select(STRATUM, POLY_KM2_2026),
    by = "STRATUM"
  ) |>
  left_join(
    ai_strata_2030_valid |>
      mutate(POLY_KM2_2030 = as.numeric(sf::st_area(geom)) / 1e6) |>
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

## Build spatial polygon layer classifying footprint changes from ix_raw_sf
ix_sf <- ix_raw_sf |>
  mutate(
    CHANGE_CATEGORY = if_else(
      STRATUM_2026 == STRATUM_2030,
      "Unchanged stratum",
      "Reclassified between strata"
    )
  ) |>
  select(STRATUM = STRATUM_2030, CHANGE_CATEGORY)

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

sf::st_geometry(added_sf) <- "geometry"
sf::st_geometry(removed_sf) <- "geometry"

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
    ),
    AREA_KM2 = as.numeric(sf::st_area(geometry)) / 1e6
  )

## Format boundary change labels consistently for region and subarea maps
format_footprint_change_labels <- function(stats_df) {
  stats_df |>
    mutate(
      CATEGORY_LABEL = sprintf(
        "%s: %s km² (%.1f%%)",
        CHANGE_CATEGORY,
        format(round(AREA_KM2, 0), big.mark = ",", trim = TRUE),
        PCT_OF_2026
      )
    )
}

## Shared map builder for regional and subarea footprint change maps
build_footprint_change_map <- function(poly_sf, stats_df, xlim, ylim, title_text, fill_label) {
  stats_labeled <- format_footprint_change_labels(stats_df)
  unchanged_stat <- stats_labeled |> filter(CHANGE_CATEGORY == "Unchanged stratum")
  changed_levels <- stats_labeled$CATEGORY_LABEL[
    stats_labeled$CHANGE_CATEGORY != "Unchanged stratum"
  ]

  changed_sf <- poly_sf |>
    filter(CHANGE_CATEGORY != "Unchanged stratum") |>
    left_join(
      stats_labeled |> select(CHANGE_CATEGORY, CATEGORY_LABEL),
      by = "CHANGE_CATEGORY"
    ) |>
    mutate(CATEGORY_LABEL = factor(CATEGORY_LABEL, levels = changed_levels))

  ggplot() +
    geom_sf(data = ai_base_2026$akland, fill = "grey35", color = NA) +
    geom_sf(
      data = poly_sf |> filter(CHANGE_CATEGORY == "Unchanged stratum"),
      fill = "grey82",
      color = NA
    ) +
    geom_sf(data = changed_sf, aes(fill = CATEGORY_LABEL), color = NA) +
    coord_sf(xlim = xlim, ylim = ylim) +
    scale_fill_manual(values = boundary_change_palette) +
    guides(fill = guide_legend(ncol = 1, title.position = "top")) +
    labs(
      fill = fill_label,
      title = title_text,
      subtitle = sprintf(
        "Unchanged stratum (light grey): %s km² (%.1f%% of 1991 area)",
        format(round(unchanged_stat$AREA_KM2, 0), big.mark = ",", trim = TRUE),
        unchanged_stat$PCT_OF_2026
      )
    ) +
    theme_minimal(base_size = 14) +
    theme(legend.position = "bottom")
}

## Calculate area and percentage for each boundary change category across the full AI region
region_spatial_comparison <- footprint_change_sf |>
  sf::st_drop_geometry() |>
  group_by(CHANGE_CATEGORY) |>
  summarise(AREA_KM2 = sum(AREA_KM2), .groups = "drop") |>
  mutate(
    AREA_KM2_2026 = subarea_comparison$AREA_KM2_2026[subarea_comparison$AREA_TYPE == "REGION"],
    AREA_KM2_2030 = subarea_comparison$AREA_KM2_2030[subarea_comparison$AREA_TYPE == "REGION"],
    PCT_OF_2026 = 100 * AREA_KM2 / AREA_KM2_2026,
    PCT_OF_2030 = 100 * AREA_KM2 / AREA_KM2_2030
  ) |>
  format_footprint_change_labels()

## Plot 5: Full-region map of added, removed, and reclassified polygons
p_region_footprint <- build_footprint_change_map(
  poly_sf = footprint_change_sf,
  stats_df = region_spatial_comparison,
  xlim = ai_base_2026$plot.boundary$x,
  ylim = ai_base_2026$plot.boundary$y,
  title_text = "AI Survey Footprint Changes (1991 vs. 2030)",
  fill_label = "Boundary change (% of 1991 regional footprint)"
)
print(p_region_footprint)

ggsave(
  filename = file.path(plot_dir, "footprint_change_region.png"),
  plot = p_region_footprint,
  width = 14,
  height = 8,
  dpi = 300
)

## Calculate area and percentage for each boundary change category by INPFC subarea
subarea_spatial_comparison <- footprint_change_sf |>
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
    INPFC_AREA = factor(INPFC_AREA, levels = subarea_order),
    PCT_OF_2026 = 100 * AREA_KM2 / AREA_KM2_2026,
    PCT_OF_2030 = 100 * AREA_KM2 / AREA_KM2_2030
  ) |>
  arrange(INPFC_AREA, CHANGE_CATEGORY)

## Helper to map footprint changes for a single INPFC subarea
plot_subarea_footprint <- function(subarea_name, save_plot = TRUE, width = 12, height = 7, dpi = 300) {
  subarea_sf <- footprint_change_sf |> filter(INPFC_AREA == subarea_name)
  subarea_stats <- subarea_spatial_comparison |> filter(INPFC_AREA == subarea_name)
  bbox <- sf::st_bbox(subarea_sf)

  p <- build_footprint_change_map(
    poly_sf = subarea_sf,
    stats_df = subarea_stats,
    xlim = c(bbox["xmin"], bbox["xmax"]),
    ylim = c(bbox["ymin"], bbox["ymax"]),
    title_text = paste0(subarea_name, ": Footprint Changes (1991 vs. 2030)"),
    fill_label = "Boundary change (% of 1991 subarea)"
  )

  if (save_plot) {
    fname <- tolower(gsub(" ", "_", subarea_name))
    ggsave(
      filename = file.path(plot_dir, paste0("footprint_change_", fname, ".png")),
      plot = p,
      width = width,
      height = height,
      dpi = dpi
    )
  }

  p
}

## Separate spatial maps for each of the four subareas
for (sub_name in subarea_order) {
  print(plot_subarea_footprint(sub_name))
}


## -------------------------------------------------------------------------
## 5. Trawlability Status Comparison (2026 vs. 2030 station grids)
## -------------------------------------------------------------------------

ai_stations_2026 <- sf::st_read(
  dsn = here::here("data", "current_ai_stations.gpkg"),
  quiet = TRUE
)

ai_stations_2030 <- sf::st_read(
  dsn = here::here("data", "ai_stations_2030.gpkg"),
  quiet = TRUE
)

prep_stations_df <- function(stns_sf, area_from_m2 = FALSE) {
  stns_sf |>
    sf::st_drop_geometry() |>
    as_tibble() |>
    mutate(
      TRAWLABLE = coalesce(TRAWLABLE, "UNK"),
      AREA_KM2 = if (area_from_m2) AREA_M2 / 1e6 else as.numeric(AREA_KM2)
    ) |>
    left_join(
      strata_comparison |> select(STRATUM, SUBAREA, DEPTH_RANGE),
      by = "STRATUM"
    )
}

stns_2026_df <- prep_stations_df(ai_stations_2026, area_from_m2 = TRUE)
stns_2030_df <- prep_stations_df(ai_stations_2030, area_from_m2 = FALSE)

## Helper to format trawlability status factor and calculate station/area changes
finalize_trawl_comparison <- function(df) {
  df |>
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
}

## Generic summariser comparing 2026 and 2030 trawlability across grouping columns
summarise_trawlability <- function(df_2026, df_2030, group_cols = character()) {
  join_cols <- c(group_cols, "TRAWLABLE")

  sum_2026 <- df_2026 |>
    group_by(across(all_of(join_cols))) |>
    summarise(
      N_STATIONS_2026 = n(),
      AREA_KM2_2026 = sum(AREA_KM2),
      .groups = "drop"
    )

  sum_2030 <- df_2030 |>
    group_by(across(all_of(join_cols))) |>
    summarise(
      N_STATIONS_2030 = n(),
      AREA_KM2_2030 = sum(AREA_KM2),
      .groups = "drop"
    )

  full_join(sum_2026, sum_2030, by = join_cols) |>
    finalize_trawl_comparison()
}

trawl_region_comparison <- summarise_trawlability(stns_2026_df, stns_2030_df) |>
  mutate(SUBAREA = "All AI Region")

trawl_subarea_comparison <- summarise_trawlability(stns_2026_df, stns_2030_df, "SUBAREA")
trawl_depth_comparison <- summarise_trawlability(stns_2026_df, stns_2030_df, "DEPTH_RANGE")

## Helper for labeled horizontal bar plots faceted by trawlability status
plot_trawl_status_bars <- function(df, y_col, y_label, title_text) {
  df |>
    mutate(CHANGE_LABEL = sprintf("%+.0f km² (%+.1f%%)", DIFF_KM2, PCT_CHANGE_KM2)) |>
    ggplot(aes(x = DIFF_KM2, y = .data[[y_col]])) +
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
      y = y_label,
      title = title_text
    ) +
    theme_bw(base_size = 16)
}

## Plot 7a: Regional and subarea area change (km² and %) by trawlability status
plot_trawl_status_bars(
  bind_rows(
    trawl_region_comparison |> mutate(SUBAREA = as.character(SUBAREA)),
    trawl_subarea_comparison |> mutate(SUBAREA = as.character(SUBAREA))
  ) |>
    mutate(SUBAREA = factor(SUBAREA, levels = rev(c("All AI Region", subarea_order)))),
  y_col = "SUBAREA",
  y_label = NULL,
  title_text = "Footprint Change by Trawlability Status Across Region and Subareas"
)

## Plot 7b: Depth range area change (km² and %) by trawlability status
plot_trawl_status_bars(
  trawl_depth_comparison |> mutate(DEPTH_RANGE = fct_rev(DEPTH_RANGE)),
  y_col = "DEPTH_RANGE",
  y_label = "Depth range",
  title_text = "Footprint Change by Trawlability Status and Depth Range"
)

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
      summarise(N_STATIONS_2026 = n(), AREA_KM2_2026 = sum(AREA_KM2), .groups = "drop"),
    by = c("STRATUM", "TRAWLABLE")
  ) |>
  left_join(
    stns_2030_df |>
      group_by(STRATUM, TRAWLABLE) |>
      summarise(N_STATIONS_2030 = n(), AREA_KM2_2030 = sum(AREA_KM2), .groups = "drop"),
    by = c("STRATUM", "TRAWLABLE")
  ) |>
  mutate(
    across(c(N_STATIONS_2026, N_STATIONS_2030), ~ replace_na(.x, 0L)),
    across(c(AREA_KM2_2026, AREA_KM2_2030), ~ replace_na(.x, 0))
  ) |>
  finalize_trawl_comparison()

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
  scale_fill_manual(values = subarea_okabe_palette) +
  labs(
    x = "Trawlable (Y) area change (%)",
    y = "Stratum ID",
    fill = "Subarea",
    title = "Stratum Percentage Change in Trawlable (Y) Area by Depth Range"
  ) +
  theme_bw(base_size = 16) +
  theme(legend.position = "bottom")


## -------------------------------------------------------------------------
## 6. Haul Depth Range, Footprint, and Performance Code Evaluation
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
tow_category_levels <- c(
  "Q1: In assigned depth range, outside 2030 depth range",
  "Q2: Outside 1991 footprint, now in 2030 footprint",
  "Q3: Still outside 2030 footprint",
  "Q4: Neg. depth performance, in 2030 depth range"
)

flagged_tows_sf <- pts_mid |>
  select(HAULJOIN) |>
  inner_join(
    hauls_eval |>
      filter(CRUISE >= 199100 & HAUL_TYPE == 3 & !is.na(STRATUM)) |>
      mutate(
        TOW_CATEGORY = case_when(
          PERFORMANCE %in% c(-6.12) & IN_NEW_DEPTH_BOT ~ tow_category_levels[4],
          is.na(STRATUM_2030_MID) ~ tow_category_levels[3],
          is.na(STRATUM_2026_MID) & !is.na(STRATUM_2030_MID) ~ tow_category_levels[2],
          IN_ORIG_DEPTH_BOT & !is.na(STRATUM_2030_MID) & !IN_NEW_DEPTH_BOT ~ tow_category_levels[1],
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
  mutate(TOW_CATEGORY = factor(TOW_CATEGORY, levels = tow_category_levels))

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
      filename = file.path(plot_dir, paste0("flagged_tows_", fname, ".png")),
      plot = p,
      width = width,
      height = height,
      dpi = dpi
    )
  }

  p
}

## Plot 8: Subarea maps of flagged tows from Questions 1-4
for (sub_name in subarea_order) {
  print(plot_subarea_flagged_tows(sub_name))
}
