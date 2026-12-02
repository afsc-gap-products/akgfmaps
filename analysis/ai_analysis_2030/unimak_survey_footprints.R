##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
##  Plot changes in survey footprint at Unimak, showing the intersection of the 
##  AI, GOA, and BS surveys. Code adapted from S. Rohan, see this issue
##  https://github.com/afsc-gap-products/akgfmaps/issues/103
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

rm(list = ls())
library(akgfmaps)
library(ggthemes)
library(tidyverse)

##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
##  Plot 1991 AIdesign year 
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
map_layers <- 
  akgfmaps::get_base_layers(select.region = c("ebs.slope", "sebs", "goa", "ai"), 
                            set.crs = "EPSG:3338")

survey_regions <- 
  dplyr::inner_join(
    map_layers$survey.area,
    data.frame(
      SURVEY_DEFINITION_ID = c(47, 78, 98, 52),
      SURVEY_ABBV = c("GOA", "EBS Slope", "EBS Shelf", "AI")
    )
  )
survey_regions <- survey_regions[order(survey_regions$SURVEY_DEFINITION_ID), ]

unimak_pass <- sf::st_as_sf(data.frame(x = -165.5039329,
                                       y = 54.3475432),
                            coords = c("x", "y"),
                            crs = "WGS84") |>
  sf::st_transform(crs = "EPSG:3338") |>
  sf::st_buffer(dist = 100000) |>
  sf::st_bbox()

ggplot() +
  geom_sf(data = map_layers$akland) +
  geom_sf(data = survey_regions,
          mapping = aes(fill = SURVEY_ABBV),
          alpha = 0.5,
          color = NA) +
  coord_sf(xlim = c(unimak_pass['xmin'], unimak_pass['xmax']),
           ylim = c(unimak_pass['ymin'], unimak_pass['ymax'])) +
  scale_fill_colorblind(name = "Survey") +
  theme_bw()

ggsave("G:/My Drive/Aleutian Island BTS Redesign/images/old_footprint.png", 
       width = 6, height = 5, units = "in")



##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
##  Plot new layer
##~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
map_layers <- akgfmaps::get_base_layers(select.region = c("ebs.slope", "sebs", "goa"), 
                                        set.crs = "EPSG:3338")

ai_layer <- sf::st_read("G:/My Drive/Aleutian Island BTS Redesign/shapefiles/final_objects/ai_strata_2030.gpkg") |> dplyr::group_by() |> summarise()
ai_layer <- ai_layer |>
  transform(SURVEY_DEFINITION_ID = 52, 
            SURVEY_NAME = "Aleutian Islands Bottom Trawl Survey",
            DESIGN_YEAR = 2030,
            AREA_ID = 99904,
            AREA_M2 = as.numeric(sf::st_area(ai_layer))) |>
  rename(geometry = geom)

survey_regions <- 
  dplyr::inner_join(
    rbind(map_layers$survey.area,
          ai_layer),
    data.frame(
      SURVEY_DEFINITION_ID = c(47, 52, 78, 98),
      SURVEY_ABBV = c("GOA", "AI", "EBS Slope", "EBS Shelf")
    )
  )
survey_regions <- survey_regions[order(survey_regions$SURVEY_DEFINITION_ID), ]

unimak_pass <- sf::st_as_sf(data.frame(x = -165.5039329,
                                       y = 54.3475432),
                            coords = c("x", "y"),
                            crs = "WGS84") |>
  sf::st_transform(crs = "EPSG:3338") |>
  sf::st_buffer(dist = 100000) |>
  sf::st_bbox()

ggplot() +
  geom_sf(data = map_layers$akland) +
  geom_sf(data = survey_regions,
          mapping = aes(fill = SURVEY_ABBV),
          alpha = 0.5,
          color = NA) +
  coord_sf(xlim = c(unimak_pass['xmin'], unimak_pass['xmax']),
           ylim = c(unimak_pass['ymin'], unimak_pass['ymax'])) +
  scale_fill_colorblind(name = "Survey") +
  theme_bw()

ggsave("G:/My Drive/Aleutian Island BTS Redesign/images/new_footprint.png", 
       width = 6, height = 5, units = "in")
