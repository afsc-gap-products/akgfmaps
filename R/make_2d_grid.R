#' Make a raster, point, or polygon grid from an sf polygon
#'
#' Creates a regular 2D grid from an `sf` polygon as a `terra` `SpatRaster`, an
#' `sf` `POLYGON` mesh ("fishnet"), or an `sf` `POINT` grid of cell centroids.
#'
#' @param obj An `sf` polygon (or multipolygon) object defining the boundary,
#'   CRS, and attributes for the grid. For `"polygon"` and `"point"` outputs,
#'   all non-geometry attributes of `obj` are joined to the resulting grid cells.
#' @param resolution Numeric vector of length 2 (`c(x, y)`) specifying the width
#'   and height of each grid cell in the units of `obj`'s CRS. Default is
#'   `c(3704, 3704)` (2 x 2 nautical miles in a meter-based projected CRS).
#' @param output_type Character string (length 1) specifying the output format:
#'   * `"point"` (default): An `sf` `POINT` object containing the geometric
#'     centroids of the clipped grid polygons.
#'   * `"polygon"`: An `sf` `POLYGON` / `MULTIPOLYGON` fishnet intersected with
#'     `obj`.
#'   * `"raster"`: A `terra::SpatRaster` masked to `obj` (keeping only cells
#'     whose centers fall inside `obj`, i.e., `touches = FALSE`).
#' @param bbox Optional numeric vector of length 4 (`c(xmin, ymin, xmax, ymax)`)
#'   defining the outer alignment and origin of the grid. Useful for ensuring
#'   consistent grid alignment across multiple calls or strata. When supplied,
#'   the grid is cropped to a 2-cell buffer around `obj` to minimize processing
#'   time. When `NULL` (default), the bounding box of `obj` is used with a
#'   1-cell buffer added to `xmax` and `ymax`.
#' @param model Character string indicating the geometry model passed to
#'   `sf::st_intersection()` when clipping boundary cells (ignored when
#'   `output_type = "raster"`). Default is `"semi-open"`. See
#'   [s2::s2_options()] for available options.
#' @param include_tile_center Logical. If `TRUE` (and `output_type` is
#'   `"polygon"` or `"point"`), appends `lon_plot` and `lat_plot` columns
#'   containing the center coordinates of each original, unclipped grid cell.
#'   This is useful for plotting raster-style tiles, since the centroid of a
#'   clipped boundary cell will be shifted off the regular grid. Default is
#'   `FALSE`.
#'
#' @return The returned object depends on `output_type`:
#'   * **`"raster"`**: A single-layer `terra::SpatRaster` named `"CELL_ID"`
#'     containing unique integer cell IDs, masked to `obj`.
#'   * **`"polygon"`**: An `sf` polygon object clipped to `obj` with columns:
#'     * `CELL_ID`: Unique integer identifier from the base raster grid.
#'     * `lon_plot`, `lat_plot`: Original grid cell center coordinates (only
#'       included when `include_tile_center = TRUE`).
#'     * All non-geometry attribute columns inherited from `obj`.
#'     * `AREA`: Area of each (potentially clipped) cell, returned as a `units`
#'       object in the squared units of `obj`'s CRS.
#'   * **`"point"`**: An `sf` `POINT` object with the exact same columns as
#'     `"polygon"`, where geometries are the centroids of the intersected
#'     polygons.
#'
#' @details
#' For `"polygon"` and `"point"` outputs, cells completely contained within a
#' single feature of `obj` are preserved without geometry modification, while
#' only cells straddling the boundary of `obj` are clipped via
#' `sf::st_intersection()`.
#'
#' @examples
#' \dontrun{
#' # Default 2x2 nm grid for the EBS shelf using Alaska Albers Equal Area projection (EPSG:3338)
#' survey_area <- akgfmaps::get_base_layers(select.region = "sebs", set.crs = "EPSG:3338)
#'
#' # Polygon fishnet grid
#' polys <- make_2d_grid(
#'   survey_area,
#'   resolution = c(5000, 5000),
#'   output_type = "polygon",
#'   include_tile_center = TRUE
#' )
#' 
#' # Centroids from clipped polygons
#' pts <- make_2d_grid(
#'   survey_area,
#'   resolution = c(5000, 5000),
#'   output_type = "point",
#'   include_tile_center = TRUE
#' )
#'
#' # Raster aligned to a fixed bounding box
#' r <- make_2d_grid(
#'   survey_area,
#'   output_type = "raster",
#'   bbox = c(-500000, 1000000, 500000, 2000000)
#' )
#' }
#'
#' @export

make_2d_grid <- function(
    obj,
    resolution = c(3704, 3704),
    output_type = "point",
    bbox = NULL,
    model = "semi-open",
    include_tile_center = FALSE
) {
  
  obj_crs <- sf::st_crs(obj)
  obj_srid <- obj_crs$srid
  
  if (is.null(bbox)) {
    bbox <- sf::st_bbox(obj)
    buffer <- resolution
    obj_mask <- FALSE
  } else {
    bbox <- c(xmin = bbox[1], ymin = bbox[2], xmax = bbox[3], ymax = bbox[4])
    buffer <- c(0, 0)
    obj_mask <- TRUE
  }
  
  # Create base grid
  interp_grid <- terra::rast(
    xmin = bbox[1],
    xmax = bbox[3] + buffer[1],
    ymin = bbox[2],
    ymax = bbox[4] + buffer[2],
    resolution = resolution,
    crs = obj_srid
  )
  
  # Crop to obj extent if a custom bbox was supplied
  if (obj_mask) {
    message("Trimming interp_grid based on obj extent")
    obj_bbox <- sf::st_bbox(obj)
    interp_mask <- terra::ext(
      obj_bbox[1] - resolution[1] * 2,
      obj_bbox[3] + resolution[1] * 2,
      obj_bbox[2] - resolution[2] * 2,
      obj_bbox[4] + resolution[2] * 2
    )
    interp_grid <- terra::crop(interp_grid, interp_mask)
  }
  
  # Populate grid with unique cell numbers
  terra::values(interp_grid) <- seq_len(terra::ncell(interp_grid))
  names(interp_grid) <- "CELL_ID"
  
  obj_vect <- terra::vect(obj)
  
  if (output_type == "raster") {
    return(terra::mask(interp_grid, obj_vect, touches = FALSE))
  }
  
  
  # Mask and dissolve
  masked_grid <- terra::mask(interp_grid, obj_vect, touches = TRUE)
  
  interp_polygons <- terra::as.polygons(masked_grid, dissolve = FALSE) |>
    sf::st_as_sf()
  
  # Ensure exact CRS match with obj for sf operations
  sf::st_crs(interp_polygons) <- obj_crs
  
  # Get centers
  if(include_tile_center) {
    xy <- terra::xyFromCell(interp_grid, interp_polygons$CELL_ID)
    interp_polygons$lon_plot <- xy[, 1]
    interp_polygons$lat_plot <- xy[, 2]
  }
  
  # Split interior and boundary cells for efficient application of st_intersction()
  covered_idx <- sf::st_covered_by(interp_polygons, obj)
  is_interior <- lengths(covered_idx) == 1L
  
  interior_polys <- interp_polygons[is_interior, ]
  boundary_polys <- interp_polygons[!is_interior, ]
  
  # Attach obj attributes to interior cells without altering geometry
  if(nrow(interior_polys) > 0) {
    obj_attrs <- sf::st_drop_geometry(obj)[unlist(covered_idx[is_interior]), , drop = FALSE]
    interior_polys <- cbind(interior_polys, obj_attrs)
  }
  
  # Run clipping on boundary cells
  if(nrow(boundary_polys) > 0) {
    boundary_polys <- sf::st_intersection(boundary_polys, obj, model = model)
  }
  
  interp_polygons <- rbind(interior_polys, boundary_polys)
  
  # Calculate area (m2)
  interp_polygons$AREA <- sf::st_area(interp_polygons)
  
  if(output_type == "polygon") {
    return(interp_polygons)
  }
  
  # Create point object using polygon centroids
  return(sf::st_centroid(interp_polygons))
}