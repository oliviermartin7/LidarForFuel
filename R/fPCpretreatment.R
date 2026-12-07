#' Preprocessed the point cloud
#'
#' @description Function for preprocessing las (laz) files for use in pad_metrics function. This can be used in the catalog_apply lidR function. The pretreatment consists of normalizing the point cloud and adding several attributes required in pad_metrics. see details.
#' @param chunk LAS object, LAScluster chunk or character. If character, the path to a las (laz) file is expected.
#' Can be apply to a catalog see lidR::catalog_apply # nolint: line_length_linter.
#' @param classify logical (default is FALSE). Make a ground classification. Only if the original point cloud is not classified
# @param season_filter numeric. A vector of integer for months to keep (e.g: filter_season = 5:10 keep retunrs between may and october)
# @param deviation_days numeric. Maximum number of days tolerated between the acquisition in a given point cloud (a tile or plot). Deactivated by default
#' @param exclude_classes numeric. Default = NULL. A vector of integer for classes to filter out of the point cloud. If NULL, all classes are kept.
# @param plot_hist_days logical. Should the histogram of dates of acquisition be displayed. Default =FALSE
# @param gpstime_ref character. Default = "2011-09-14 01:46:40". The datetime corresponding to gpstime=0, in order to retrieve the real datetime of points.
#' It is expected to be in timezone UTC. Default is "2011-09-14 01:46:40" which is the standard GPS Time (1980-01-06 00:00:00)
#' plus 1e9 seconds, as defined in LAS 1.4 specifications.
#' @param traj sf object. Trajectory covering the LAS chunk. The sf object is expected to have a column gpstime and Point Z geometries.
#' If NULL, the function will try to compute it.
#' @param traj_interpol character. Interpolation method to compute sensor coordinates at each point gpstime. Supported methods are "nearest" for nearest neighbor and "linear" for linear interpolation, see details.
#' @param dtm rast or stars object. Digital terrain model (DTM) to use for height normalisation. It should be larger than the area of interest.
#' If provided, the DTM is tinned to interpolate at each point location. If NULL, the normalisation function is using the tin of ground points.
#' @return LAS object. A normalized point cloud (.laz) with new attributes including sensor position needed to run pad_metrics, see details.
#' @details
#' The attributes added to the laz are:
#' - Zref : Z value before normalization, i.e. altitude of the point
#' - X_sensor, Y_sensor, Z_sensor that are the X,Y,Z coordinates of the sensor
#' 
#' If "linear" method is used for trajectory interpolation, make sure that the gpstime range of the point cloud of each flightline (or PointSourceID) is fully covered by a chunk of `traj`, otherwise it would lead to an interpolation between flightlines.
#' @examples
#' \donttest{
#' las_file <- system.file("extdata", "0_42.laz", package = "lidarforfuel")
#' las_preproc <- fPCpretreatment(las_file)
#' # displaying the new attributes in the las
#' names(las_preproc)
#' }
#' @import data.table
#' @export
fPCpretreatment <- function(
  chunk,
  classify = FALSE,
  exclude_classes = NULL,
  traj = NULL,
  traj_interpol = "nearest",
  dtm = NULL
) {
  Classification <- NULL
  # read chunk
  if (inherits(chunk, "LAS")) {
    las <- chunk
  } else {
    las <- lidR::readLAS(chunk)
  }

  if (lidR::is.empty(las)) {
    return(NULL)
  }

  if (is.null(traj)) {
    warning(paste0(
      "Computing trajectory from LAS file...\n",
      "Trajectory should rather be computed outside pretreatment, ",
      "with a buffer (e.g. 500m) to avoid border effects."
    ))
    traj <- get_traj(las, thin = 0.0001, interval = .2, rmdup = TRUE, renum = TRUE)
  }
  las <- add_traj_to_las(las, traj, traj_interpol)

  if (classify == TRUE) {
   las <- lidR::classify_ground(las, algorithm = lidR::csf())
  }
  # filter classes, typically 66, i.e. virtual points in lidar-hd
  if (!is.null(exclude_classes)) {
    las <- lidR::filter_poi(las, !(Classification %in% exclude_classes))
  }

  # Normalize height
  las <- lidR::normalize_height(las = las, algorithm = lidR::tin(), dtm = dtm)
  las <- lidR::classify_noise(las, lidR::sor(5, 10))
  las <- lidR::add_lasattribute(las, name = "Zref", desc = "original Z")


  return(las)
}
