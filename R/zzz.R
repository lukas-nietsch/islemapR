# Package-wide constants and runtime checks ------------------------------------

# CRS of the WGS 1984 Spilhaus Ocean Map in Square.
spilhaus_crs_code <- "ESRI:54099"

# Half the side length of the Spilhaus square, in metres.
spilhaus_half_side <- 16692000

# Minimum PROJ version that ships the Spilhaus projection.
proj_min_version <- "9.6.2"

# Returns TRUE if the linked PROJ supports the Spilhaus projection.
proj_supports_spilhaus <- function() {
  proj_version <- sf::sf_extSoftVersion()[["PROJ"]]
  !is.na(proj_version) && nzchar(proj_version) &&
    utils::compareVersion(proj_version, proj_min_version) >= 0
}

# Stops with an informative error if PROJ is too old. Called by every function
# that actually needs the projection, so that the package itself can still be
# loaded, documented and checked on older systems.
check_proj <- function(call = sys.call(-1)) {
  if (!proj_supports_spilhaus()) {
    stop(
      "The Spilhaus projection requires PROJ >= ", proj_min_version,
      ", but the linked PROJ version is ", sf::sf_extSoftVersion()[["PROJ"]],
      ". Please update PROJ and reinstall 'sf' (and 'terra').",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

.onAttach <- function(libname, pkgname) {
  if (!proj_supports_spilhaus()) {
    packageStartupMessage(
      "islemapR: the linked PROJ version (",
      sf::sf_extSoftVersion()[["PROJ"]], ") is older than ", proj_min_version,
      ".\nThe Spilhaus projection will not be available until PROJ is updated."
    )
  }
}
