#' Build an sf layer plus a default coord_sf(), like [ggplot2::geom_sf()]
#'
#' @noRd
new_sf_layer <- function(
  geom,
  stat,
  mapping,
  data,
  position,
  show.legend,
  inherit.aes,
  params
) {
  c(
    ggplot2::layer_sf(
      geom = geom,
      data = data,
      mapping = mapping,
      stat = stat,
      position = position,
      show.legend = show.legend,
      inherit.aes = inherit.aes,
      params = params
    ),
    ggplot2::coord_sf(default = TRUE)
  )
}

#' Name of the sfc column in layer data
#' @noRd
sf_column_name <- function(data) {
  is_sfc <- vapply(data, inherits, logical(1), what = "sfc")
  if (!any(is_sfc)) {
    cli::cli_abort(
      "Layer data must have a {.cls sfc} geometry column.",
      call = NULL
    )
  }
  names(data)[is_sfc][[1]]
}

#' Check the `location` parameter of [stat_sf_location()]
#'
#' Locations are resolved before the layer is built (see
#' [resolve_location()]); the stat only accepts spatial objects.
#' @noRd
check_location <- function(location, call = rlang::caller_env()) {
  if (is.null(location) || inherits(location, c("sf", "sfc", "bbox"))) {
    return(invisible(location))
  }

  cli::cli_abort(
    c(
      "{.arg location} must be a {.cls sf}, {.cls sfc}, or {.cls bbox} object or {.code NULL}.",
      "x" = "Not {.obj_type_friendly {location}}."
    ),
    call = call
  )
}

#' Resolve a character `location` (e.g. an address) to an sf object once, when
#' the layer is created, so the stat never does lookups at build time.
#' @noRd
resolve_location <- function(location) {
  if (is.character(location)) {
    return(sfext::as_sf(location))
  }

  location
}
