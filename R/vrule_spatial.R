#' vrule_coordinates
#' @name vrule_coordinate
#' @docType class
#' @importFrom R6 R6Class
#' @export
vrule_coordinates <- R6::R6Class(
  "vrule_coordinates",
  inherit = vrule_numeric,

  private = list(
    category = "Space",
    name = "Coordinate"
  ),

  public = list(
    coordinate_type = NA_character_,

    initialize = function(coordinate_type = c("latitude", "longitude"),
                          na_allowed = FALSE,
                          ...) {
      coordinate_type <- match.arg(coordinate_type)

      super$initialize(na_allowed = na_allowed, ...)

      self$coordinate_type <- coordinate_type
    },

    validate = function(value, ...) {
      rep <- super$validate(value, ...)

      if (nrow(rep$report) == 0) {

        if (is.na(value)) {
          rep <- create_vrule_report(
            valid = FALSE,
            category = self$getCategory(),
            rule = self$getName(),
            type = self$getType(),
            message = sprintf("%s value is missing", self$coordinate_type)
          )
        } else if (self$coordinate_type == "latitude") {
          if (value < -90 || value > 90) {
            rep <- create_vrule_report(
              valid = FALSE,
              category = self$getCategory(),
              rule = self$getName(),
              type = self$getType(),
              message = sprintf(
                "Latitude value %s is outside valid range [-90, 90]",
                value
              )
            )
          }
        } else if (self$coordinate_type == "longitude") {
          if (value < -180 || value > 180) {
            rep <- create_vrule_report(
              valid = FALSE,
              category = self$getCategory(),
              rule = self$getName(),
              type = self$getType(),
              message = sprintf(
                "Longitude value %s is outside valid range [-180, 180]",
                value
              )
            )
          }
        }
      }

      return(rep)
    }
  )
)