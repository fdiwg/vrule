#' vrule_year
#' @name vrule_year
#' @docType class
#' @importFrom R6 R6Class
#' @export
vrule_year <- R6Class("vrule_year",
  inherit = vrule_integer,
  private = list(
    category = "Time",
    name = "Year"
  ),
  public = list(
    
    #'@description Initializes a year validation rule
    #'@param na_allowed \code{TRUE} if NA values are allowed, \code{FALSE otherwise}
    #'@param ... any other arg
    initialize = function(na_allowed = FALSE, ...){
      super$initialize(na_allowed = na_allowed, ...)
    },
    
    #'@description Validates a year
    #'@param value value
    #'@param ... any other args
    #'@return a validation report, object of class \link{vrule_report}
    validate = function(value, ...){
      rep = super$validate(value, ...)
      if(nrow(rep$report)==0){
        if(!is.na(value)) if(regexpr("^\\d{4}$", value) < 0){
          rep <- create_vrule_report(
            valid = FALSE,
            category = self$getCategory(),
            rule = self$getName(),
            type = self$getType(),
            message = sprintf("Source value %s is not valid year", value)
          )
        }
      }
      return(rep)
    }
  )
)

#' vrule_date
#' @name vrule_date
#' @docType class
#' @importFrom R6 R6Class
#' @export
vrule_date <- R6Class("vrule_date",
  inherit = vrule_character,
  private = list(
    category = "Time",
    name = "Date"
  ),
  public = list(
    
    #'@description Initializes a date validation rule
    #'@param na_allowed \code{TRUE} if NA values are allowed, \code{FALSE otherwise}
    #'@param ... any other arg
    initialize = function(na_allowed = FALSE, ...){
      super$initialize(na_allowed = na_allowed, ...)
    },
    
    #'@description Validates a date
    #'@param value value
    #'@param ... any other args
    #'@return a validation report, object of class \link{vrule_report}
    validate = function(value, ...){
      rep = super$validate(value, ...)
      if(nrow(rep$report)==0){
        if(!is.na(value)) if(regexpr("^[1-9]\\d{3}-((0[13578]|1[02])-(0[1-9]|[12][0-9]|3[01])|(0[469]|11)-(0[1-9]|[12][0-9]|30)|(02)-(0[1-9]|[12][0-9]))", value) < 0){
          rep <- create_vrule_report(
            valid = FALSE,
            category = self$getCategory(),
            rule = self$getName(),
            type = self$getType(),
            message = sprintf("Source value %s is not valid date", value)
          )
        }
      }
      return(rep)
    }
  )
)

#' vrule_iso8601_minute
#' @name vrule_iso8601_minute
#' @title Validate an ISO 8601 UTC datetime to minute precision
#' @description
#' Validates UTC datetimes written as \code{YYYY-MM-DDTHH:MMZ}. A valid
#' datetime containing seconds (\code{YYYY-MM-DDTHH:MM:SSZ}) is accepted
#' with a warning because it exceeds the requested minute precision.
#' @docType class
#' @importFrom R6 R6Class
#' @export
vrule_iso8601_minute <- R6Class("vrule_iso8601_minute",
  inherit = vrule_character,
  private = list(
    category = "Time",
    name = "ISO8601 minute"
  ),
  public = list(

    #' @description Initializes an ISO 8601 minute validation rule
    #' @param na_allowed \code{TRUE} if NA values are allowed, \code{FALSE} otherwise
    #' @param ... any other arguments
    initialize = function(na_allowed = FALSE, ...){
      super$initialize(na_allowed = na_allowed, ...)
    },

    #' @description Validates an ISO 8601 UTC datetime to minute precision
    #' @param value value
    #' @param ... any other arguments
    #' @return a validation report, object of class \link{vrule_report}
    validate = function(value, ...){
      rep = super$validate(value, ...)

      if(nrow(rep$report) == 0 && !is.na(value)){
        value = as.character(value)
        minute_pattern = "^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}Z$"
        second_pattern = "^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}Z$"

        valid_datetime = function(x, format){
          parsed = strptime(x, format = format, tz = "UTC")
          !is.na(parsed) && identical(format(parsed, format, tz = "UTC"), x)
        }

        if(grepl(minute_pattern, value)){
          if(!valid_datetime(value, "%Y-%m-%dT%H:%MZ")){
            rep = create_vrule_report(
              valid = FALSE,
              category = self$getCategory(),
              rule = self$getName(),
              type = "ERROR",
              message = sprintf("Source value %s is not a valid ISO 8601 UTC datetime", value)
            )
          }
        }else if(grepl(second_pattern, value) &&
                 valid_datetime(value, "%Y-%m-%dT%H:%M:%SZ")){
          rep = create_vrule_report(
            valid = TRUE,
            category = self$getCategory(),
            rule = self$getName(),
            type = "WARNING",
            message = sprintf("Source value %s includes seconds; expected ISO 8601 minute precision (YYYY-MM-DDTHH:MMZ)", value)
          )
        }else{
          rep = create_vrule_report(
            valid = FALSE,
            category = self$getCategory(),
            rule = self$getName(),
            type = "ERROR",
            message = sprintf("Source value %s is not a valid ISO 8601 UTC datetime to minute precision", value)
          )
        }
      }

      return(rep)
    }
  )
)
