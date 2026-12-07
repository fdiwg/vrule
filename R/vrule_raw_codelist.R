#' vrule_raw_codelist
#' @name vrule_raw_codelist
#' @docType class
#' @importFrom R6 R6Class
#' @export
vrule_raw_codelist <- R6Class("vrule_raw_codelist",
  inherit = vrule_abstract_simple,
  private = list(
    category = "Controlled terms",
    name = "Raw Codelist"
  ),
  public = list(
    
    #'@field ref_values ref values
    ref_values = NULL,
    
    #'@description Initializes a raw codelist validation rule
    #'@param ref_values the raw codelists values
    #'@param ... any other arg
    initialize = function(ref_values = NULL, ...){
      super$initialize(...)
      #case of raw values
      self$ref_values = ref_values
    },
    
    #'@description Validates value with a raw codelist validation rule
    #'@param value value
    #'@param ... any other args
    #'@return a validation report, object of class \link{vrule_report}
    validate = function(value, ...){
      rep <- super$validate(value, ...)
      if(length(which(value == self$ref_values))==0){
        rep <- create_vrule_report(
          valid = FALSE,
          category = self$getCategory(),
          rule = self$getName(),
          type = self$getType(),
          message = sprintf("Source value %s is not among allowed values [%s]", 
                            value, paste0(self$ref_values, collapse=","))
        )
      }
      return(rep)
    }
  )
)


#' vrule_codelist_R
#' @name vrule_codelist_R
#' @title Validate against values from an R package
#' @docType class
#' @importFrom R6 R6Class
#' @export
vrule_codelist_R <- R6::R6Class(
  "vrule_codelist_R",
  inherit = vrule_raw_codelist,
  public = list(
    ref_package = NULL,
    ref_data = NULL,

    initialize = function(ref_package, ref_data, ...) {
      ref_env <- new.env(parent = baseenv())

      datasets <- utils::data(package = ref_package)$results[, "Item"]
      utils::data(
        list = datasets,
        package = ref_package,
        envir = ref_env
      )

      ref_values <- eval(parse(text = ref_data), envir = ref_env)

      if (!is.atomic(ref_values) || !is.null(dim(ref_values))) {
        stop("ref_data must return a vector of allowed values.",
             call. = FALSE)
      }

      self$ref_package <- ref_package
      self$ref_data <- ref_data

      super$initialize(ref_values = unique(ref_values), ...)
    }
  )
)
