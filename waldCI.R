library(methods)

# 1. S4 Class and Validator

#' Wald Confidence Interval S4 Class
#'
#' Stores a point estimate, standard error, and confidence level.
#' @slot estimate Point estimate.
#' @slot se Standard error.
#' @slot conf Confidence level.
setClass(
  "waldCI",
  slots = c(
    estimate = "numeric",
    se = "numeric",
    conf = "numeric"
  ),
  validity = function(object) {
    if (length(object@estimate) != 1 ||
        !is.finite(object@estimate)) {
      return("Estimate must be a single finite number.")
    }
    
    if (length(object@se) != 1 ||
        !is.finite(object@se) ||
        object@se < 0) {
      return("Standard error must be finite and non-negative.")
    }
    
    if (length(object@conf) != 1 ||
        !is.finite(object@conf) ||
        object@conf <= 0 ||
        object@conf >= 1) {
      return("Confidence level must be between 0 and 1.")
    }
    
    z <- qnorm((1 + object@conf) / 2)
    lower <- object@estimate - z * object@se
    upper <- object@estimate + z * object@se
    
    if (!is.finite(lower) || !is.finite(upper)) {
      return("Confidence interval bounds must be finite.")
    }
    
    TRUE
  }
)


# 2. Constructor

#' Construct a Wald Confidence Interval
#'
#' @param level Confidence level between 0 and 1.
#' @param mean Point estimate.
#' @param sterr Standard error.
#' @param lb Lower confidence bound.
#' @param ub Upper confidence bound.
#' @return A valid waldCI object.
new_waldCI <- function(level, mean = NULL, sterr = NULL,
                       lb = NULL, ub = NULL) {
  
  if (!is.numeric(level) ||
      length(level) != 1 ||
      !is.finite(level) ||
      level <= 0 || level >= 1) {
    stop("Confidence level must be between 0 and 1.")
  }
  
  if (!is.null(mean) && !is.null(sterr) &&
      is.null(lb) && is.null(ub)) {
    
    if (!is.numeric(mean) || !is.numeric(sterr)) {
      stop("Mean and standard error must be numeric.")
    }
    
    object <- new(
      "waldCI",
      estimate = mean,
      se = sterr,
      conf = level
    )
    
  } else if (!is.null(lb) && !is.null(ub) &&
             is.null(mean) && is.null(sterr)) {
    
    if (!is.numeric(lb) || !is.numeric(ub) ||
        length(lb) != 1 || length(ub) != 1 ||
        !is.finite(lb) || !is.finite(ub)) {
      stop("Bounds must be single finite numeric values.")
    }
    
    if (lb > ub) {
      stop("Lower bound cannot exceed upper bound.")
    }
    
    z <- qnorm((1 + level) / 2)
    estimate <- (lb + ub) / 2
    se <- (ub - lb) / (2 * z)
    
    object <- new(
      "waldCI",
      estimate = estimate,
      se = se,
      conf = level
    )
    
  } else {
    stop("Provide either mean and sterr or lb and ub.")
  }
  
  validObject(object)
  object
}


# 3. Show Method

#' Display a Wald Confidence Interval
#' @param object A waldCI object.
#' @return Invisibly returns the object.
setMethod("show", "waldCI", function(object) {
  cat("Wald Confidence Interval\n")
  cat("Mean:", object@estimate, "\n")
  cat("Standard Error:", object@se, "\n")
  cat("Confidence Level:", object@conf, "\n")
  cat("Interval: [", 
      object@estimate - qnorm((1 + object@conf) / 2) * object@se,
      ",",
      object@estimate + qnorm((1 + object@conf) / 2) * object@se,
      "]\n")
  invisible(object)
})


# 4. Accessors

#' Get the Lower Confidence Bound
#' @param x A waldCI object.
#' @return The lower confidence bound.
setGeneric("lb", function(x) standardGeneric("lb"))

setMethod("lb", "waldCI", function(x) {
  x@estimate - qnorm((1 + x@conf) / 2) * x@se
})

#' Get the Upper Confidence Bound
#' @param x A waldCI object.
#' @return The upper confidence bound.
setGeneric("ub", function(x) standardGeneric("ub"))

setMethod("ub", "waldCI", function(x) {
  x@estimate + qnorm((1 + x@conf) / 2) * x@se
})

#' Get the Point Estimate
#' @param x A waldCI object.
#' @param ... Additional arguments.
#' @return The point estimate.
setMethod("mean", "waldCI", function(x, ...) {
  x@estimate
})

#' Get the Standard Error
#' @param x A waldCI object.
#' @return The standard error.
setGeneric("sterr", function(x) standardGeneric("sterr"))

setMethod("sterr", "waldCI", function(x) {
  x@se
})

#' Get the Confidence Level
#' @param x A waldCI object.
#' @return The confidence level.
setGeneric("level", function(x) standardGeneric("level"))

setMethod("level", "waldCI", function(x) {
  x@conf
})


# 5. Setters

#' Set the Lower Confidence Bound
#' @param x A waldCI object.
#' @param value New lower bound.
#' @return Updated waldCI object.
setGeneric("lb<-", function(x, value) standardGeneric("lb<-"))

setReplaceMethod("lb", "waldCI", function(x, value) {
  new_object <- new_waldCI(
    level = level(x),
    lb = value,
    ub = ub(x)
  )
  validObject(new_object)
  new_object
})

#' Set the Upper Confidence Bound
#' @param x A waldCI object.
#' @param value New upper bound.
#' @return Updated waldCI object.
setGeneric("ub<-", function(x, value) standardGeneric("ub<-"))

setReplaceMethod("ub", "waldCI", function(x, value) {
  new_object <- new_waldCI(
    level = level(x),
    lb = lb(x),
    ub = value
  )
  validObject(new_object)
  new_object
})

#' Set the Point Estimate
#' @param x A waldCI object.
#' @param value New point estimate.
#' @return Updated waldCI object.
setGeneric("mean<-", function(x, value) standardGeneric("mean<-"))

setReplaceMethod("mean", "waldCI", function(x, value) {
  x@estimate <- value
  validObject(x)
  x
})

#' Set the Standard Error
#' @param x A waldCI object.
#' @param value New standard error.
#' @return Updated waldCI object.
setGeneric("sterr<-", function(x, value) standardGeneric("sterr<-"))

setReplaceMethod("sterr", "waldCI", function(x, value) {
  x@se <- value
  validObject(x)
  x
})

#' Set the Confidence Level
#' @param x A waldCI object.
#' @param value New confidence level.
#' @return Updated waldCI object.
setGeneric("level<-", function(x, value) standardGeneric("level<-"))

setReplaceMethod("level", "waldCI", function(x, value) {
  x@conf <- value
  validObject(x)
  x
})


# 6. Contains Method

#' Check Whether Values Are Within a Confidence Interval
#' @param x A waldCI object.
#' @param value Numeric value or vector.
#' @return Logical indicating whether each value is contained.
setGeneric(
  "contains",
  function(x, value) standardGeneric("contains")
)

setMethod("contains", "waldCI", function(x, value) {
  if (!is.numeric(value)) {
    stop("Value must be numeric.")
  }
  
  value >= lb(x) & value <= ub(x)
})


# 7. Overlap Method

#' Check Whether Two Confidence Intervals Overlap
#' @param x First waldCI object.
#' @param y Second waldCI object.
#' @return TRUE if the intervals overlap, otherwise FALSE.
setGeneric(
  "overlap",
  function(x, y) standardGeneric("overlap")
)

setMethod(
  "overlap",
  signature(x = "waldCI", y = "waldCI"),
  function(x, y) {
    lb(x) <= ub(y) && lb(y) <= ub(x)
  }
)


# 8. as.numeric Method

#' Convert a Confidence Interval to Numeric Bounds
#' @param x A waldCI object.
#' @param ... Additional arguments.
#' @return Numeric vector containing lower and upper bounds.
setGeneric("as.numeric")

setMethod("as.numeric", "waldCI", function(x, ...) {
  c(lb(x), ub(x))
})


# 9. transformCI Method

#' Transform a Wald Confidence Interval
#'
#' Only monotonic functions should be used for transformation.
#' @param x A waldCI object.
#' @param fun A transformation function.
#' @return A transformed waldCI object.
setGeneric(
  "transformCI",
  function(x, fun) standardGeneric("transformCI")
)

setMethod("transformCI", "waldCI", function(x, fun) {
  if (!is.function(fun)) {
    stop("Transformation must be a function.")
  }
  
  warning("Only monotonic functions should be used.")
  
  bounds <- fun(c(lb(x), ub(x)))
  
  if (!is.numeric(bounds) ||
      length(bounds) != 2 ||
      any(!is.finite(bounds))) {
    stop("Transformation must return two finite numeric bounds.")
  }
  
  new_waldCI(
    level = level(x),
    lb = min(bounds),
    ub = max(bounds)
  )
})