utils::globalVariables(c("model.frame"))
utils::globalVariables(c("FLQuants"))
utils::globalVariables(c("ssb"))
utils::globalVariables(c("rec"))
utils::globalVariables(c("predict"))
utils::globalVariables(c("residuals"))
utils::globalVariables(c("ldply"))

#' diags
#' @description 
#' Reads catch per unit effort (CPUE) diagnostics from stock assessment files.
#'       
#' @aliases 
#' diags-method
#' diags,character,character-method

#' @param object name of file or dir where the data are read from. 
#' @param method stock assessment method type one of \code{c("2box","aspic","adapt","bsp","mfcl","ss","sam","vpa")}
#' @param ... any other parameters
#' @return a \code{data.frame} with observed and fitted values by CPUE series.
#' @docType methods
#' @rdname diags
#' @export
#' 
#' @examples
#' \dontrun{
#'   ## read in data from an ASPIC results file
#'   diagAsp=diags("aspic.prn","aspic")
#'   
#'   ## example data set
#'   data(diagAspic)
#'   head(diagAspic)
#'   }
setGeneric('diags',   function(object,method,...) standardGeneric('diags'))

setMethod('diags',  signature(object='character',method="character"), function(object,method=c("aspic","adapt","bsp","mfcl","ss","sam"),...) {
  
  method=tolower(method)
  if (any("2box" == method)) method["2box" == method]="adapt"   
  switch(substr(method[1],1,2),
         ad=diags.vpa2box( object,...),
         as=diagUaspic(object,...),
         bs=diagUbsp(  object,...),
         mf=diagUmfcl( object,...),
         ss=if (requireNamespace("sstruth", quietly = TRUE))
              sstruth::diagSS(object, ...) else diagUss(object, ...),
         sa=diagUsam(  object,...))
})

setMethod("diags", signature(object = "list", method = "character"),
          function(object, method, ...) {
            if (!requireNamespace("sstruth", quietly = TRUE))
              stop("diags() for a list needs the sstruth package.", call. = FALSE)
            m <- tolower(method[1])
            if (startsWith(m, "ja"))
              return(sstruth::diagJabba(object, ...))
            if (startsWith(m, "ss")) {
              ssdir <- if (!is.null(object$ssDir)) object$ssDir else object$path
              if (is.null(ssdir) || is.na(ssdir))
                stop("For method='ss', list input must contain ssDir or path.")
              return(sstruth::diagSS(ssdir, ...))
            }
            stop("Unsupported list input method: ", method)
          })

setMethod("diags", signature(object = "data.frame", method = "character"),
          function(object, method, residual_col = "residual", se_col = "se", ...) {
            if (!requireNamespace("sstruth", quietly = TRUE))
              stop("diags() for a data.frame needs the sstruth package.", call. = FALSE)
            m <- tolower(method[1])
            if (!startsWith(m, "st"))
              stop("For data.frame, use method='standard'.")
            sstruth::diagStandard(object, residual_col = residual_col, se_col = se_col)
          })

setGeneric('diagUsam',    function(x,...) standardGeneric('diagUsam'))

#' @title diagUss
#'
#' @description
#' Reads CPUE diagnostics from an SS3 results directory.
#'
#' @param x directory containing SS3 output
#' @param ... any other arguments
#'
#' @return an \code{data.frame} object
#' @aliases diagUss-method diagUss,character-method
#'
#' @export
#' @rdname diagUss
#'
setGeneric('diagUss',     function(x,...) standardGeneric('diagUss'))
setGeneric('diagUmfcl',   function(x,...) standardGeneric('diagUmfcl'))
setGeneric('diagUbsp',    function(x,...) standardGeneric('diagUbsp'))
setGeneric('diagUaspic',  function(x,...) standardGeneric('diagUaspic'))


setMethod('diagUsam',   signature(x='character'), function(x,...) .diagUsam(  x,...))
setMethod('diagUss',    signature(x='character'), function(x,...) .diagUss(   x,...))
setMethod('diagUmfcl',  signature(x='character'), function(x,...) .diagUmfcl( x,...))
setMethod('diagUbsp',   signature(x='character'), function(x,...) .diagUbsp(  x,...))
setMethod('diagUaspic', signature(x='character'), function(x,...) .diagUaspic(x,...))
