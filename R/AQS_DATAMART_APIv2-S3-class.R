#' @title AQS_DATAMART_APIv2_validator
#' @description `r lifecycle::badge("stable")`
#'              Helper function to Validate data structure of data before
#'              converting it into an AQS_DATAMART_APIv2 S3 object.
#' @inheritParams RAQSAPI_parameters
#' @importFrom tibble is_tibble
#' @importFrom rlang is_list inherits_any
#' @note The aqsobject must be a two item list each containing a tibble with the
#'       first item named 'Header' and the second 'Data'.
#' @seealso AQS_DATAMART_APIv2-S3-class
#' @return NULL
#' @noRd
#' @keywords internal
AQS_DATAMART_APIv2_validator <- function(.AQSobject) {
  if (
    rlang::is_list(.AQSobject) &&
      length(.AQSobject) > 0 &&
      all(vapply(.AQSobject, inherits, logical(1), what = "AQS_DATAMART_APIv2"))
  ) {
    for (object in .AQSobject) {
      AQS_DATAMART_APIv2_validator(object)
    }
    return(invisible())
  }

  header <- .AQSobject[["Header"]]
  data <- .AQSobject[["Data"]]

  stopifnot(
    rlang::is_list(.AQSobject),
    length(.AQSobject) == 2,
    identical(names(.AQSobject), c("Header", "Data")),
    tibble::is_tibble(header),
    tibble::is_tibble(data)
  )

  if (inherits(.AQSobject, "AQS_DATAMART_APIv2")) {
    stopifnot(
      inherits(header, "AQS_DATAMART_APIv2_Header"),
      inherits(data, "AQS_DATAMART_APIv2_Data")
    )
  }

  return(invisible())
}


#' @title AQS_DATAMART_APIv2-S3-class
#' @name new_AQS_DATAMART_APIv2
#' @description `r lifecycle::badge("stable")` AQS_DATAMART_APIv2
#'    AQS_DATAMART_APIv2 is a relatively simple R S3 object composed of two
#'    named lists. The first list, ($Header) in a tibble which contains the header
#'    information. The Header contains status information regarding the request
#'    (success/fail), any applicable error messages returned from the API, if
#'    any exist, the URL used in the request, a date and time stamp noting when
#'    request was received and other useful information. The second item of an
#'    AQS_DATAMART_APIv2 S3 object ($Data) is a tibble which contains the actual
#'    data being requested.
#'  @param x A 2 item named list in which the first item ($Header) is a
#'               tibble of header information from the AQS API and the second
#'               item ($Data) is a tibble of the data returned.
#'    * AQS_DATAMART_APIv2 S2 objects are feature to lists.
#'        * The first item in the list ($HEADER), is a tibble which contains
#'          the header information. The Header contains status information
#'          regarding the request (success/fail), any applicable error messages
#'          returned from the API, if any exist, the URL used in the request, a
#'          date and time stamp noting when request was received and other
#'          useful information.
#'        * The seconds item in the list ($Data), is a tibble which contains the
#'          actual data being requested. This is stored as a tibble.
#' @importFrom methods setOldClass
#' @importFrom tibble tibble tibble is_tibble
#' @importFrom magrittr %>%
#' @importFrom rlang abort is_list
#' @note The .x must be a two item list each containing a tibble with the
#'       first item named 'Header' and the second 'Data'.
#' @return a AQS_DATAMART_APIv2 S3 object that is the return value from the
#'            AQS API. A AQS_DATAMART_APIv2 is a 2 item named list in which the
#'            first item ($Header) is a tibble of header information from the
#'            AQS API and the second item ($Data) is a tibble of the data
#'            returned.
#' @seealso tibble::tibble#'
#' @keywords internal
#' @rdname AQS_DATAMART_APIv2-S3-class
new_AQS_DATAMART_APIv2 <- function(x) {
  if (!(rlang::is_list(x) & length(x) == 2)) {
    rlang::abort(message = "x should be a two item list")
  }
  names(x) <- c("Header", "Data")
  x[[1]] %<>% tibble::new_tibble(class = c("AQS_DATAMART_APIv2_Header"))
  x[[2]] %<>% tibble::new_tibble(class = c("AQS_DATAMART_APIv2_Data"))
  class(x) <- c("AQS_DATAMART_APIv2")
  AQS_DATAMART_APIv2_validator(x)
  return(x)
}
