#' @importFrom vcr vcr_configure
RAQSAPItestsetup_helper <- function() {
  path <- NA
  if (file.exists("local.R")) {
    path <- "./"
  } else if (file.exists("tests/testthat/local.R")) {
    path <- "tests/testthat/"
  }

  if (!is.na(path)) {
    source(paste0(path, "local.R"), local = TRUE)
    AQScredentials <- RAQSAPItestsetup_local() #nolint: object_usage_linter
    datamartAPI_user <- AQScredentials$AQSusername
    datamartAPI_key <- AQScredentials$AQSkey
    AQScredentials <- list(
      datamartAPI_user = datamartAPI_user,
      datamartAPI_key = datamartAPI_key
    )
    return(AQScredentials)
  }

  list(
    datamartAPI_user = Sys.getenv("RAQSAPIUSERNAME"),
    datamartAPI_key = Sys.getenv("RAQSAPIKEY")
  )
}

test_credentials <- RAQSAPItestsetup_helper()
filter_sensitive_data <- list()

if (nzchar(test_credentials$datamartAPI_user)) {
  filter_sensitive_data <- append(
    filter_sensitive_data,
    list("<redacted>" = test_credentials$datamartAPI_user)
  )
  filter_sensitive_data <- append(
    filter_sensitive_data,
    list(
      "<redacted>" = utils::URLencode(
        test_credentials$datamartAPI_user,
        reserved = TRUE
      )
    )
  )
}

if (nzchar(test_credentials$datamartAPI_key)) {
  filter_sensitive_data <- append(
    filter_sensitive_data,
    list("<redacted>" = test_credentials$datamartAPI_key)
  )
}

vcr::vcr_configure(
  filter_query_parameters = list(email = "<redacted>", key = "<redacted>"),
  filter_sensitive_data = filter_sensitive_data
)
