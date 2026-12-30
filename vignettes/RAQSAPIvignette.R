## ----SETUP, echo = FALSE, message = FALSE, warning = FALSE--------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>",
  tidy.ops = list(width.cutoff = 80),
  tidy = TRUE
)
options(rmarkdown.html_vignette.check_title = FALSE)
options(tinytex.verbose = TRUE)

## ----_EPA_Disclaimer, results='asis', echo=FALSE------------------------------
disclaimer <- paste(
  "This software/application was developed by the U.S. Environmental Protection Agency (USEPA).",
  "No warranty expressed or implied is made regarding the accuracy or utility of the system, nor shall the act of",
  "distribution constitute any such warranty. The USEPA has relinquished control of the information and no longer has",
  "responsibility to protect the integrity, confidentiality or availability of the information. Any reference to specific",
  "commercial products, processes, or services by service mark, trademark, manufacturer, or otherwise, does not constitute",
  "or imply their endorsement, recommendation or favoring by the USEPA. The USEPA seal and logo shall not be used in any",
  "manner to imply endorsement of any commercial product or activity by the USEPA or the United States Government."
)

if (knitr::is_html_output(excludes = c("markdown", "gfm"))) {
  cat(
    '<div role="note" style="border: 1px solid #c8d7e6; border-left: 4px solid #0d6efd; ',
    'background-color: #f8f9fa; padding: 0.75em 1em; margin: 1em 0;">\n',
    "<strong>Note.</strong>\n<p>",
    disclaimer,
    "</p>\n",
    "</div>\n",
    sep = ""
  )
} else if (knitr::is_latex_output()) {
  cat(
    "\\begin{center}\n",
    "\\fbox{\\begin{minipage}{0.95\\linewidth}\n",
    "\\textbf{Note.} ",
    disclaimer,
    "\n",
    "\\end{minipage}}\n",
    "\\end{center}\n",
    sep = ""
  )
} else if (knitr::pandoc_to() == "gfm") {
  cat(
    "```{=gfm}\n",
    "> [!NOTE]\n>\n> ",
    disclaimer,
    "\n",
    "```\n",
    sep = ""
  )
} else {
  cat("> [!NOTE]\n>\n> ", disclaimer, "\n", sep = "")
}

## ----_Intro_warningbox, results='asis', echo=FALSE----------------------------
alert_type <- "Warning"
alert_text <- paste(
  "US EPA's AQS Data Mart API V2 is currently in beta phase of development, the API interface has not been finalized.",
  "This means that certain functionality of the API may change or be removed without notice. As a result, this package",
  "is also currently marked as beta and may also change to reflect any changes made to the Data Mart API or in respect",
  "to improvements in the design, functionality, quality and documentation of this package. The authors assume no",
  "liability for any problems that may occur as a result of using this package, the Data Mart service, any software,",
  "service, hardware, or user accounts that may utilize this package."
)
alert_color <- "#b45309"
alert_background <- "#fff7ed"

if (knitr::is_html_output(excludes = c("markdown", "gfm"))) {
  cat(
    '<div role="alert" style="border: 1px solid ',
    alert_color,
    '; border-left: 4px solid ',
    alert_color,
    '; background-color: ',
    alert_background,
    '; padding: 0.75em 1em; margin: 1em 0;">\n',
    "<strong>",
    alert_type,
    ".</strong>\n<p>",
    alert_text,
    "</p>\n",
    "</div>\n",
    sep = ""
  )
} else if (knitr::is_latex_output()) {
  cat(
    "\\begin{center}\n",
    "\\fbox{\\begin{minipage}{0.95\\linewidth}\n",
    "\\textbf{",
    alert_type,
    ".} ",
    alert_text,
    "\n",
    "\\end{minipage}}\n",
    "\\end{center}\n",
    sep = ""
  )
} else if (knitr::pandoc_to() == "gfm") {
  cat(
    "```{=gfm}\n> [!WARNING]\n>\n> ",
    alert_text,
    "\n```\n",
    sep = ""
  )
} else {
  cat("> [!WARNING]\n>\n> ", alert_text, "\n", sep = "")
}

## ----results='asis', echo=FALSE-----------------------------------------------
alert_type <- "Caution"
alert_text <- paste(
  "The development version of RAQSAPI contains code that has not yet been thoroughly tested and is more likely to",
  "contain bugs. It is recommended that the stable CRAN version be installed for production use."
)
alert_color <- "#b45309"
alert_background <- "#fff7ed"

if (knitr::is_html_output(excludes = c("markdown", "gfm"))) {
  cat(
    '<div role="alert" style="border: 1px solid ',
    alert_color,
    '; border-left: 4px solid ',
    alert_color,
    '; background-color: ',
    alert_background,
    '; padding: 0.75em 1em; margin: 1em 0;">\n',
    "<strong>",
    alert_type,
    ".</strong>\n<p>",
    alert_text,
    "</p>\n",
    "</div>\n",
    sep = ""
  )
} else if (knitr::is_latex_output()) {
  cat(
    "\\begin{center}\n",
    "\\fbox{\\begin{minipage}{0.95\\linewidth}\n",
    "\\textbf{",
    alert_type,
    ".} ",
    alert_text,
    "\n",
    "\\end{minipage}}\n",
    "\\end{center}\n",
    sep = ""
  )
} else if (knitr::pandoc_to() == "gfm") {
  cat(
    "```{=gfm}\n> [!CAUTION]\n>\n> ",
    alert_text,
    "\n```\n",
    sep = ""
  )
} else {
  cat("> [!CAUTION]\n>\n> ", alert_text, "\n", sep = "")
}

## ----results='asis', echo=FALSE-----------------------------------------------
alert_type <- "Note"
alert_text <- paste(
  "The credentials used to access AQS Data Mart API is not the same as the credentials used to access AQS. AQS users",
  "who do not have access to the AQS Data Mart will need to create new credentials."
)
alert_color <- "#0d6efd"
alert_background <- "#f8f9fa"

if (knitr::is_html_output(excludes = c("markdown", "gfm"))) {
  cat(
    '<div role="note" style="border: 1px solid ',
    alert_color,
    '; border-left: 4px solid ',
    alert_color,
    '; background-color: ',
    alert_background,
    '; padding: 0.75em 1em; margin: 1em 0;">\n',
    "<strong>",
    alert_type,
    ".</strong>\n<p>",
    alert_text,
    "</p>\n",
    "</div>\n",
    sep = ""
  )
} else if (knitr::is_latex_output()) {
  cat(
    "\\begin{center}\n",
    "\\fbox{\\begin{minipage}{0.95\\linewidth}\n",
    "\\textbf{",
    alert_type,
    ".} ",
    alert_text,
    "\n",
    "\\end{minipage}}\n",
    "\\end{center}\n",
    sep = ""
  )
} else if (knitr::pandoc_to() == "gfm") {
  cat(
    "```{=gfm}\n> [!NOTE]\n>\n> ",
    alert_text,
    "\n```\n",
    sep = ""
  )
} else {
  cat("> [!NOTE]\n>\n> ", alert_text, "\n", sep = "")
}

## ----eval=FALSE---------------------------------------------------------------
# install.packages("keyring")

## ----eval=FALSE---------------------------------------------------------------
#   keyring::has_keyring_support()

## ----eval=FALSE---------------------------------------------------------------
#   library("keyring")
#   keyring::key_set(service = "AQSDatamart",
#                    username = "<user email account>")

## ----eval=FALSE, tidy=FALSE---------------------------------------------------
#   library(RAQSAPI)
#   library(keyring)
#   datamartAPI_user <- "<user email account>"
#   server <- "AQSDatamart"

## ----eval=FALSE---------------------------------------------------------------
#   aqs_credentials(username = datamartAPI_user,
#                   key = key_get(service = server,
#                                 username = datamartAPI_user
#                                 )
#                   )

## ----results='asis', echo=FALSE, fig.alt="A short animated gif that demonstrates how to use RAQSAPI"----
if (!knitr::is_latex_output()) {
  cat(
    "## RAQSAPI usage demonstration",
    "Here is a short usage demonstration of RAQSAPI:",
    sep = "\n"
  )

  gif <- "../../man/figures/RAQSAPI-demo.gif"
  print(file.exists(gif))
  print(getwd())

  knitr::include_graphics(gif)
}

## ----RAQSAPIfun_all, echo = FALSE, comment = NA-------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")
invisible(library(magrittr, warn.conflicts = FALSE, quietly = TRUE))
invisible(library(stringr, warn.conflicts = FALSE, quietly = TRUE))
invisible(library(tibble, warn.conflicts = FALSE, quietly = TRUE))
invisible(library(glue, warn.conflicts = FALSE, quietly = TRUE))

RAQSAPI_functions <- c(
  "aqs_annualsummary_by_box",
  "aqs_annualsummary_by_cbsa",
  "aqs_annualsummary_by_county",
  "aqs_annualsummary_by_site",
  "aqs_annualsummary_by_state",
  "aqs_cbsas",
  "aqs_classes",
  "aqs_counties_by_state",
  "aqs_credentials",
  "aqs_dailysummary_by_box",
  "aqs_dailysummary_by_cbsa",
  "aqs_dailysummary_by_county",
  "aqs_dailysummary_by_site",
  "aqs_dailysummary_by_state",
  "aqs_fields_by_service",
  "aqs_isavailable",
  "aqs_knownissues",
  "aqs_mas",
  "aqs_monitors_by_box",
  "aqs_monitors_by_cbsa",
  "aqs_monitors_by_county",
  "aqs_monitors_by_site",
  "aqs_monitors_by_state",
  "aqs_parameters_by_class",
  "aqs_pqaos",
  "aqs_qa_annualperformanceeval_by_county",
  "aqs_qa_annualperformanceeval_by_MA",
  "aqs_qa_annualperformanceeval_by_pqao",
  "aqs_qa_annualperformanceeval_by_site",
  "aqs_qa_annualperformanceeval_by_state",
  "aqs_qa_annualperformanceevaltransaction_by_county",
  "aqs_qa_annualperformanceevaltransaction_by_MA",
  "aqs_qa_annualperformanceevaltransaction_by_pqao",
  "aqs_qa_annualperformanceevaltransaction_by_site",
  "aqs_qa_annualperformanceevaltransaction_by_state",
  "aqs_qa_blanks_by_county",
  "aqs_qa_blanks_by_MA",
  "aqs_qa_blanks_by_pqao",
  "aqs_qa_blanks_by_site",
  "aqs_qa_blanks_by_state",
  "aqs_qa_collocated_assessments_by_county",
  "aqs_qa_collocated_assessments_by_MA",
  "aqs_qa_collocated_assessments_by_pqao",
  "aqs_qa_collocated_assessments_by_site",
  "aqs_qa_collocated_assessments_by_state",
  "aqs_qa_flowrateaudit_by_county",
  "aqs_qa_flowrateaudit_by_MA",
  "aqs_qa_flowrateaudit_by_pqao",
  "aqs_qa_flowrateaudit_by_site",
  "aqs_qa_flowrateaudit_by_state",
  "aqs_qa_flowrateverification_by_county",
  "aqs_qa_flowrateverification_by_MA",
  "aqs_qa_flowrateverification_by_pqao",
  "aqs_qa_flowrateverification_by_site",
  "aqs_qa_flowrateverification_by_state",
  "aqs_qa_one_point_qc_by_county",
  "aqs_qa_one_point_qc_by_MA",
  "aqs_qa_one_point_qc_by_pqao",
  "aqs_qa_one_point_qc_by_site",
  "aqs_qa_one_point_qc_by_state",
  "aqs_qa_pep_audit_by_county",
  "aqs_qa_pep_audit_by_MA",
  "aqs_qa_pep_audit_by_pqao",
  "aqs_qa_pep_audit_by_site",
  "aqs_qa_pep_audit_by_state",
  "aqs_quarterlysummary_by_box",
  "aqs_quarterlysummary_by_county",
  "aqs_quarterlysummary_by_pqao",
  "aqs_quarterlysummary_by_site",
  "aqs_quarterlysummary_by_state",
  "aqs_removeheader",
  "aqs_revisionhistory",
  "aqs_sampledata_by_box",
  "aqs_sampledata_by_cbsa",
  "aqs_sampledata_by_county",
  "aqs_sampledata_by_site",
  "aqs_sampledata_by_state",
  "aqs_sampledurations",
  "aqs_sign_up",
  "aqs_sites_by_county",
  "aqs_states",
  "aqs_transactionsample_by_county",
  "aqs_transactionsample_by_site",
  "aqs_transactionsample_by_state",
  "aqs_transactionsample_by_MA"
)

RAQSAPI_functions %>%
  cat(sep = "  \n")

## ----SIGNUPANDCREDENTIALS, echo = FALSE, comment = NA-------------------------
signupandcredentials <- paste(".sign_up", ".credentials", sep = "|")

str_subset(string = RAQSAPI_functions, pattern = signupandcredentials) %>%
  cat(sep = "  \n")

## ----METADATAFUNCTIONS, echo = FALSE, comment = NA----------------------------
metadatafunctions <- paste(
  ".available",
  ".fields_by_service",
  ".aqs_revisionhistory",
  ".aqs_parameters_by_class",
  ".knownissues",
  sep = "|"
)

str_subset(string = RAQSAPI_functions, pattern = metadatafunctions) %>%
  cat(sep = "  \n")

## ----LISTFUNCTIONS, echo = FALSE, comment = NA--------------------------------
listfunctions <- paste(
  ".states",
  ".counties_by_state",
  ".sites_by_county",
  ".aqs_sampledurations",
  ".cbsas",
  ".classes",
  ".pqaos",
  ".mas",
  sep = "|"
)

str_subset(string = RAQSAPI_functions, pattern = listfunctions) %>%
  cat(sep = "  \n")

## ----results='asis', echo=FALSE-----------------------------------------------
alert_type <- "Important"
alert_text <- paste(
  "AQS Data Mart API restricts the maximum amount of monitoring data to one full year of data per API call. These",
  "functions are able to return multiple years of data by making repeated calls to the API. Each call to the Data Mart",
  "API will take time to complete. The more years of data being requested the longer RAQSAPI will take to return the",
  "results."
)
alert_color <- "#1d4ed8"
alert_background <- "#eff6ff"

if (knitr::is_html_output(excludes = c("markdown", "gfm"))) {
  cat(
    '<div role="note" style="border: 1px solid ',
    alert_color,
    '; border-left: 4px solid ',
    alert_color,
    '; background-color: ',
    alert_background,
    '; padding: 0.75em 1em; margin: 1em 0;">\n',
    "<strong>",
    alert_type,
    ".</strong>\n<p>",
    alert_text,
    "</p>\n",
    "</div>\n",
    sep = ""
  )
} else if (knitr::is_latex_output()) {
  cat(
    "\\begin{center}\n",
    "\\fbox{\\begin{minipage}{0.95\\linewidth}\n",
    "\\textbf{",
    alert_type,
    ".} ",
    alert_text,
    "\n",
    "\\end{minipage}}\n",
    "\\end{center}\n",
    sep = ""
  )
} else if (knitr::pandoc_to() == "gfm") {
  cat(
    "```{=gfm}\n> [!IMPORTANT]\n>\n> ",
    alert_text,
    "\n```\n",
    sep = ""
  )
} else {
  cat("> [!IMPORTANT]\n>\n> ", alert_text, "\n", sep = "")
}

## ----_by_Sitefunctions, echo = FALSE, comment = NA----------------------------
by_sitefunctions <- paste("_by_site", sep = "|")

str_subset(string = RAQSAPI_functions, pattern = by_sitefunctions) %>%
  cat(sep = "  \n")

## ----_by_countyfuncions, echo = FALSE, comment = NA---------------------------
by_countyfunctions <- paste("._by_county", sep = "|")

str_subset(string = RAQSAPI_functions, pattern = by_countyfunctions) %>%
  cat(sep = "  \n")

## ----_by_STATEfunctions, echo = FALSE, comment = NA---------------------------
by_STATEfunctions <- paste("._by_state", sep = "|")

str_subset(string = RAQSAPI_functions, pattern = by_STATEfunctions) %>%
  cat(sep = "  \n")

## ----_by_MAfunctions, echo = FALSE, comment = NA------------------------------
by_MAfunctions <- paste("._by_MA", sep = "|")

str_subset(string = RAQSAPI_functions, pattern = by_MAfunctions) %>%
  cat(sep = "  \n")

## ----bycbsafunctions, echo = FALSE, comment = NA------------------------------
by_cbsafunctions <- paste("._by_cbsa", sep = "|")

str_subset(string = RAQSAPI_functions, pattern = by_cbsafunctions) %>%
  cat(sep = "  \n")

## ----_by_pqaofunctions, echo = FALSE, comment = NA----------------------------
by_pqaofunctions <- paste("._by_pqao", sep = "|")

str_subset(string = RAQSAPI_functions, pattern = by_pqaofunctions) %>%
  cat(sep = "  \n")

## ----_by_BOXfunctions, echo = FALSE, comment = NA-----------------------------
by_BOXfunctions <- paste("._by_box", sep = "|")

str_subset(string = RAQSAPI_functions, pattern = by_BOXfunctions) %>%
  cat(sep = "  \n")

## ----misc, echo = FALSE, comment = NA-----------------------------------------
misc_functions <- paste("aqs_removeheader", sep = "|")

str_subset(string = RAQSAPI_functions, pattern = misc_functions) %>%
  cat(sep = "  \n")

## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(echo = TRUE)
