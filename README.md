Introduction to the RAQSAPI package
================
true

- [EPA Disclaimer](#epa-disclaimer)
- [Introduction](#introduction)
  - [How to Pronounce RAQSAPI](#how-to-pronounce-raqsapi)
- [About the timeliness of AQS Data](#about-the-timeliness-of-aqs-data)
- [Installing RAQSAPI](#installing-raqsapi)
  - [Option 1: Installing the stable version from CRAN (preferred
    method)](#option-1-installing-the-stable-version-from-cran-preferred-method)
  - [Option 2: Installing the development version of RAQSAPI
    (unstable)](#option-2-installing-the-development-version-of-raqsapi-unstable)
- [Using The RAQSAPI library](#using-the-raqsapi-library)
  - [Load RAQSAPI](#load-raqsapi)
  - [Sign up and setting up user credentials with the RAQSAPI
    library](#sign-up-and-setting-up-user-credentials-with-the-raqsapi-library)
  - [(suggested) Use the `keyring` package to manage
    credentials](#suggested-use-the-keyring-package-to-manage-credentials)
  - [RAQSAPI usage demonstration](#raqsapi-usage-demonstration)
  - [Data Mart aggregate functions](#data-mart-aggregate-functions)
    - [See the RAQSAPI vignette for more
      details](#see-the-raqsapi-vignette-for-more-details)
  - [pyaqsapi; a port of RAQSAPI to the python 3 programming
    environment](#pyaqsapi-a-port-of-raqsapi-to-the-python-3-programming-environment)
- [Acknowledgements](#acknowledgements)
- [References](#references)

<img src="./vignettes/figures/RAQSAPIhexsticker.png" alt="RAQSAPI hexsticker" align="right" width="150" height="150">

<!-- badges: start -->

[![Project Status: Active – The project has reached a stable, usable
state\
and is being actively
developed.](https://www.repostatus.org/badges/latest/active.svg)](https://www.repostatus.org/#active)
[![R-CMD-check](https://github.com/USEPA/RAQSAPI/workflows/R-CMD-check/badge.svg)](https://github.com/USEPA/RAQSAPI/actions)
[![CRAN
status](https://www.r-pkg.org/badges/version/RAQSAPI)](https://CRAN.R-project.org/package=RAQSAPI)
[![metacran
downloads](https://cranlogs.r-pkg.org/badges/RAQSAPI)](https://cran.r-project.org/package=RAQSAPI)
[![lifecycle](https://img.shields.io/badge/lifecycle-maturing-blue.svg)](https://lifecycle.r-lib.org/articles/stages.html)
[![license](https://img.shields.io/badge/license-MIT-green)](https://choosealicense.com/licenses/mit/)
[![Last-changedate](https://img.shields.io/badge/last%20change-%202026--12--29-yellowgreen.svg)](/commits/master)
[![pkgcheck](https://github.com/USEpa/RAQSAPI/workflows/pkgcheck/badge.svg)](https://github.com/USEpa/\%20/RAQSAPI/.github/workflows/pkgcheck.yaml)
[![Status at rOpenSci Software Peer
Review](https://badges.ropensci.org/744_status.svg)](https://github.com/ropensci/software-review/issues/744)
![OSS
Lifecycle](https://img.shields.io/osslifecycle?file_url=https%3A%2F%2Fgithub.com%2FUSEPA%2FRAQSAPI%2Fblob%2Fmain%2FOSSMETADATA&style=plastic)
<!-- badges: end -->

# EPA Disclaimer

> [!NOTE]
>
> This software/application was developed by the U.S. Environmental Protection Agency (USEPA). No warranty expressed or implied is made regarding the accuracy or utility of the system, nor shall the act of distribution constitute any such warranty. The USEPA has relinquished control of the information and no longer has responsibility to protect the integrity, confidentiality or availability of the information. Any reference to specific commercial products, processes, or services by service mark, trademark, manufacturer, or otherwise, does not constitute or imply their endorsement, recommendation or favoring by the USEPA. The USEPA seal and logo shall not be used in any manner to imply endorsement of any commercial product or activity by the USEPA or the United States Government.

> [!WARNING]
>
> US EPA's AQS Data Mart API V2 is currently in beta phase of development, the API interface has not been finalized. This means that certain functionality of the API may change or be removed without notice. As a result, this package is also currently marked as beta and may also change to reflect any changes made to the Data Mart API or in respect to improvements in the design, functionality, quality and documentation of this package. The authors assume no liability for any problems that may occur as a result of using this package, the Data Mart service, any software, service, hardware, or user accounts that may utilize this package.

# Introduction

The `RAQSAPI` package for the R programming environment allows a R
programming environment to connect to and retrieve data from the United
States Environmental Protection Agency’s (US EPA) Air Quality System
(AQS) Data Mart API v2 Air Quality System<sup>1</sup> interface
directly. This package enables the data user to omit legacy challenges
including coercing data from a JSON object to a usable R object,
retrieving multiple years of data, formatting API requests, retrieving
results, handling credentials, requesting multiple pollutant data and
rate limiting data requests. All the basic functionality of the API have
been implemented that are available from the AQS API Data Mart server.
The library connects to AQS Data Mart API via Secure Hypertext Transfer
Protocol (HTTPS) so there is no need to install external ODBC drivers,
configure ODBC connections or deal with the security vulnerabilities
associated with them. Most API functions have a parameter,
return_header, which by default is set to FALSE. If the user decides to
set return_header to TRUE, then that function will return a R
AQS_DATAMART_APIv2 S3 object which is a two item named list. The first
item, (\$Header) in the AQS_DATAMART_APIv2 object, is a
tibble<sup>2</sup> which contains the header information. The Header
contains status information regarding the request (success/fail), any
applicable error messages returned from the API, if any exist, the URL
used in the request, a date and time stamp noting when request was
received and other useful information. The second item of the
AQS_DATAMART_APIv2 object (\$Data) is a tibble which contains the actual
data being requested. For functions with the return_header option set to
FALSE (default) a simple tibble is returned with just the \$Data portion
of the request. After each call to the API a five second stall is
invoked to help prevent overloading the Data Mart API server and to
serve as a simple rate limit. [^1]

## How to Pronounce RAQSAPI

Initially, the name `RAQSAPI` started as an acronym. So Technically
RAQSAPI should be pronounced by spelling out the name of the project,
R-A-Q-S-A-P-I. As time went on I noticed that a lot of people not
familiar with AQS, R or air monitoring had trouble remembering the
entire acronym. Often times people not familar with the project would
pronounce it as “rækˈsæpi” ([IPA phonetic
pronunciation](https://en.wikipedia.org/wiki/International_Phonetic_Alphabet)
pronounced as “rack” + “sappy”). Instead of correcting people on how the
authors thought it should be pronounced, RAQSAPI has adopted both as
acceptable ways to pronounce the project’s name. “R-A-Q-S-A-P-I” or
\[rækˈsæpi (“rack” + “sappy”)\] as acceptable.

# About the timeliness of AQS Data

EPA’s AQS DataMart API, the service that RAQSAPI retrieves data from,
does not host real time (collected now/today) data. If real time data is
needed, please use the AirNow API and direct all questions toward real
time data there. RAQSAPI does not work with AirNow and cannot retrieve
real time data. For more details see section 7.1 of the About AQS Data
page<sup>3</sup>.

# Installing RAQSAPI

Either install the stable version from CRAN or install the latest
development version from GitHub.

## Option 1: Installing the stable version from CRAN (preferred method)

First install the `pak` packages if not already installed

``` r
install.packages("pak", dependencies = TRUE)
```

Then use the package `pak` to install the latest stable version of
RAQSAPI from CRAN

``` r
pak::pkg_install(pkgs="RAQSAPI", dependencies = TRUE)
```

## Option 2: Installing the development version of RAQSAPI (unstable)

> [!CAUTION]
>
> The development version of RAQSAPI contains code that has not yet been thoroughly tested and is more likely to contain bugs. It is recommended that the stable CRAN version be installed for production use.

To install the development version of `RAQSAPI`, first if not already
installed, install the `pak` package and its dependencies. Then run the
following in a R environment.

``` r
pak::pkg_install("USEPA/RAQSAPI")
```

# Using The RAQSAPI library

## Load RAQSAPI

after successfully installing the `RAQSAPI` package, load the `RAQSAPI`
library:

``` r
library(RAQSAPI)
```

## Sign up and setting up user credentials with the RAQSAPI library

If you have not already done so you will need to sign up with AQS Data
Mart using the aqs_sign_up function, [^2]. This function takes one
input, “email”, which is a R character object, that represents the email
address that you want to use as a user credential to the AQS Data Mart
service. After a successful call to aqs_sign_up an email message will be
sent to the email address provided with a new Data Mart key which will
be used as a credential key to access the Data Mart API. The aqs_sign_up
function can also be used to regenerate a new key for an existing user.
To generate a new key simply call the aqs_sign_up function with the
parameter “email” set to an existing account. A new key will be e-mailed
to the account given.

The credentials used to access the Data Mart API service are stored in a
R environment variable that needs to be set every time the `RAQSAPI`
library is attached or the key is changed. Without valid credentials,
the Data Mart server will reject any request sent to it. The key used
with Data Mart is a key and is not a password, so the RAQSAPI library
does not treat the key as a password; this means that the key is stored
in plain text and there are no attempts to encrypt Data Mart credentials
as would be done for a username and password combination. The key that
is supplied to use with Data Mart is not intended for authentication but
only account monitoring. Each time RAQSAPI is loaded and before using
any of its functions use the aqs_credentials [^3] function to enter in
the user credentials so that RAQSAPI can access the AQS Data Mart
server.

> [!NOTE]
>
> The credentials used to access AQS Data Mart API is not the same as the credentials used to access AQS. AQS users who do not have access to the AQS Data Mart will need to create new credentials.

## (suggested) Use the `keyring` package to manage credentials

It is highly suggested that users use a keyring manager to store and
retrieve their credentials while using RAQSAPI. One such credential
manager is provided by the `keyring` package [^4]. The `Keyring` package
uses the credential manager available for most popular operating systems
to store and manage user credentials. This will help avoid hard coding
credential information into R scripts.

To use the `keyring` package with `RAQSAPI` first install `keyring`:

``` r
install.packages("keyring")
```

Ensure that your system is supported by the `keyring` package before
proceeding.

``` r
keyring::has_keyring_support()
```

then set the keyring used to access AQS Data Mart (make sure to replace
the text in the angled brackets with your specific user information):

``` r
library("keyring")
keyring::key_set(service = "AQSDatamart", username = "<user email account>")
```

a popup window will appear for the user to input their keyring
information. Enter the AQS Data mart credential key associated with the
AQS user name provided, then hit enter. Now the AQS Data Mart user
credential is set using `keyring`.

To retrieve the keyring to use with `RAQSAPI` load the `keyring` package
and use the function key_get to return the user credential to RAQSAPI:

``` r
  library(RAQSAPI)
  library(keyring)
  datamartAPI_user <- "<user email account>"
  server <- "AQSDatamart"
```

then pass these variables to the aqs_credentials function when using
RAQSAPI:

``` r
aqs_credentials(username = datamartAPI_user, key = key_get(service = server, username = datamartAPI_user))
```

To change the keyring stored with the `keyring` package repeat the steps
above to call the keyring::key_set function again with the new
credential information.

To retrieve a list of all keyrings managed with the `keyring` package
use the function: \> keyring::key_list()

Refer to the[`keyring` package
documentation](https://cran.r-project.org/package=keyring/readme/README.html)
for an in depth explanation on using the `keyring` package.

## RAQSAPI usage demonstration

Here is a short usage demonstration of RAQSAPI: \[1\] FALSE \[1\]
“D:/R/RAQSAPI/vignettes/includes”
<img src="../../man/figures/RAQSAPI-demo.gif" alt="A short animated gif that demonstrates how to use RAQSAPI"  />

RAQSAPI functions are named according to the service and filter
variables that are available from the Data Mart API.[^5]

## Data Mart aggregate functions

These functions retrieve aggregated data from the Data Mart API and are
grouped by how each function aggregates the data. There are 7 different
families of related aggregate functions in which the AQS Data Mart API
groups data.

**These seven families are**:

- **\_by_site**
- **\_by_county**
- **\_by_state**
- **\_by\_\<latitude/longitude bounding box\>** (\_by_box)
- **\_by\_\<monitoring agency\>** (\_by_MA)
- **\_by\_\<Primary Quality Assurance Organization\>** (\_by_pqao)
- **\_by\_\<core based statistical area (as defined by the**\
  **US census Bureau)\>** (\_by_cbsa).

Within these families of aggregated data functions there are functions
that call on the 13 different aggregate services that the Data Mart API
provides. **Note that not all aggregations are available for each
service.**

**These fourteen services are**:

- **Monitors** (aqs_monitors_by\_\*)
- **Sample Data** (aqs_sampledata_by\_\*)
- **Daily Summary Data** (aqs_dailysummary_by\_\*)
- **Annual Summary Data** (aqs_annualsummary_by\_\*)
- **Quarterly Summary Data** (aqs_quarterlysummary_by\_\*)
- **Quality Assurance - Blanks Data** (aqs_qa_blanks_by\_\*)
- **Quality Assurance - Collocated Assessments**
  (aqs_qa_collocated_assessments_by\_\*)
- **Quality Assurance - Flow Rate Verifications**
  (aqs_qa_flowrateverification_by\_\*)
- **Quality Assurance - Flow Rate Audits** (aqs_qa_flowrateaudit_by\_\*)
- **Quality Assurance - One Point Quality Control Raw Data**
  (aqs_qa_one_point_qc_by\_\*)
- **Quality Assurance - PEP Audits** (aqs_qa_pep_audit_by\_\*)
- **Transaction Sample - AQS Submission data in transaction Format
  (RD)** (aqs_transactionsample_by\_\*)
- **Quality Assurance - Annual Performance Evaluations**\
  (aqs_qa_annualperformanceeval_by\_\*)
- **Quality Assurance - Annual Performance Evaluations in the AQS**\
  **Submission transaction format (RD)**
  (aqs_qa_annualperformanceevaltransaction_by\_\*)

> [!IMPORTANT]
>
> AQS Data Mart API restricts the maximum amount of monitoring data to one full year of data per API call. These functions are able to return multiple years of data by making repeated calls to the API. Each call to the Data Mart API will take time to complete. The more years of data being requested the longer RAQSAPI will take to return the results.

Aggregate functions are named AQS\_\<service\>\_\<aggregation\>() where
\<service\> is one of the 13 services listed above and \<aggregation\>
is either “\_by_site”, “\_by_county”, “\_by_state”, “\_by_box”,
“\_by_cbsa”, “\_by_ma”, or “\_by_pqao”.

### See the RAQSAPI vignette for more details

Use the [RAQSAPI pkgdown](https://usepa.github.io/RAQSAPI/) site hosted
by github pages to view alive render of [RAQSAPI
vignette](https://usepa.github.io/RAQSAPI/articles/RAQSAPIPurpose.html)

## pyaqsapi; a port of RAQSAPI to the python 3 programming environment

For users that feel more comfortable working within a python 3
environment, [pyaqsapi](https://github.com/USEPA/pyaqsapi)<sup>4</sup>,
a port of RAQSAPI to the python 3 language has been released. Both
projects aim to maintain feature parity with the other and there are no
inherent advantages to using either project over the other, except for
the ability of working within the programming language environment of
choice. The API of both packages are structured similarly, both packages
export the same data and use the same credentials and data source to
retrieve data.

# Acknowledgements

RAQSAPI was included in the Rblogger’s March 2021: “Top 40” [New CRAN
Packages](https://www.r-bloggers.com/2021/04/march-2021-top-40-new-cran-packages/).

The RAQSAPI package borrows upon functions and code provided by sources
not mentioned in the DESCRIPTION file. Here we attempt to acknowledge
those sources without them RAQSAPI would not be possible.

- README badges are provided by R package `badgecreator`<sup>5</sup>.
- The R package `usethis`<sup>6</sup> was used to generate GitHub
  actions for Continuous integration (CI).
- Code cleanup was assisted by the R package `lintr`<sup>7</sup>
- the function *pkg_install* are provided by the R package
  `pak`<sup>8</sup><sup>8</sup>\]
- .gitignore file borrowed examples from
  <https://github.com/github/gitignore/blob/master/R.gitignore>
- CITATION.cff file is generated by the R package `cffr`<sup>9</sup>
- R package `urlchecker`<sup>10</sup> was used to check urls in RAQSAPI
  documentation
- R package `goodpractice`<sup>11</sup> was used for static code
  checking
- R package `formatR`<sup>12</sup> was used to form code in this
  repository
- R package `testthat`<sup>13</sup> is used for unit testing
- unit tests are mocked using R package `vcr`<sup>14</sup>
- Additional code formatting was accomplished using Air
  formatter<sup>15</sup>
- codemeta.json file was generated using R package
  `codemetar`<sup>16</sup>
- animated GIF of demo was created using `Asciinema`<sup>17</sup>
- the github pages site is built using `pkgdown`<sup>18</sup>

The RAQSAPI project developers would like to thank the awesome work of
the rOpenSci non-profit community of practice for reviewing this
project’s code base, discover bugs, and suggest improvements. Especially
the editors that showed interest in starting the review process [Laura
DeCicco](https://github.com/ldecicco-USGS), and [Jeffrey W.
Hollister](https://github.com/jhollist) and also the reviewers Mark
Padgham, [Milan Malfait](https://github.com/milanmlft), [Rainer M.
Krug](https://github.com/rkrug) and [Mark
Padgham](https://github.com/mpadge).

Additionally the project maintainers would like to thank the following
people: Cynthia Sthal, Maria Morresi both at the US Environmental
Protection Agency and Hayley Brittingham at Neptune and Company for
their assistance with improving the package documentation. This is a
huge undertaking, documentation is often overlooked and not given proper
attention to. We thank you for your efforts.

# References

<div id="refs" class="references csl-bib-body" data-entry-spacing="0">

<div id="ref-AQSDataMartWelcome" class="csl-entry">

<span class="csl-left-margin">(1)
</span><span class="csl-right-inline">AQS Data Mart Welcome, 2018.
<https://aqs.epa.gov/aqsweb/documents/data_mart_welcome.html></span>

</div>

<div id="ref-package:tibble" class="csl-entry">

<span class="csl-left-margin">(2)
</span><span class="csl-right-inline">Müller, K.; Wickham, H. *Tibble:
Simple Data Frames*; 2025.
<https://doi.org/10.32614/CRAN.package.tibble></span>

</div>

<div id="ref-AboutAQSdata" class="csl-entry">

<span class="csl-left-margin">(3)
</span><span class="csl-right-inline">About AQS Data, 2019.
<https://aqs.epa.gov/aqsweb/documents/about_aqs_data.html></span>

</div>

<div id="ref-py3package:pyaqsapi" class="csl-entry">

<span class="csl-left-margin">(4)
</span><span class="csl-right-inline">Mccrowey, C. A Python 3 Package to
Retrieve Ambient Air Monitoring Data from the United States
Environmental Protection Agency’s (US EPA) Air Quality System (AQS) Data
Mart API V2 Interface, 2022. <https://github.com/USEPA/pyaqsapi></span>

</div>

<div id="ref-package:badgecreatr" class="csl-entry">

<span class="csl-left-margin">(5)
</span><span class="csl-right-inline">Hogervorst, R. M. *[Badgecreatr:
Create Badges for ’Travis’, ’Repostatus’ ’Codecov.io’ Etc in Github
Readme](https://CRAN.R-project.org/package=badgecreatr)*; 2019.</span>

</div>

<div id="ref-package:usethis" class="csl-entry">

<span class="csl-left-margin">(6)
</span><span class="csl-right-inline">Wickham, H.; Bryan, J.; Barrett,
M.; Teucher, A. *Usethis: Automate Package and Project Setup*; 2024.
<https://doi.org/10.32614/CRAN.package.usethis></span>

</div>

<div id="ref-package:lintr" class="csl-entry">

<span class="csl-left-margin">(7)
</span><span class="csl-right-inline">Hester, J.; Angly, F.; Hyde, R.;
Chirico, M.; Ren, K.; Rosenstock, A.; Patil, I. *Lintr: A ’Linter’ for r
Code*; 2025. <https://doi.org/10.32614/CRAN.package.lintr></span>

</div>

<div id="ref-package:pak" class="csl-entry">

<span class="csl-left-margin">(8)
</span><span class="csl-right-inline">Csardi, G.; Hester, J. *Pak:
Another Approach to Package Installation*; 2026.
<https://doi.org/10.32614/CRAN.package.pak></span>

</div>

<div id="ref-package:cffr" class="csl-entry">

<span class="csl-left-margin">(9)
</span><span class="csl-right-inline">Hernangómez, D.
<span class="nocase">cffr</span>: Generate Citation File Format Metadata
for R Packages. *Journal of Open Source Software* **2021**, *6* (67),
3900. <https://doi.org/10.21105/joss.03900></span>

</div>

<div id="ref-package:urlchecker" class="csl-entry">

<span class="csl-left-margin">(10)
</span><span class="csl-right-inline">R Core team; Hester, J.; Csárdi,
G. *Urlchecker: Run CRAN URL Checks from Older R Versions*; 2021.
<https://doi.org/10.32614/CRAN.package.urlchecker></span>

</div>

<div id="ref-package:goodpractice" class="csl-entry">

<span class="csl-left-margin">(11)
</span><span class="csl-right-inline"><span class="nocase">Padgham, M.;
Marks, K.; de Bortoli, D.; Csardi, G.; Frick, H.; Jones, O.; Alexander,
H.</span> *Goodpractice: Advice on R Package Building*; 2024.
<https://doi.org/10.32614/CRAN.package.goodpractice></span>

</div>

<div id="ref-package:formatR" class="csl-entry">

<span class="csl-left-margin">(12)
</span><span class="csl-right-inline">Xie, Y. *formatR: Format r Code
Automatically*; 2023.
<https://doi.org/10.32614/CRAN.package.formatR></span>

</div>

<div id="ref-package:testthat" class="csl-entry">

<span class="csl-left-margin">(13)
</span><span class="csl-right-inline">Wickham, H. [Testthat: Get Started
with Testing](https://journal.r-project.org/articles/RJ-2011-002/). *The
R Journal* **2011**, *3*, 5–10.</span>

</div>

<div id="ref-package:vcr" class="csl-entry">

<span class="csl-left-margin">(14)
</span><span class="csl-right-inline">Chamberlain, S.; Wolen, A.;
Salmon, M.; Possenriede, D.; Wickham, H. *Vcr: Record ’HTTP’ Calls to
Disk*; 2025. <https://doi.org/10.32614/CRAN.package.vcr></span>

</div>

<div id="ref-airformatter" class="csl-entry">

<span class="csl-left-margin">(15)
</span><span class="csl-right-inline">Posit development team. Air - and
r Formatter and Language Server, Written in Rust, 2026.
<https://github.com/posit-dev/air></span>

</div>

<div id="ref-package:codemetar" class="csl-entry">

<span class="csl-left-margin">(16)
</span><span class="csl-right-inline">Boettiger, C.; Salmon, M.
*Codemetar: Generate ’CodeMeta’ Metadata for r Packages*; 2026.
<https://doi.org/10.32614/CRAN.package.codemetar></span>

</div>

<div id="ref-asciinema" class="csl-entry">

<span class="csl-left-margin">(17)
</span><span class="csl-right-inline">Kulik, M. Asciinema: Terminal
Session Recorder, Streamer and Player, 2026.
<https://github.com/asciinema/asciinema></span>

</div>

<div id="ref-package:pkgdown" class="csl-entry">

<span class="csl-left-margin">(18)
</span><span class="csl-right-inline">Wickham, H.; Hesselberth, J.;
Salmon, M.; Roy, O.; Brüggemann, S. *Pkgdown: Make Static HTML
Documentation for a Package*; 2026.
<https://doi.org/10.32614/CRAN.package.pkgdown></span>

</div>

</div>

[^1]: RAQSAPI’s rate limit does not guarantee that the user will not go
    over the rate limit and does not guarantee that API calls do not
    overload the AQS Data Mart system, each user should monitor their
    requests independently.

[^2]: Use “?aqs_sign_up” after the RAQSAPI library has been loaded to
    see the full usage description of the aqs_sign_up function

[^3]: Use “?aqs_credentials” after the RAQSAPI library has been loaded
    to see the full usage description of the aqs_credentials function.

[^4]: [R `Keyring` package](https://cran.r-project.org/package=keyring)

[^5]: See (<https://aqs.epa.gov/aqsweb/documents/data_api.html>) for the
    full details of the Data Mart API
