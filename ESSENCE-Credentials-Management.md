## Overview

The RHINO program strongly recommends using the credentials management option offered by the `Rnssp` package. The `Rnssp` method is much more secure than `keyring`, primarily because it is a completely encrypted object that can never be used to reveal your credentials in plain text. Additionally, there are very useful functions in the `Rnssp` package that you can use to pull APIs efficiently, but that require your credentials to be saved using their method.

Managing multiple sets of credentials brings inherent risks of mistakes in mismatching credentials with APIs. Here we will present a few options for managing your credentials for both NSSP ESSENCE and WA ESSENCE, including where credentials mismatch errors are likely to occur. You can use whatever setup works best for you, but encourage you to discuss and decide within your teams and organizations for a more efficient code sharing environment.

```{r eval=FALSE}
library(dplyr)  
library(stringr)  
library(tidyr)  
library(lubridate)  
library(Rnssp) 
library(klippy)
klippy::klippy()
```

## Creating and Saving Your Credentials

### NSSP ESSENCE

NSSP ESSENCE users should follow the instructions for saving the NSSP Credentials as found in [this Rnssp package article](https://cdcgov.github.io/Rnssp/articles/Rnssp_intro.html#creating-an-nssp-user-profile). Users have two options for naming the NSSP credentials object. The article linked above uses the object name `myProfile` and saves it as `myProfile.rda`:

```{r option-create-save-myProfile, eval=FALSE}
myProfile <- Rnssp::create_profile()   
save(myProfile, file = "~/myProfile.rda")
```

Users are welcome to continue on. However, this means that in the API call functions for the `Rnssp` package, unless you specify another set of credentials, it will default to this `myProfile` object, which will only work for NSSP ESSENCE APIs.

Alternatively, you could use an instance-specific name, such as `myProfileNSSP`. The following code can be copy/pasted from here or you can use the "save_nssp_essence_credentials.R" script in RHINO CoP SharePoint \> RHINO Resource Library \> R Resources:

```{r option-create-save-myProfileNSSP, eval=FALSE, collapse=TRUE}
myProfileNSSP <- Rnssp::create_profile()   
save(myProfileNSSP, file = "~/myProfileNSSP.rda")
```

Using this method, unless you specify a set of credentials, the `Rnssp` API calls will error out. While this may seem counterintuitive, it forces you as the user to make sure you are matching your credentials to the appropriate API. In the [Recommended Application](#recommended) section, we will present a solution to automate the credentials selection process so it is one less thing for you to remember.

### WA ESSENCE

Our partners at Inductive Health (IH) modified the functions used to create the NSSP ESSENCE credentials object so that it will work for the IH-managed instances of ESSENCE, including WA ESSENCE. This allows users to leverage the secure credentials management method from the `Rnssp` and ensures that the `Rnssp` API call functions can be used with your WA ESSENCE credentials. We will make this function available in the `credentials.R` script as well as below for you to use. This code is also available in the ""save_wa_essence_credentials.R" script in RHINO CoP SharePoint \> RHINO Resource Library \> R Resources.

**Note that one of the critical differences with the WA ESSENCE API credentials is that the password does not change unless you manually reset it, so you will rarely need to reset them.**

```{r functions-to-create-wa-credentials, eval=FALSE}

# Load library 
library(Rnssp)  
# Alter credential creation to store and use API key 
IHCredentials <- R6::R6Class(
  "NSSPCredentials",
  private = list(
    ..username = NSSPContainer$new(NULL),
    ..password = NSSPContainer$new(NULL),
    ..apikey = NSSPContainer$new(NULL),
    ..__ = NSSPContainer$new(stringi::stri_rand_strings(1, 1024, pattern = "[A-Za-z0-9*-+=/_$@.?!%|;:#~<>()[]\`\']"))
  ),
  public = list(
    initialize = function(username = NULL, password = NULL, apikey = NULL) {
      if (!missing(username)) {
        private$..username <- NSSPContainer$new(safer::encrypt_string(username, key = private$..__$value, ascii = FALSE))
      }
      if (!missing(password)) {
        private$..password <- NSSPContainer$new(safer::encrypt_string(password, key = private$..__$value, ascii = FALSE))
      }
      if (!missing(apikey)) {
        private$..apikey <- NSSPContainer$new(safer::encrypt_string(apikey, key = private$..__$value, ascii = FALSE))
      }
    },
    
    get_api_response = function(url) {
      if (is.null(private$..password$value)) {
        assertions::assert_string(url)
        res <- httr::GET(url)
      } else {
        assertions::assert_string(url)
        res <- url %>%
          httr::GET(., httr::authenticate(
            private$..username$value %>% safer::decrypt_string(., private$..__$value),
            private$..password$value %>% safer::decrypt_string(., private$..__$value)),
            httr::add_headers('api-key' = private$..apikey$value %>% safer::decrypt_string(., private$..__$value))
          )
      }
      res$request$options$userpwd <- ""
      cli::cli_alert_info(httr::http_status(res$status_code)$message)
      return(res)
    },
    
    get_api_data = function(url, fromCSV = FALSE, ...) {
      assertions::assert_string(url)
      apir <- self$get_api_response(url)
      if(apir$status_code == 200){
        if(any("data.frame" %in% class(httr::content(apir)))){
          return(httr::content(apir))
        }
        apir %>% {
          if (fromCSV) {
            httr::content(., by = "text/csv") %>% readr::read_csv(...)
          } else {
            httr::content(., as = "text") %>% jsonlite::fromJSON()
          }
        }
      }
    },
    
    get_api_graph = function(url, file_ext = ".png") {
      assertions::assert_string(url)
      graph <- tempfile(fileext = file_ext)
      apir <- url %>%
        httr::GET(., httr::authenticate(
          private$..username$value %>% safer::decrypt_string(., private$..__$value),
          private$..password$value %>% safer::decrypt_string(., private$..__$value)),
          httr::add_headers('api-key' = private$..apikey$value %>% safer::decrypt_string(., private$..__$value)), 
          httr::write_disk(graph, overwrite = TRUE))
      apir$request$options$userpwd <- ""
      cli::cli_alert_info(httr::http_status(apir$status_code)$message)
      list("api_response" = apir, "graph" = graph)
    }
  )
)
```

Once you have run the function above so that it is available in your environment, run the code below to save you WA ESSENCE credentials. This code is also available in the ""save_wa_essence_credentials.R" script in RHINO CoP SharePoint \> RHINO Resource Library \> R Resources.

**Note that you will need to reference the email you received with your password and API key to complete this step.**

```{r create-save-wa-credentials, eval=FALSE}
myProfileWA <- IHCredentials$new(username = askme("Enter your ESSENCE username: "),
                                 password = askme("Enter your API Password"), 
                                 apikey = askme("Enter your ESSENCE API key: "))
save(myProfileWA, file = "~/myProfileWA.rda")
```

## Loading and Using Your Credentials

The `Rnssp` package API call function include a `profile` argument that defaults to `myProfile`. This can be leveraged in a few different ways, depending on what makes the most sense for your use case.

The remaining challenge is making sure that the API URL and the credentials match so the call will run. While users can always manually set the `profile` argument, we created the `set_myProfile()` function that will automatically assign the correctly corresponding credential to the API URL you give.

### Automatically Set Credentials

In cases where you are using APIs from both NSSP and WA ESSENCE, or if you just don't want to think about which set of credentials to use, we wrote a function called `set_myProfile` that uses the API you are using to detect what instance of ESSENCE the API is for, and then assigns the appropriate credentials to the `myProfile` object. This code is also available in the ""set_myProfile.R" script in RHINO CoP SharePoint \> RHINO Resource Library \> R Resources.

```{r eval=FALSE}
set_myProfile <- function(api_url = url) {
  
  instance <- stringr::str_extract(api_url,"((?<=.com/)|(?<=.org/)).+(?=/api/)")
  myProfile <- switch (instance,
                       "ih_essence" = myProfileWA,
                       "nssp_essence" = myProfileNSSP
  )

  assign(x = "myProfile", value = myProfile, envir = .GlobalEnv)
  
}
```

Here is how that might look, first by calling the `set_myProfile` function within the `profile` argument of the `get_essence_data` function:

```{r eval=FALSE}
url_nssp <- "https://essence2.syndromicsurveillance.org/nssp_essence/api/tableBuilder?datasource=va_hosp&startDate=28Sep2025&medicalGroupingSystem=essencesyndromes&userId=5099&endDate=10Jan2026&percentParam=ccddCategory&hospFacilityType=emergency%20care&aqtTarget=TableBuilder&ccddCategory=cdc%20broad%20acute%20respiratory%20dd%20v1&ccddCategory=cdc%20covid-specific%20dd%20v1&ccddCategory=cdc%20influenza%20dd%20v1&ccddCategory=cdc%20respiratory%20syncytial%20virus%20dd%20v1&geographySystem=hospitalregion&detector=nodetectordetector&timeResolution=weekly&hasBeenE=1&rowFields=timeResolution&columnField=ccddCategory"   
df_nssp <- Rnssp::get_essence_data(url_nssp, profile = set_myProfile(url_nssp)) 
```

Alternatively you can use the `set_myProfile` function outside of the API call:

```{r eval=FALSE}
url_wa <- "https://waessence.inductivehealth.com/ih_essence/api/tableBuilder?datasource=va_hosp&startDate=28Sep2025&medicalGroupingSystem=essencesyndromes&userId=5099&endDate=10Jan2026&percentParam=ccddCategory&hospFacilityType=emergency%20care&aqtTarget=TableBuilder&ccddCategory=cdc%20broad%20acute%20respiratory%20dd%20v1&ccddCategory=cdc%20covid-specific%20dd%20v1&ccddCategory=cdc%20influenza%20dd%20v1&ccddCategory=cdc%20respiratory%20syncytial%20virus%20dd%20v1&geographySystem=hospital&detector=nodetectordetector&timeResolution=weekly&hasBeenE=1&rowFields=timeResolution&columnField=ccddCategory"   
set_myProfile(url_wa)
df_wa <- Rnssp::get_essence_data(url_wa) 
```

Benefits to this approach:

-   Reduces copy/paste errors

-   Reduces URL/credentials mismatch errors

-   Leverages `Rnssp` package functions without interfering with the back-end code

-   Increased usability with templates - only the URL itself needs to change, and even that can be parameterized

Drawbacks to this approach:

-   `set_myProfile` defaults to `url` unless you specify another URL object name, so be careful that you are not accidentally defaulting to a mismatched URL. This may mean specifying the URL object name every time.

-   You will need to remember to call `set_myProfile`

### Manually Set Credentials

If you know you are only using APIs from one instance of ESSENCE (either WA or NSSP, but not both), you can always manually set `myProfile` to match the instance you are using. We would still recommend creating and saving your two sets of credentials as `myProfileNSSP` and `myProfileWA` to keep them distinct from one another and reduce mismatching errors.

#### You can do this at the beginning of the script:

```{r eval=FALSE}
# if using WA ESSENCE only:
myProfile <- myProfileWA

# if using NSSP ESSENCE only:
myProfile <- myProfileNSSP
```

Benefits to this approach:

-   Sets your credentials to the default `profile` argument in the `get_essence_data` function

-   Keeps your NSSP and WA ESSENCE credentials distinct

Drawbacks to this approach:

-   You will have to remember to set `myProfile` so that `get_essence_data` can find your credentials

#### Or you can do it in the function call:

```{r eval=FALSE}
df_nssp <- Rnssp::get_essence_data(url_nssp, profile = myProfileNSSP)
```

Benefits to this approach:

-   Good for wanting to double check your work

Drawbacks to this approach:

-   Easier to accidentally mismatch your credentials or forget to call them

## Troubleshooting

If you see the `Client error: (401) Unathorized` code, there is either a mismatch or your credentials were not updated/saved correctly. First, double check that your API URL matches the credentials you are trying to use. If they match but you are still getting the error, follow these steps:

### For NSSP ESSENCE

Usually API call errors happen when you recently reset your NSSP ESSENCE password and either forgot to update your NSSP API credentials or made a typo. Try the following:

1.  Re-save your NSSP credentials using the "save_nssp_essence_credentials.R" script (currently available on the RHINO CoP SharePoint site)
2.  Check that you entered your NSSP ESSENCE username correctly
3.  Check that the password you are using works to log in to NSSP ESSENCE
4.  If all previous steps don't work, reset your password using the "Forgot Password? Reset" link at [amc.syndromicsurveillance.org](amc.syndromicsurveillance.org)
5.  Repeat from step 1 (if this still doesn't work, please contact the RHINO team for assistance)

### For WA ESSENCE

The biggest differences between the WA ESSENCE API credentials and the NSSP credentials are that the WA ESSENCE credentials include an API key and that the WA ESSENCE credentials do not need to be updated once they are set unless you determine they need to be updated. If you are encountering issues, first double check that your credentials were saved correctly. If you are still having issues, you can change your API password and update your `myProfileWA` with the new credentials. To do this:

1.  Login to WA ESSENCE
2.  In the upper right hand corner, click "Edit Profile"
3.  Click the blue "Change API Password" hyperlink
4.  Enter your old password
5.  You can enter your own password that meets the stated password requirements, or use the "Generate Password" option, which will also fill in the "Confirm Password" box
6.  You should receive an email in about 5 minutes from outbound\@inductivehealth.com with your updated password and new API key
7.  Re-run the `IHCredentials$new` function (above) to set and save your updated credentials

If you run into any issues, please reach out to [RHINO\@doh.wa.gov](RHINO@doh.wa.gov) and a member of the RHINO team will assist you.