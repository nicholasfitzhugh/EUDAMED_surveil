# Test of working with APIs in R. 

# Loading required packages
library(httr2)
library(jsonlite)
library(dplyr)
library(purrr)
library(tidyr)


# EUDAMED base url
eudamed_class_III <- "https://api.datalake.sante.service.ec.europa.eu/eudamed/udi?RISK_CLASS_ID=-10.0&format=json&api-version=v1.0"

# Define request
req <- request(eudamed_class_III)

req_data <- req %>% req_perform() %>%
  resp_body_json()

out <- bind_rows(req_data$value)
