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



# New AI derived code


library(httr2)

# Create directory
dir.create(
  "EUDAMED/data/raw",
  recursive = TRUE,
  showWarnings = FALSE
)

# Filename based on extraction date
file_date <- format(Sys.Date(), "%Y%m%d")

download_file <- paste0(
  "EUDAMED/data/raw/eudamed_udi_",
  file_date,
  ".gz"
)

# Download database directly to disk
req <- request(bulk_url) |>
  req_headers(
    `Accept-Encoding` = "identity"
  ) |>
  req_timeout(3600)

response <- req_perform(
  req,
  path = download_file
)

# Check download
resp_status(response)
file.info(download_file)$size / 1024^3 # GB

library(jsonlite)

# Storage for summaries
profiles <- list()
class3_examples <- list()

chunk_counter <- 0L
example_counter <- 0L

# Open compressed JSON Lines file
con <- gzfile(
  download_file,
  open = "rt",
  encoding = "UTF-8"
)

# Read the entire file in batches of 50,000 records
stream_in(
  con,
  pagesize = 50000,
  verbose = TRUE,
  
  handler = function(x) {
    
    chunk_counter <<- chunk_counter + 1L
    
    # Count combinations of classification variables
    profiles[[chunk_counter]] <<- x |>
      count(
        RISK_CLASS_ID,
        APPLICABLE_LEGISLATION_ID,
        DEVICE_CRITERION,
        NEW_DEVICE,
        name = "n"
      )
    
    # Collect up to 20 examples of our target devices
    if (example_counter < 20) {
      
      examples <- x |>
        filter(
          as.character(RISK_CLASS_ID) == "-10",
          as.character(APPLICABLE_LEGISLATION_ID) == "-197",
          DEVICE_CRITERION == "STANDARD"
        ) |>
        select(
          BASIC_UDI,
          PRIMARY_DI,
          VERSION_NUMBER,
          LATEST_VERSION,
          NEW_DEVICE,
          DEVICE_NAME,
          TRADE_NAME,
          MF_NAME,
          MF_SRN
        )
      
      n_take <- min(
        20 - example_counter,
        nrow(examples)
      )
      
      if (n_take > 0) {
        
        class3_examples[[length(class3_examples) + 1L]] <<-
          slice_head(examples, n = n_take)
        
        example_counter <<- example_counter + n_take
      }
    }
  }
)

close(con)

# Combine the classification summaries
class3_profile <- bind_rows(profiles) |>
  group_by(
    RISK_CLASS_ID,
    APPLICABLE_LEGISLATION_ID,
    DEVICE_CRITERION,
    NEW_DEVICE
  ) |>
  summarise(
    n = sum(n),
    .groups = "drop"
  ) |>
  arrange(desc(n))

# Display classification frequencies
print(class3_profile, n = 50)

# Inspect target Class III devices
class3_examples_df <- bind_rows(class3_examples)

print(class3_examples_df)




