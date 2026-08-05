library(tidyverse)
library(jsonlite)
library(httr)

# Get source URLs from the Mediazona API

src <- "https://s3.zona.media/infographics/g200w/urls.json.gz?cachebuster=c6fd6ebb"

# Download URL file and save it to disk

GET(src, write_disk("raw_json/urls.json.gz", overwrite = TRUE))

# Unzip and read URL file

urls <- fromJSON(gzfile("raw_json/urls.json.gz")) |> 
    as_tibble() |>
    set_names("fio") |>
    mutate(
        url = paste0("https://200.zona.media/api/case/", fio)
    )

nrow(urls)

# Define a function to download a file from a URL and save it to disk

download_api_json <- function(url, fio_id, output_dir = "raw_json/json_cases") {
  
  # Ensure output directory exists
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
  }
  
  # Construct file path
  file_path <- file.path(output_dir, paste0(fio_id, ".json"))
  
  # Skip if file already exists
  if (file.exists(file_path)) {
    message("Skipping (already exists): ", file_path)
    return(invisible(TRUE))
  }
  
  # Safe GET request
  response <- tryCatch({
    GET(url)
  }, error = function(e) {
    message("Network error for: ", url)
    message("Error details: ", e$message)
    return(NULL)
  })
  
  # Check if the request was successful
  if (!is.null(response)) {
    if (status_code(response) == 200) {
      
      # Extract raw text and save it directly as a JSON file
      json_text <- content(response, as = "text", encoding = "UTF-8")
      writeLines(json_text, file_path)
      
      message("Success: ", file_path)
      
      # Pause for 1 second
      Sys.sleep(1)
      
    } else {
      message("Failed to fetch (HTTP ", status_code(response), "): ", url)
    }
  }
  
  return(invisible(TRUE))
}


# Create a test subset (first 5 rows)
test_data <- urls |> 
  slice_head(n = 5)

# Loop through the test subset
walk2(
  .x = test_data$url, 
  .y = test_data$fio, 
  .f = ~download_api_json(url = .x, fio_id = .y)
)


# After confirming the test subset works, you can run the full dataset
# Uncomment the following lines to run the full download, but be cautious of 
# the number of requests and pressure on the host server. Currently, the loop adds a 
# graceful 1-second delay between requests. It took about ~ 60 hours to
# download ~ 218K cases, so consider running this in batches or with a delay between requests.

# walk2(
#   .x = urls$url,
#   .y = urls$fio,
#   .f = ~download_api_json(url = .x, fio_id = .y)
# )
