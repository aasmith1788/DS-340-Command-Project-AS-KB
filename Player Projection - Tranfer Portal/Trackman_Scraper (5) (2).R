```{r}
library(RCurl)
library(DBI)
library(RSQLite)
library(lubridate)
library(xgboost)
library(tidyverse)
library(stringr)
library(arrow)
library(readxl)
library(tidymodels)
library(dplyr)
library(lightgbm)
library(bonsai)
library(RCurl)
library(kknn)
library(shiny)
library(progressr)
```

Must run this first 
```{r}
ftp_server <- "ftp.trackmanbaseball.com"
username <- Sys.getenv("TRACKMAN_FTP_USER", "YOUR_FTP_USERNAME")
password <- Sys.getenv("TRACKMAN_FTP_PASS", "YOUR_FTP_PASSWORD")
ftp_base_dir <- "/v3"
```


CombineCSV Function
```{r}
combine_csvs <- function(top_folder) {

  csv_files <- list.files(
    path = top_folder,
    pattern = "\\.csv$",
    full.names = TRUE,
    recursive = TRUE
  )

  combined <- purrr::map_df(csv_files, function(file) {
    df <- readr::read_csv(file, col_types = cols(.default = "c"))
    df$source_file <- basename(file)   
    df$source_path <- dirname(file)   
    df
  })

  return(combined)
}
```



Trackman PBP scraper. File paths need to be changed to reflect the computer. This scrapes files by day and stores them in a folder for each year, month and day, meaning that there will be a folder on your device for 2025, 4, and 1 for the date April 1st, 2025, and so on. It then uses the combine csv function defined above to create a dataframe of all the data.
```{r}
scrape_data <- function(dates = list()){
  
## -- CHANGE THIS TO INTENDED TARGET FILE PATH 
  local_base_dir <- "/Users/owenstonge/Desktop/test"
  
  pattern <- "\\d{8}-.+_unverified\\.csv$"
  
  yesterdays_data <- data.frame()
  for (date in dates){
    
    previous_day <-  as.Date(date) 
    year <- format(previous_day, "%Y")
    month <- format(previous_day, "%m")
    day <- format(previous_day, "%d")
    
    ftp_dir <- paste0(ftp_base_dir, "/", year, "/", month, "/", day, "/CSV")
    local_dir <- file.path(local_base_dir, year, as.numeric(month), as.numeric(day))
    
    if (!dir.exists(local_dir)) {
      dir.create(local_dir, recursive = TRUE)
    }
    
    ftp_url <- paste0("ftp://", username, ":", password, "@", ftp_server, ftp_dir, "/")
    
    file_list <- tryCatch({
      getURL(ftp_url, ftp.use.epsv = FALSE, dirlistonly = TRUE)
    }, error = function(e) {
      message("Error accessing FTP server: ", e$message)
      return(NULL)
    })
    
    if (!is.null(file_list)) {     
      file_list <- unlist(strsplit(file_list, "\n"))  
      
      pattern_verified <- "(\\d{8})-(.+)-\\d+\\.csv$"     
      pattern_unverified <- "(\\d{8})-(.+)-\\d+_unverified\\.csv$"  
      
      verified_files <- grep(pattern_verified, file_list, value = TRUE)  
      unverified_files <- grep(pattern_unverified, file_list, value = TRUE)  
      
      verified_stadiums <- unique(str_match(verified_files, pattern_verified)[, 2])  
      unverified_stadiums <- str_match(unverified_files, pattern_unverified)[, 2]  
      
      files_to_download <- c(    
        verified_files,    
        unverified_files[!unverified_stadiums %in% verified_stadiums]  
      )  
      
      for (file in files_to_download) { 
        dest_path <- file.path(local_dir, file)  
        
        if (!file.exists(dest_path)) {  
          file_url <- paste0(ftp_url, URLencode(file))  
          
          tryCatch({         
            download.file(file_url, dest_path, mode = "wb")  
            message("Downloaded: ", file)       
          }, error = function(e) {         
            message("Failed to download: ", file, " - Error: ", e$message)       
          })  
        } else {
          message("Skipping (already exists): ", file)
        }
      }   
    }
    
    
    trim_sig_figs <- function(number) {
      number <- as.numeric(number) 
      sprintf(paste0("%.", 0, "g"), number)  
    }  
    
    if (month < 10){month <- trim_sig_figs(month)} 
    if (day < 10){day <- trim_sig_figs(day)} 
    
    
## -- REPLACE FILE PATH WITH THE INTENDED LOCATION OF THE CSVs. 
  
    files <- list.files(paste0("/Users/owenstonge/Desktop/test/",
                               year, "/", month, "/", day), pattern = "\\.csv$", full.names = TRUE)
    
    for (file in files) {
      message("Reading: ", file)
      tryCatch({
        rows <- read_csv(file)
        
        if (!"PlayResult" %in% names(rows)) {
          warning("Skipping file missing 'PlayResult': ", file)
        } else {
          yesterdays_data <- bind_rows(yesterdays_data, rows)
        }
        
      }, error = function(e) {
        message("Skipping file due to error: ", file, " - ", e$message)
      })
    }
  }
  
    df <- yesterdays_data %>% distinct(GameID, PitchUID, .keep_all = TRUE)
  
    season <- year(dates[1])
  
    full_data <- combine_csvs(top_folder = paste0(local_base_dir, "/", season))
  
    
    full_data <- full_data %>% 
      distinct(Date, Pitcher, Batter, PitcherTeam, GameID, pfxx, pfxz, PAofInning, PitchofPA, .keep_all = TRUE)
    
    return(full_data)
}

```


```{r}
##REPLACE DATES WITH DESIRED DATES TO SCRAPE

trackman_pbp <- scrape_data(as.character(seq.Date(from = as.Date("2025-04-01"), 
                                  to = as.Date("2025-04-03"), 
                                  by = "day")))

```



Scrape Player Positioning Data -- This works the exact same as the other function. 
```{r}

scrape_data_pos <- function(dates = list()){
  
  pattern <- "\\d{8}-.+_unverified_playerpositioning_FHC\\.csv$"

## -- REPLACE WITH YOUR FILE PATH FOR FILE DESTINATIONS 
  local_base_dir <- "/Users/owenstonge/Desktop/CoastalCarolina/PositionalScrape"


  yesterdays_data <- data.frame()
  
  for (date in dates){
    
    previous_day <-  as.Date(date) 
    year <- format(previous_day, "%Y")
    month <- format(previous_day, "%m")
    day <- format(previous_day, "%d")
    
    ftp_dir <- paste0(ftp_base_dir, "/", year, "/", month, "/", day, "/CSV")
    local_dir <- file.path(local_base_dir, year, as.numeric(month), as.numeric(day))
    
    if (!dir.exists(local_dir)) {
      dir.create(local_dir, recursive = TRUE)
    }
    
    ftp_url <- paste0("ftp://", username, ":", password, "@", ftp_server, ftp_dir, "/")
    
    file_list <- tryCatch({
      getURL(ftp_url, ftp.use.epsv = FALSE, dirlistonly = TRUE)
    }, error = function(e) {
      message("Error accessing FTP server: ", e$message)
      return(NULL)
    })
    
    if (!is.null(file_list)) {     
      file_list <- unlist(strsplit(file_list, "\n"))  
      
      pattern_verified <- "(\\d{8})-(.+)-\\d+_playerpositioning_FHC\\.csv$"     
      pattern_unverified <- "(\\d{8})-(.+)-\\d+_unverified_playerpositioning_FHC\\.csv$"  
      
      verified_files <- grep(pattern_verified, file_list, value = TRUE)  
      unverified_files <- grep(pattern_unverified, file_list, value = TRUE)  
      
      verified_stadiums <- unique(str_match(verified_files, pattern_verified)[, 2])  
      unverified_stadiums <- str_match(unverified_files, pattern_unverified)[, 2]  
      
      files_to_download <- c(    
        verified_files,    
        unverified_files[!unverified_stadiums %in% verified_stadiums]  
      )  
      
      for (file in files_to_download) { 
        dest_path <- file.path(local_dir, file)  
        
        if (!file.exists(dest_path)) {  
          file_url <- paste0(ftp_url, URLencode(file))  
          
          tryCatch({         
            download.file(file_url, dest_path, mode = "wb")  
            message("Downloaded: ", file)       
          }, error = function(e) {         
            message("Failed to download: ", file, " - Error: ", e$message)       
          })  
        } else {
          message("Skipping (already exists): ", file)
        }
      }   
    }
    
    
    trim_sig_figs <- function(number) {
      number <- as.numeric(number) 
      sprintf(paste0("%.", 0, "g"), number)  
    }  
    
    if (month < 10){month <- trim_sig_figs(month)} 
    if (day < 10){day <- trim_sig_figs(day)} 
    
    files <- list.files(paste0(local_base_dir, "/",
                               year, "/", month, "/", day), pattern = "\\.csv$", full.names = TRUE)
    
    for (file in files) {
      message("Reading: ", file)
      tryCatch({
        rows <- read_csv(file)
        
        if (!"PlayResult" %in% names(rows)) {
          warning("Skipping file missing 'PlayResult': ", file)
        } else {
          yesterdays_data <- bind_rows(yesterdays_data, rows)
        }
        
      }, error = function(e) {
        message("Skipping file due to error: ", file, " - ", e$message)
      })
    }
  }

  season <- year(dates[1])
  
  full_data <- combine_csvs(top_folder = paste0(local_base_dir, "/", season))
  
  all_data_positional <- full_data %>% 
  mutate(across(c(ends_with("ReleaseX"), ends_with("ReleaseZ"), PitchNo), as.numeric),
         across(ends_with("Date"), as.Date)) %>% 
    distinct(PitchUID, .keep_all = TRUE)
  
  return(all_data_positional)
}
```



```{r}
##REPLACE DATES WITH DESIRED DATES TO SCRAPE

trackman_positional <- scrape_data_pos(as.character(seq.Date(from = as.Date("2024-02-01"), 
                                  to = as.Date("2024-07-01"), 
                                  by = "day")))


#write_parquet(data_2024, "college_pos_2024.parquet")
```






