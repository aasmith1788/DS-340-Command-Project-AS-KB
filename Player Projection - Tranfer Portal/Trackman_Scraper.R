library(RCurl)
library(DBI)
library(RSQLite)
library(lubridate)
library(tidyverse)
library(stringr)

# FTP credentials — set these in your environment or a local secrets file, never commit real values
ftp_server <- "ftp.trackmanbaseball.com"
username <- Sys.getenv("TRACKMAN_FTP_USER", "YOUR_FTP_USERNAME")
password <- Sys.getenv("TRACKMAN_FTP_PASS", "YOUR_FTP_PASSWORD")
ftp_base_dir <- "/v3"

# Combine CSVs function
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

# Scrape pitch-by-pitch data
scrape_data <- function(dates = list()){
  
  local_base_dir <- "C:/Users/aasmi/Costal Carolina/Trackman Data/PBP"
  
  if (!dir.exists(local_base_dir)) {
    dir.create(local_base_dir, recursive = TRUE)
  }
  
  for (date in dates){
    
    previous_day <- as.Date(date) 
    year <- format(previous_day, "%Y")
    month <- format(previous_day, "%m")
    day <- format(previous_day, "%d")
    
    ftp_dir <- paste0(ftp_base_dir, "/", year, "/", month, "/", day, "/CSV")
    local_dir <- file.path(local_base_dir, year, as.numeric(month), as.numeric(day))
    
    if (!dir.exists(local_dir)) {
      dir.create(local_dir, recursive = TRUE)
    }
    
    ftp_url <- paste0("ftp://", username, ":", URLencode(password, reserved = TRUE), "@", ftp_server, ftp_dir, "/")
    
    file_list <- tryCatch({
      getURL(ftp_url, ftp.use.epsv = FALSE, dirlistonly = TRUE)
    }, error = function(e) {
      return(NULL)
    })
    
    if (!is.null(file_list) && nchar(file_list) > 0) {
      file_list <- unlist(strsplit(file_list, "\r\n|\n|\r"))
      file_list <- file_list[file_list != ""]
      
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
            download.file(file_url, dest_path, mode = "wb", quiet = TRUE)  
            message("Downloaded: ", file)       
          }, error = function(e) {         
            message("Failed to download: ", file, " - Error: ", e$message)       
          })  
        }
      }   
    }
  }
  
  full_data <- combine_csvs(top_folder = local_base_dir)
  
  if (nrow(full_data) > 0) {
    full_data <- full_data %>% 
      distinct(Date, Pitcher, Batter, PitcherTeam, GameID, pfxx, pfxz, PAofInning, PitchofPA, .keep_all = TRUE)
  }
  
  return(full_data)
}

# Scrape positioning data
scrape_data_pos <- function(dates = list()){
  
  local_base_dir <- "C:/Users/aasmi/Costal Carolina/Trackman Data/Positioning"
  
  if (!dir.exists(local_base_dir)) {
    dir.create(local_base_dir, recursive = TRUE)
  }
  
  for (date in dates){
    
    previous_day <- as.Date(date) 
    year <- format(previous_day, "%Y")
    month <- format(previous_day, "%m")
    day <- format(previous_day, "%d")
    
    ftp_dir <- paste0(ftp_base_dir, "/", year, "/", month, "/", day, "/CSV")
    local_dir <- file.path(local_base_dir, year, as.numeric(month), as.numeric(day))
    
    if (!dir.exists(local_dir)) {
      dir.create(local_dir, recursive = TRUE)
    }
    
    ftp_url <- paste0("ftp://", username, ":", URLencode(password, reserved = TRUE), "@", ftp_server, ftp_dir, "/")
    
    file_list <- tryCatch({
      getURL(ftp_url, ftp.use.epsv = FALSE, dirlistonly = TRUE)
    }, error = function(e) {
      return(NULL)
    })
    
    if (!is.null(file_list) && nchar(file_list) > 0) {
      file_list <- unlist(strsplit(file_list, "\r\n|\n|\r"))
      file_list <- file_list[file_list != ""]
      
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
            download.file(file_url, dest_path, mode = "wb", quiet = TRUE)  
            message("Downloaded: ", file)       
          }, error = function(e) {         
            message("Failed to download: ", file, " - Error: ", e$message)       
          })  
        }
      }   
    }
  }
  
  full_data <- combine_csvs(top_folder = local_base_dir)
  
  if (nrow(full_data) > 0) {
    full_data <- full_data %>% 
      mutate(across(c(ends_with("ReleaseX"), ends_with("ReleaseZ"), PitchNo), as.numeric),
             across(ends_with("Date"), as.Date)) %>% 
      distinct(PitchUID, .keep_all = TRUE)
  }
  
  return(full_data)
}

# Get all data from 2021 to today
trackman_pbp <- scrape_data(as.character(seq.Date(
  from = as.Date("2025-01-01"), 
  to = Sys.Date(), 
  by = "day"
)))

trackman_positional <- scrape_data_pos(as.character(seq.Date(
  from = as.Date("2021-01-01"), 
  to = Sys.Date(), 
  by = "day"
)))


list.dirs("C:/Users/aasmi/Costal Carolina/Trackman Data/PBP", recursive = FALSE)

library(tidyverse)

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

trackman_pbp <- combine_csvs("C:/Users/aasmi/Costal Carolina/Trackman Data/PBP")
colnames(trackman_pbp)


library(DBI)
library(RSQLite)

con <- dbConnect(SQLite(), "C:/Users/aasmi/Costal Carolina/trackman.db")
dbWriteTable(con, "pitches", trackman_pbp, overwrite = TRUE)

# Add indexes for fast queries
dbExecute(con, "CREATE INDEX idx_pitcher ON pitches (Pitcher)")
dbExecute(con, "CREATE INDEX idx_batter ON pitches (Batter)")
dbExecute(con, "CREATE INDEX idx_date ON pitches (Date)")
dbExecute(con, "CREATE INDEX idx_pitcher_team ON pitches (PitcherTeam)")
dbExecute(con, "CREATE INDEX idx_batter_team ON pitches (BatterTeam)")
dbExecute(con, "CREATE INDEX idx_game ON pitches (GameID)")
dbExecute(con, "CREATE INDEX idx_pitch_uid ON pitches (PitchUID)")

dbDisconnect(con)