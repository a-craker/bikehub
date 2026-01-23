library(rvest)
library(purrr)
library(furrr)
library(jsonlite)
library(snakecase)
library(tidyverse)


# [01] SCRAPE PAGES FUNCTION  ---------------------------------------------


scrape_page <- function(page_num) {
  url <- paste0("https://bikehub.co.za/classifieds/c/bikes?page=", page_num)

  html <- tryCatch(read_html(url), error = function(e) return(NULL))
  if (is.null(html)) return(NULL)
  
  item_nodes <- html %>% 
    html_elements("marketplace-item-single-list")
  
  json <- item_nodes %>% 
    html_attr(":marketplace-item")
  
  page_data <- map_df(json, function(js) {
    js <- gsub("&quot;", '"', js)
    
    data <- possibly(fromJSON, otherwise = NULL)(js)
    if (is.null(data)) return(NULL)
    
    desc <- data$description %||% ""
    desc <- if (grepl("<[^>]+>", desc)) {
      read_html(desc) %>% html_text2()
    } else {
      desc
    }
    
    tibble(
      id = data$id,
      title = data$title,
      price = as.numeric(data$price),
      condition = data$condition,
      province = data$location$province %||% NA,
      city = data$location$city %||% NA,
      url = data$urls$view_ad %||% NA,
      description = desc
    )
  })

  return(page_data)
}


# [02] DATA FROM PAGES -------------------------------------------------------------------------


url <- "https://bikehub.co.za/classifieds/c/bikes?page=1"
html <- read_html(url)

pagination <- html %>% 
  html_element("p.text-sm.mr-3.text-center.md\\:text-left") %>% 
  html_text() 

total_pages <- as.numeric(gsub(".*of ", "", pagination))

all_bikes <- list()

for (i in 1:total_pages) {
  message(paste("Scraping page", i, "of", total_pages))
  
  page_results <- scrape_page(i)
  
  if (!is.null(page_results)) {
    all_bikes[[i]] <- page_results
  }
  
  Sys.sleep(runif(1, 1, 2))
}

bike_list <- bind_rows(all_bikes) %>% 
  distinct

# current_page <- 1
# scraping <- TRUE
# 
# while (scraping) {
#   message(paste("Sraping page:", current_page))
#   
#   page_results <- scrape_page(current_page)
#   
#   if (is.null(page_results) || nrow(page_results) == 0) {
#     message("No more items found")
#     scraping <- FALSE
#   } else {
#     all_bikes[[current_page]] <- page_results
#     current_page <- current_page + 1
#     
#     Sys.sleep(runif(1, 1, 2))
#   }
#   
# }


# [03] SCRAPE BIKE LISTING -------------------------------------------------------------------------

bike_ids <- bike_list$id

get_specs <- function(bike_id) {
  message("Scraping bike_id: ", bike_id)
  
  fields_url <- paste0(
    "https://api.bikehub.co.za/marketplace/items/",
    bike_id,
    "/fields"
  )
  
  fields_data <- tryCatch(
    {
      fromJSON(fields_url)$data
    },
    error = function(e) {
      return(NULL)
    }
  )
  
  if (is.null(fields_data) || !is.data.frame(fields_data)) {
    return(tibble(id = bike_id))
  }
  
  fields_data %>%
    select(title, value) %>%
    pivot_wider(names_from = title, values_from = value) %>%
    mutate(id = bike_id) %>%
    rename_with(to_snake_case)
}

plan(multisession, workers = 2)

bike_specs <- future_map_dfr(bike_ids, get_specs)


# [04] FINAL DATAFRAME BIKE LISTINGS --------------------------------------


