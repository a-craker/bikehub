library(rvest)
library(purrr)
library(jsonlite)
library(snakecase)
library(tidyverse)


url <- "https://bikehub.co.za/classifieds/c/bikes?page=1"
html <- read_html(url)

# Find the listing elements
item_nodes <- html %>% 
  html_elements("marketplace-item-single-list")

raw_json_vector <- item_nodes %>% html_attr(":marketplace-item")

# BIKES LISTED ON PAGE
bike_data <- map_df(raw_json_vector, function(js) {
  js <- gsub("&quot;", '"', js)
  
  data <- possibly(fromJSON, otherwise = NULL)(js)
  if (is.null(data)) return(NULL)
  
  desc <- data$description %||% ""
  desc <- ifelse(
    grepl("<[^>]+>", desc),
    read_html(desc) %>% html_text2(),
    desc
  )
  
  tibble(
    id = data$id,
    title = data$title,
    price = as.numeric(data$price),
    condition = data$condition,
    province = data$location$province %||% NA,
    city = data$location$city %||% NA,
    view_url = data$urls$view_ad %||% NA,
    description = desc
  )
})


# -------------------------------------------------------------------------

bike_url <- "https://bikehub.co.za/classifieds/item/road-bikes/805888/specialized-sworks-roubaix-sram-red-axs  "

bike_html <- read_html(url)


fields_url <- paste0("https://api.bikehub.co.za/marketplace/items/", bike_id, "/fields")
fields_data <- fromJSON(fields_url)$data

bike_id <- str_extract(bike_url, "(?<=/)\\d+(?=/)")

bike_specs <- fields_data %>%
  select(title, value) %>%
  pivot_wider(names_from = title, values_from = value) %>%
  mutate(id = bike_id) %>% 
  rename_with(to_snake_case)
  


# ONE EXAMPLE  -------------------------------------------------------------------------

# [1] BIKES FROM PAGE 1

url <- "https://bikehub.co.za/classifieds/c/bikes?page=1"
html <- read_html(url)

item_nodes <- html %>% 
  html_elements("marketplace-item-single-list")

raw_json_vector <- item_nodes %>% html_attr(":marketplace-item")

bike_data <- map_df(raw_json_vector, function(js) {
  js <- gsub("&quot;", '"', js)
  
  data <- possibly(fromJSON, otherwise = NULL)(js)
  if (is.null(data)) return(NULL)
  
  desc <- data$description %||% ""
  desc <- ifelse(
    grepl("<[^>]+>", desc),
    read_html(desc) %>% html_text2(),
    desc
  )
  
  tibble(
    id = data$id,
    title = data$title,
    price = as.numeric(data$price),
    condition = data$condition,
    province = data$location$province %||% NA,
    city = data$location$city %||% NA,
    view_url = data$urls$view_ad %||% NA,
    description = desc
  )
})


# [2] INDIVIDUAL BIKE

bike_page <- bike_data[1, 7]
bike_id <- bike_data[1, 1]

bike_html <- read_html(url)

fields_url <- paste0("https://api.bikehub.co.za/marketplace/items/", bike_id, "/fields")
fields_data <- fromJSON(fields_url)$data


bike_specs <- fields_data %>%
  select(title, value) %>%
  pivot_wider(names_from = title, values_from = value) %>%
  mutate(id = bike_id) %>% 
  rename_with(to_snake_case)


bike_specs %>% 
  select()