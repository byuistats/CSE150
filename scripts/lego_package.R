pacman::p_load(tidyverse, downloader, fs, glue, magick, trelliscopejs)
pacman::p_load_gh("byuidss/DataPushR")

# https://www.kaggle.com/rtatman/lego-database has the lego-database.zip
# https://rebrickable.com/downloads/ has each csv from the database.
# 

# other ideas
# https://www.kaggle.com/joosthazelzet/lego-brick-images
# https://www.littlemissdata.com/blog/rlego

lego_paths <- fs::dir_ls(path = "../../../Downloads/lego-database/", regexp = ".csv")
lego_paths[c(1,5,6)]
# ../../../Downloads/lego-database/colors.csv          
# ../../../Downloads/lego-database/part_categories.csv 
#../../../Downloads/lego-database/parts.csv 
# lego_paths %>% map(~read_csv(file = .x))

lego_color <- read_csv(lego_paths[1])
lego_cat <- read_csv(lego_paths[5])
lego_part <- read_csv(lego_paths[6])

lego_list <- list(dat_color = lego_color, dat_category = lego_cat, dat_parts = lego_part)

## Build package

package_name_text <- "data4legos"
base_folder <- glue("../../byuidatascience/")

github_info <- dpr_create_github(package_name_text, post_text = "/orgs/byuidatascience/repos")
# dpr_delete_github("byuidatascience", package_name_text)


package_path <- dpr_create_package(list_data = lego_list, 
                                   package_name = package_name_text, 
                                   export_folder = base_folder, 
                                   git_remote = github_info$clone_url)

#usethis::proj_set(package_path)


#### download all the lego brick images, unzip the download file, and put the images in in the package folder data-raw

#https://cdn.rebrickable.com/media/downloads/ldraw/parts_148.zip
#https://cdn.rebrickable.com/media/downloads/ldraw/parts_0.zip
#https://cdn.rebrickable.com/media/downloads/ldraw/parts_1007.zip


image_placement <- function(pnumber){
  
  lego_pictures_download_path <- fs::path(base_folder, package_name_text, "data-raw")
  pictures_url <- "https://cdn.rebrickable.com/media/downloads/ldraw/"
  url_zip_name <-  glue("parts_", pnumber, ".zip")
  df <- tempfile()
  download(glue(pictures_url, url_zip_name), df)
  unzip(df, exdir = glue(lego_pictures_download_path,"/", str_remove(url_zip_name, ".zip")))
  fs::file_delete(df)
}
image_placement_safe <- purrr::safely(image_placement)
# image_placement(0)
# lego_color$id[-c(1,135)] %>% map(~image_placement_safe(.x))

# dpr_push("../../byuidatascience/data4legos  "
         