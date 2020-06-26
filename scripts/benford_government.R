# Benfords Government Data
library(tidyverse)
library(googlesheets4)

government_data <- read_csv("https://github.com/byuidatascience/data4benfords/raw/master/data-raw/government_data/government_data.csv") %>%
  mutate(number = parse_number(as.character(amount)) %>% abs() ) %>%
  separate(number, into = c("junk", "last"), sep = -1, remove = FALSE) %>%
  separate(number, into = "first", sep = 1, remove = FALSE) %>%
  select(-junk)


government_merchant_benford <- count(government_data, merch_other50, first)

government_state_benford <- government_data %>%
  filter(str_count(merchstate) == 2) %>%
  count(merchstate, first)

government_cardnum_benford <- government_data %>%
  group_by(cardnum) %>%
  mutate(n = n()) %>%
  ungroup() %>%
  filter(n > 200) %>%
  count(cardnum, first)

government_amazon_benford <- government_merchant_benford %>% 
  filter(str_detect(merch_other50, 
                    "AMAZON.COM  \\*SUPERSTOR|AMAZON.COM  \\*SUPERSTRE|ACI\\*AMAZON.COM INC"))

## Push data to Google Sheets
gs4_auth(email = "hathawayj@byui.edu")
sheet_detail <- gs4_create("benford_government_detail")


write_sheet(government_merchant_benford, sheet_detail, "All Merchants")
write_sheet(government_amazon_benford, sheet_detail, "Amazon")
write_sheet(government_cardnum_benford, sheet_detail, "Cardnumbers")
write_sheet(government_state_benford, sheet_detail, "State")
sheet_delete(sheet_detail, "Sheet1")

#### Some Plots

government_amazon_benford %>%
  ggplot(aes(x = first, y = n, fill = merch_other50)) +
  geom_col(position = "dodge")

government_state_benford %>%
  filter(merchstate %in% c("AK", "TN", "VA", "CA", "IL", "MD", "GA" )) %>%
  ggplot(aes(x = first, y = n, fill = merchstate)) +
  geom_col() +
  facet_wrap(~merchstate, scales = "free_y", ncol = 3)



government_merchant_benford %>%
  filter(merch_other50 == "FEDEX SHP 0 AB#") %>%
ggplot(aes(x = first, y = n, fill = merch_other50)) +
  geom_col(position = "dodge")

government_merchant_benford %>%
  filter(merch_other50 %in% c("OFFICE DEPOT","STAPLES")) %>%
  ggplot(aes(x = first, y = n, fill = merch_other50)) +
  geom_col(position = "dodge")

government_merchant_benford %>%
  filter(merch_other50 == "CDW*GOVERNMENT INC") %>%
  ggplot(aes(x = first, y = n, fill = merch_other50)) +
  geom_col(position = "dodge")

government_merchant_benford %>%
  filter(merch_other50 == "DELL MARKETING L.P.") %>%
  ggplot(aes(x = first, y = n, fill = merch_other50)) +
  geom_col(position = "dodge")

government_data %>%
  filter(merch_other50 == "FEDEX SHP 0 AB#") %>%
  ggplot(aes(x = amount)) +
  geom_histogram(binwidth = 15) +
  coord_cartesian(xlim = c(300, 400))



 

