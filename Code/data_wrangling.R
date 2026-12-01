# trade data
BACI_2022 <- read.csv(file = here("Data/BACI/BACI_HS92_Y2022_V202401b.csv"))

# t: year
# i: exporter
# j: importer
# k: product
# v: value
# q: quantity

# product code data
p_code <- read.csv(file = here("Data/BACI/product_codes_HS92_V202401b.csv"))

# country code data
c_code <- read.csv(file = here("Data/BACI/country_codes_V202401b.csv"))

# data wrangling ####
# remove year as it does not change; remove info about importer (j), since only expo
# rt value matters in the analysis (value over quantity because too many NAs in quantity)
library(dplyr)
library(data.table)
BACI_2022 <- BACI_2022 %>%
  select(!t)
BACI_2022 <- BACI_2022 %>%
  select(!j)
BACI_2022 <- BACI_2022 %>%
  select(!q)

# explore data
length(unique(BACI_2022$k)) # 4648 product

length(unique(BACI_2022$i)) # 226 countries

#restrict to e 4-digit classifications (like the literature does), add 0 before 
#the 5 digits codes (0 had been cut by R because of type integer)
BACI_2022$k <- (sprintf("%06d", BACI_2022$k))
BACI_2022$k

d4BACI_2022 <- BACI_2022 %>%
  mutate(k4 = substr(k, 1, 4)) %>%  
  group_by(i, k4) %>%             
  summarise(v4 = sum(v), .groups = "drop") %>%
  ungroup()

length(unique(d4BACI_2022$k4))


# do the same for the product dataset to abtain product names at 4 digit hs92

library(stringr)
p_code_4_digits_description <- p_code %>%
  mutate(code4digits = substr(code, 1, 4)) %>%  
  group_by(code4digits) %>%
  summarise(
    common_description = paste(
      Reduce(intersect, str_split(description, "\\s+")),
      collapse = " "
    ),
    .groups = "drop"
  )

length(unique(p_code_4_digits_description$code4digits)) #not all 4 digits hs92 products are traded

#consider only traded products
traded_4_descr <- p_code_4_digits_description%>%
  filter(code4digits %in% d4BACI_2022$k4) #not perfect but works
# save
write.csv(traded_4_descr, file = here("Data/BACI/Description 4-digits traded products.csv"))

#merge to obtain country names
d4BACI_2022 <- as.data.table(d4BACI_2022)
c_code <- as.data.table(c_code)
names(c_code)[names(c_code) == "country_code"] <- "i"
d4BACI_2022[, i_name := c_code[.SD, on = "i", x.country_name]]

d4BACI_2022 <- d4BACI_2022 %>%
  select(!i) %>%
  select(i=i_name, k4, v4)

# save
write.csv(d4BACI_2022, file = here("Data/BACI/4-digit HS92 BACI.csv"))

library(ggplot2)
library(ggpubr)

