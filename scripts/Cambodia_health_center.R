if (!require("pacman")) install.packages("pacman")
if (!require("tidyverse")) install.packages("tidyverse")
if (!require("here")) install.packages("here")
if (!require("jsonlite")) install.packages("jsonlite")
if (!require("sf")) install.packages("sf")
if (!require("janitor")) install.packages("janitor")
pacman::p_load(tidyverse, here, sf, jsonlite, janitor)
options(scipen = 999)


#data preparation
khm_adm1 <- st_read(here("data", "geoBoundaries-KHM-ADM1-all", "geoBoundaries-KHM-ADM1.shp")) #the boundary
khm_adm1
ggplot(data = khm_adm1) + geom_sf()

dist_hospital_raw <- read_csv(here("data", "DistributionofPublicHealthCentersbyProvinceandCapitalCity.csv"))
print(dist_hospital_raw)
#notice that province column contains provinces written in Khmer. Change it to english.
#create a tibble of provinces from khmer to english

en_prov <- tribble(
  ~Province, ~Province_En,
  "ខេត្តបន្ទាយមានជ័យ", "Banteay Meanchey",
  "ខេត្តបាត់ដំបង", "Battambang",
  "ខេត្តកំពង់ចាម", "Kampong Cham",
  "ខេត្តកំពង់ឆ្នាំង", "Kampong Chhnang",
  "ខេត្តកំពង់ស្ពឺ", "Kampong Speu",
  "ខេត្តកំពង់ធំ", "Kampong Thom",
  "ខេត្តកំពត", "Kampot",
  "ខេត្តកណ្តាល", "Kandal",
  "ខេត្តកោះកុង", "Koh Kong",
  "ខេត្តក្រចេះ", "Kratie",
  "ខេត្តមណ្ឌលគីរី", "Mondulkiri",
  "ភ្នំពេញ", "Phnom Penh",
  "ខេត្តព្រះវិហារ", "Preah Vihear",
  "ខេត្តព្រៃវែង", "Prey Veng",
  "ខេត្តពោធិ៍សាត់", "Pursat",
  "ខេត្តរតនគិរី", "Ratanakiri",
  "ខេត្តសៀមរាប", "Siem Reap",
  "ខេត្តព្រះសីហនុ", "Preah Sihanouk",
  "ខេត្តស្ទឹងត្រែង", "Stung Treng",
  "ខេត្តស្វាយរៀង", "Svay Rieng",
  "ខេត្តតាកែវ", "Takeo",
  "ខេត្តឧត្ដរមានជ័យ", "Oddar Meanchey",
  "ខេត្តកែប", "Kep",
  "ខេត្តប៉ៃលិន", "Pailin",
  "ខេត្តត្បូងឃ្មុំ", "Tboung Khmum"
)


dist_hospital_cleaned <- dist_hospital_raw %>% 
  mutate(Province = str_remove_all(Province, "\\s+")) %>% #turns out that col(Name) in raw file has spaces, so used this to remove.
  left_join(en_prov, by = "Province") %>% 
  relocate(Province_En, .after = Province) %>% 
  select(-Province)

anyNA(dist_hospital_cleaned) #one lesson I learnt here is that in khmer language កណ្ដាល can be written with using the(្+ ត)or(្+ដ). So, if i use the deterministic crosswalk table I have to be careful with which one I am using to match the source.
unique(dist_hospital_cleaned$Province_En)


#joining data
setdiff(unique(khm_adm1_cleaned$NAME), unique(dist_hospital_cleaned$Province_En))

khm_adm1_cleaned <- khm_adm1 %>%
  mutate(
    Province_En = str_remove(NAME, "\\s*Province$"),
    Province_En = case_match(
      Province_En, 
      "Bantey Meanchey" ~ "Banteay Meanchey",
      "Tbong Khmum"     ~ "Tboung Khmum",
      .default = Province_En
    ))
    
setdiff(unique(khm_adm1_cleaned$Province_En), unique(dist_hospital_cleaned$Province_En))

df <- dist_hospital_cleaned %>% 
  left_join(khm_adm1_cleaned, by = c("Province_En" = "Province_En")) %>% 
  clean_names() %>%
  mutate(
    primary_care = health_centers + health_posts,
    hospitals = district_referral_hospitals + provincial_national_hospitals,
    total_facilities = primary_care + hospitals) %>% 
  select(-c(operational_districts, health_centers, health_posts, district_referral_hospitals, provincial_national_hospitals)) %>%
  relocate(primary_care, hospitals, total_facilities, .after = province_en) %>% 
  st_as_sf()
  
sum(df$total_facilities)

ggplot(data = df) +
  geom_sf(aes(fill = total_facilities)) + 
  labs(title = "Cambodia Distibution of total health facilities across 25 provinces (2018)",
       fill = "number of health facilities") +
  xlab("Longitude") +
  ylab("Latitude") +
  ggspatial::annotation_north_arrow(location = "br") +
  ggspatial::annotation_scale(location = "tr")
  theme_bw()
