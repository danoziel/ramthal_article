
# SOURCE DATA ----

SOURCE_DATA_stata <- haven::read_dta("https://example.org/Ramthal_Source_Data/SOURCE_DATA_stata.dta")
SOURCE_DATA_CSV  <-  readr::read_csv("https://example.org/Ramthal_Source_Data/SOURCE_DATA_CSV.csv")

# Baseline Survey (2016)
rmtl_baseline2016 <- haven::read_dta("C:/Users/Dan/OneDrive/Documents/rmtl_baseline2016_repository.dta")

# Endline Survey (2022)
rmtl_srvy22 <- haven::read_dta("C:/Users/Dan/OneDrive/Documents/rmtl_endline2022_repository.dta")


library(readr)
ml18_irri_methods <- read_csv("C:/Users/Dan/OneDrive/Documents/rmtl_midline2018_irrigation_repository.csv")
ramthal_interviews_2024 <- read_csv("C:/Users/Dan/OneDrive/Documents/ramthal_interviews_2024.csv")
list_crop <- read_csv("C:/Users/Dan/OneDrive/Documents/list_crop.csv")

rmtl_16_18_22_sample <- read_csv("C:/Users/Dan/OneDrive/Documents/rmtl_16_18_22_sample.csv")
ramthal_distance_boundary_outlets_plots <- read_csv("C:/Users/Dan/OneDrive/Documents/ramthal_distance_boundary_outlets_plots.csv")

# Locate all Landsat 8 seasonal CSV files.
ramthal_landsat_8_pixel_database <- read_csv("D:/ramthal_landsat_8_pixel_database.csv")


library(tidyverse)


# Data Frame for Baseline/Endline Survey Sampling
hh_baseline <- rmtl_16_18_22_sample |> select(hh_id, in_project, cardinal_direction)
hh_2022 <- rmtl_16_18_22_sample |> filter(sample_2022 == 1) |> select(hh_id, in_project, cardinal_direction)


# ==============================================================================
# BASELINE DATA FRAMES  ----
# ==============================================================================
# Input Data Frames: rmtl_baseline2016 | list_crop
library(dplyr)
library(tidyr)
library(stringr)
library(purrr)

# DF:[bl6_plotAcre] Area of Plot (acres/gunta)            ----

bl_d6 <- rmtl_baseline2016 %>% select(hh_id,D6_1:D6_10) %>% 
  pivot_longer(-hh_id, names_to = "plotID", values_to = "plot_acre")
bl_d6$plotID <- str_replace(bl_d6$plotID, "D6_(\\d)$", "plot_0\\1")
bl_d6$plotID <- str_replace(bl_d6$plotID, "^D6_", "plot_")

bl6_plotAcre <- filter(bl_d6,!is.na(plot_acre))


# DF:[bl13_source_irrigate]  Source of irrigation over the last 5 years ----

D13 <-  rmtl_baseline2016 %>% select(hh_id,starts_with("D13"),-c( D13_12,D13_0) )

# Checking what is defined as "other"
D13 |> filter(!is.na(D13_os_1) | !is.na(D13_os_2 ))

# Update accordingly
D13$D13_1[D13$D13_os_1 == "BOREWELL"] <- 5
D13$D13_2[D13$D13_os_2 == "BOREWELL"] <- 5
D13 <-D13 %>% select(-c(D13_os_1,D13_os_2 ) )%>% 
  pivot_longer(-c(hh_id), names_to = "plotID", values_to = "irri_source_5y")
D13$plotID <- str_replace(D13$plotID, "D13_(\\d)$", "plot_0\\1")
D13$plotID[D13$plotID == "D13_10"] <- "plot_10" 

# Variable Naming
D13$irri_source_5y[D13$irri_source_5y <0] <- NA
D13$irri_source_5y[D13$irri_source_5y==1] <- "Canal"
D13$irri_source_5y[D13$irri_source_5y==3] <- "Openwell"
D13$irri_source_5y[D13$irri_source_5y==5] <- "Borewell"
D13$irri_source_5y[D13$irri_source_5y==4] <- "River_Pond_Lake"
D13$irri_source_5y[D13$irri_source_5y==2] <- "Tank"


# Keep the first plot with a valid irrigation source for each household.
# If multiple plots have different sources, only the first valid source is retained.
bl13_source_irrigate <- D13 |> filter(irri_source_5y != "NA") |> group_by(hh_id) |> slice(1) |> ungroup() |> 
  right_join(rmtl_baseline2016 %>% select(hh_id))

# DF:[BL_2015_16_crop_IRsource_IRmethod]  ----
##   DF:BL5y_plot_IRsource_IRmethod  ----
## Plot level: size, irrigation status, method, water source

# [bl_d12]
bl_d12 = rmtl_baseline2016 %>% 
  select(hh_id,D12_1,D12_2,D12_3,D12_4,D12_5,D12_6,D12_7,D12_8,D12_9,D12_10) %>% 
  pivot_longer(-hh_id, names_to = "plotID", values_to = "irri_plot_5y") %>% 
  filter(!is.na(irri_plot_5y))
bl_d12$plotID <- str_replace(bl_d12$plotID, "D12_(\\d)$", "plot_0\\1")
bl_d12$plotID <- str_replace(bl_d12$plotID, "^D12_", "plot_")

d12_16=bl_d12 %>% right_join (bl6_plotAcre)

# [D21]
D21_method <- rmtl_baseline2016 %>% 
  select(hh_id, starts_with("D21") )
D21_method$D21_1[D21_method$D21_os_1== "BOREWEL"] <- 1
D21_method$D21_2[D21_method$D21_os_2== "BOREWELL"] <- 1

D21 <- D21_method %>%
  select(-c(D21_os_1, D21_os_2,"D21_12","D21_0","D21_os_0" )) %>%
  mutate(D21_7 = as.numeric(D21_7 )) %>% 
  pivot_longer(-hh_id, 
               names_to = "plotID", 
               values_to = "irri_method")

D21$plotID <- str_replace(D21$plotID, "D21_(\\d)$", "plot_0\\1")
D21$plotID[D21$plotID == "D21_10"] <- "plot_10" 

##1 Flood #2 Furrows #3	Drip #4	Sprinkler #5 Manual  #6	Hose # -888	Other, specify
D21$irri_method[D21$irri_method %in% c(1,2)  ] <- "Flood" 
D21$irri_method[D21$irri_method == 3   ] <- "Drip" 
D21$irri_method[D21$irri_method == 4  ] <- "Sprinkler" 
D21$irri_method[D21$irri_method %in% c(5,6)  ] <- "Manual" 


D6_12_13_21=
  bl6_plotAcre %>% left_join(bl_d12) %>% left_join(D13) %>% left_join(D21)

D6_12_13_21$irri_source_5y[D6_12_13_21$hh_id=="106974" & is.na(D6_12_13_21$irri_source_5y) ] <- "Canal"
D6_12_13_21$irri_method[D6_12_13_21$irri_method<0 & !is.na(D6_12_13_21$irri_source_5y) ] <- "Flood"
D6_12_13_21$irri_method[is.na(D6_12_13_21$irri_method) ] <- "Rain"
D6_12_13_21$irri_method[D6_12_13_21$irri_method<0 ] <- "Rain"

BL5y_plot_IRsource_IRmethod = D6_12_13_21





##   DF:bl_crop_plot_3s              ----
## Season-Crop-plot
d24 <- 
  rmtl_baseline2016 %>% 
  select(hh_id,starts_with( "d24_"), -ends_with("_0") ) %>% select(-contains("os_")) %>% 
  mutate_at(vars(-hh_id), as.character) %>% 
  pivot_longer(-hh_id, names_to = "scp", values_to = "crop_code") %>% 
  mutate(crop_code=as.numeric(crop_code)) %>% 
  filter(crop_code>0) %>% 
  separate(scp, into = c("prefix1", "number1", "prefix2", "number2", "number3"), sep = "_") %>%
  select(-prefix2,-prefix1) %>% 
  unite("season_cropNUM_plot", number1:number3, sep = "_", remove = TRUE)


# Checking where there is an "other"
D24_os <- rmtl_baseline2016 %>% 
  select(hh_id,starts_with( "D24_") )%>% 
  select(hh_id,contains("os"),
         -ends_with( c("11","12","13","14","15","16","17","_0" ))) %>% 
  select(where(~ !all(is.na(.)))) %>% 
  mutate(hh_id=as.character(hh_id)) %>% 
  select(where(~ !(is.numeric(.) )))

# Adding "Other" to the appropriate column
D24_os1 <- rmtl_baseline2016 %>% 
  select(hh_id,starts_with( "D24_"),
         -ends_with( c("11","12","13","14","15","16","17","_0" ))) %>%  
  mutate(
    D24_1_Crop_1_1 = ifelse(D24_1_Crop_1_1 %in% c(-888, -666), D24_1_Crop_1_os_1, D24_1_Crop_1_1),
    D24_1_Crop_2_1 = ifelse(D24_1_Crop_2_1 %in% c(-888, -666), D24_1_Crop_2_os_1, D24_1_Crop_2_1),
    D24_1_Crop_4_1 = ifelse(D24_1_Crop_4_1 %in% c(-888, -666), D24_1_Crop_4_os_1, D24_1_Crop_4_1),
    D24_1_Crop_1_2 = ifelse(D24_1_Crop_1_2 %in% c(-888, -666), D24_1_Crop_1_os_2, D24_1_Crop_1_2),
    D24_1_Crop_1_3 = ifelse(D24_1_Crop_1_3 %in% c(-888, -666), D24_1_Crop_1_os_3, D24_1_Crop_1_3),
    D24_1_Crop_1_4 = ifelse(D24_1_Crop_1_4 %in% c(-888, -666), D24_1_Crop_1_os_4, D24_1_Crop_1_4),
    D24_1_Crop_1_5 = ifelse(D24_1_Crop_1_5 %in% c(-888, -666), D24_1_Crop_1_os_5, D24_1_Crop_1_5),
    D24_2_Crop_1_1 = ifelse(D24_2_Crop_1_1 %in% c(-888, -666), D24_2_Crop_1_os_1, D24_2_Crop_1_1),
    D24_2_Crop_2_1 = ifelse(D24_2_Crop_2_1 %in% c(-888, -666), D24_2_Crop_2_os_1, D24_2_Crop_2_1),
    D24_2_Crop_1_3 = ifelse(D24_2_Crop_1_3 %in% c(-888, -666), D24_2_Crop_1_os_3, D24_2_Crop_1_3),
    D24_3_Crop_1_1 = ifelse(D24_3_Crop_1_1 %in% c(-888, -666), D24_3_Crop_1_os_1, D24_3_Crop_1_1),
    D24_3_Crop_2_1 = ifelse(D24_3_Crop_2_1 %in% c(-888, -666), D24_3_Crop_2_os_1, D24_3_Crop_2_1),
    D24_3_Crop_3_1 = ifelse(D24_3_Crop_3_1 %in% c(-888, -666), D24_3_Crop_3_os_1, D24_3_Crop_3_1),
    D24_3_Crop_1_3 = ifelse(D24_3_Crop_1_3 %in% c(-888, -666), D24_3_Crop_1_os_3, D24_3_Crop_1_3),
    D24_3_Crop_1_4 = ifelse(D24_3_Crop_1_4 %in% c(-888, -666), D24_3_Crop_1_os_4, D24_3_Crop_1_4),
    D24_3_Crop_1_5 = ifelse(D24_3_Crop_1_5 %in% c(-888, -666), D24_3_Crop_1_os_5, D24_3_Crop_1_5)
  )

D24_os2 <- D24_os1 %>%  select(-contains("os") )%>% 
  mutate(across(-hh_id, as.character)) %>%  # Convert all columns (except hh_id) to character
  mutate(across(
    where(is.character), ~ ifelse(. %in% c("NA", "0","-666", "-888", "-777","-999", "-444"), NA, .) # Replace specific character values with NA
  )) %>%   pivot_longer(-hh_id, names_to = "plotID", values_to = "crop_bl")

D24_os3 <- D24_os2 %>%
  mutate(crop_code = case_when(
    crop_bl == "ULLAGADDI"  ~ "28",              # ULLAGADDI -> Onions
    crop_bl == "THENGU" ~ "63",                # THENGU -> Coconut
    crop_bl == "SUNFLOWER" ~ "18",           # SUNFLOWER -> Sunflower
    crop_bl == "SUGARCANE" ~ "17",           # SUGARCANE -> Sugarcane 
    crop_bl == "SPICES" ~ "Spices",                 # SPICES -> Spices
    crop_bl == "SOUTE KAYI" ~ "30",      # SOUTE KAYI -> Bitter Gourd
    crop_bl == "SHIBEHANU" ~ "41",              # SHIBEHANU -> Banana
    crop_bl == "SHIBEHANNU" ~ "41",             # SHIBEHANNU -> Banana
    crop_bl == "RAIN PROBLEM EMPTY LAND" ~ NA_character_,  # RAIN PROBLEM EMPTY LAND -> NA
    crop_bl == "PIRALA HANNU" ~ "46",            # PIRALA HANNU -> Guava
    crop_bl == "PERU" ~ "46",                    # PERU -> Guava
    crop_bl == "ONION" ~ "28",                   # ONION -> Onions
    crop_bl == "NP" ~ NA_character_,                # NP -> NA
    crop_bl == "NO CROPS IN THIS LAND" ~ NA_character_,  # NO CROPS IN THIS LAND -> NA
    crop_bl == "NO CROPS" ~ NA_character_,          # NO CROPS -> NA
    crop_bl == "NO CROP" ~ NA_character_,           # NO CROP -> NA
    crop_bl == "NO" ~ NA_character_,                # NO -> NA
    crop_bl == "MAYU" ~ "43",                # MAYU -> Jackfruit
    crop_bl == "MANGO" ~ "40",                   # MANGO -> Mango
    crop_bl == "KUSUBI" ~ "2",         # KUSUBI -> Sorghum_jowar
    crop_bl == "KOTAMBIRI" ~ "96",           # KOTAMBIRI -> Coriander
    crop_bl == "KOTAMBARE" ~ "96",           # KOTAMBARE -> Coriander
    crop_bl == "KABBU" ~ "Pumpkin",                 # KABBU -> Pumpkin
    crop_bl == "GREENCHILLY" ~ "59",      # GREENCHILLY -> Green Chilly
    crop_bl == "GOVINA JOLA" ~ "2",     # GOVINA JOLA -> Sorghum_jowar
    crop_bl == "EMPTY LAND RAIN PROBLEM" ~ NA_character_, # EMPTY LAND RAIN PROBLEM -> NA
    crop_bl == "COTTON" ~ "16",                 # COTTON -> Cotton
    crop_bl == "COCONUTE" ~ "63",              # COCONUTE -> Coconut
    crop_bl == "COCONUT" ~ "63",               # COCONUT -> Coconut
    crop_bl == "CHIKKU" ~ "42",                 # CHIKKU -> Chikoo
    TRUE ~    crop_bl                                 # Default: Keep the original value if no match
  ))

D24 <- D24_os3 %>% filter(!is.na(crop_bl)) %>% filter(crop_bl != "")

D24$season <- sub("^(D24_1)_.*", "rabi_2015_16", D24$plotID)
D24$season <- sub("^(D24_2)_.*", "kharif_2015", D24$season)
D24$season <- sub("^(D24_3)_.*", "rabi_2014_15", D24$season)
D24$crop_num <- sub("^.*_Crop_(\\d+)_.*", "crop\\1", D24$plotID)
D24$plotID <- str_replace(D24$plotID, "^.*_(\\d)$", "plot_0\\1")
D24$plotID <- str_replace(D24$plotID, "^.*_10$", "plot_10")
D24$plotID[D24$plotID == "D24_10"] <- "plot_10" 



bl_crop_plot_3s <-
  D24 %>%
  left_join(list_crop %>% mutate(crop_code = as.character(crop_code))) %>% 
  mutate(crop_common = case_when(crop_code == "Spices" ~ "Horticulture", 
                                 crop_code == "Pumpkin" ~ "Vegetables",
                                 TRUE ~ crop_common ))%>% 
  mutate(crop_name = case_when(crop_code == "Spices" ~ "Spices", 
                               crop_code == "Pumpkin" ~ "Pumpkin",
                               TRUE ~ crop_name ))%>% 
  mutate(crop_family = case_when(crop_code == "Spices" ~ "Horticulture", 
                                 crop_code == "Pumpkin" ~ "Vegetables",
                                 TRUE ~ crop_family )) %>% 
  select(-crop_bl)




##   DF:bl28_irri_plot_season        ----
# Original excerpt: Pasted text (2)(1).txt, lines 815-855; copied without editing source lines
D28_1 <- # 2015-16 RABI  
  rmtl_baseline2016 %>% select(farmers_hh, hh_id, starts_with("D28_1") ) %>% 
  select(farmers_hh: D28_1_irrigated_1_10)  %>% 
  pivot_longer(-c(farmers_hh,hh_id), names_to = "plotID", values_to = "irri_plot") %>% filter(!is.na(irri_plot))
D28_1$plotID <- str_replace(D28_1$plotID, "D28_1_irrigated_\\d_(\\d)$", "plot_0\\1")
D28_1$plotID[D28_1$plotID=="D28_1_irrigated_1_10"] <- "plot_10"
D28_1=D28_1 %>% 
  group_by(farmers_hh,hh_id,plotID) %>% summarise(irri_plot=sum(irri_plot)) %>% 
  mutate(irri_plot=ifelse( irri_plot>0,1,0 )) %>% distinct() %>% 
  mutate(season="rabi_2015_16") %>% ungroup()

D28_2 <- # 2015 KHARIF
  rmtl_baseline2016 %>% select(farmers_hh, hh_id, starts_with("D28_2") ) %>% 
  select(farmers_hh: D28_2_irrigated_1_7)  %>% 
  pivot_longer(-c(farmers_hh,hh_id), names_to = "plotID", values_to = "irri_plot") %>% filter(!is.na(irri_plot))
D28_2$plotID <- str_replace(D28_2$plotID, "D28_2_irrigated_\\d_(\\d)$", "plot_0\\1")
D28_2=D28_2 %>% 
  group_by(farmers_hh,hh_id,plotID) %>% summarise(irri_plot=sum(irri_plot)) %>% 
  mutate(irri_plot=ifelse( irri_plot>0,1,0 )) %>% distinct() %>% mutate(season="kharif_2015") %>% 
  ungroup()

D28_3 <- # 2014-15 RABI
  rmtl_baseline2016 %>% select(farmers_hh, hh_id, starts_with("D28_3") ) %>% 
  select(farmers_hh: D28_3_irrigated_1_10)  %>% 
  pivot_longer(-c(farmers_hh,hh_id), names_to = "plotID", values_to = "irri_plot") %>% filter(!is.na(irri_plot))
D28_3$plotID <- str_replace(D28_3$plotID, "D28_3_irrigated_\\d_(\\d)$", "plot_0\\1")
D28_3$plotID[D28_3$plotID=="D28_3_irrigated_1_10"] <- "plot_10"

D28_3=D28_3 %>% 
  group_by(farmers_hh,hh_id,plotID) %>% 
  summarise(irri_plot=sum(irri_plot)) %>% 
  mutate(irri_plot=ifelse( irri_plot>0,1,0 )) %>% 
  distinct() %>% 
  mutate(season="rabi_2014_15") %>% ungroup()

bl28_irri_plot_season <- 
  rbind(D28_1,D28_2,D28_3) %>% 
  rename(irri_plot_3s =irri_plot )

rm(D28_1,D28_2,D28_3)



##   DF's Merging                    ----

BL_2015_16_crop_IRsource_IRmethod <- 
  bl_crop_plot_3s %>% 
  left_join(bl28_irri_plot_season) %>% 
  left_join(bl6_plotAcre %>% select(hh_id, plotID, plot_acre ) ) %>% 
  left_join(BL5y_plot_IRsource_IRmethod %>% 
              select(hh_id, plotID,irri_method) ) 

# DF:[crop_acre_drip_BL] Drip irrigation: acres and share (%)  ----
crop_acre_drip_BL <- 
  BL_2015_16_crop_IRsource_IRmethod%>% 
  filter(season != "rabi_2014_15") %>% 
  group_by(hh_id, season, plotID) %>% mutate(n=n())%>% ungroup() %>% 
  mutate(acre_crop = plot_acre/n ,
         drip_plot= ifelse(irri_method== "Drip",acre_crop,0)
  ) %>% group_by(hh_id) %>% 
  summarise(acre_crop_bl = sum(acre_crop),
            drip_acre = sum(drip_plot),.groups="drop") %>% 
  mutate(
    drip_pct =drip_acre/acre_crop_bl
  ) %>% select(-acre_crop_bl) %>% 
  pivot_longer(-hh_id,names_to = "drip_var",values_to = "drip_bl")

# DF:[crop_BL] Crop by plot/season: acre and irrigation method   ----
crop_BL <- 
  BL_2015_16_crop_IRsource_IRmethod %>% 
  select(hh_id,plotID, season, crop_name, crop_common, plot_acre, irri_method) %>% 
  mutate(crop_common = ifelse(crop_name == "Chillies","Chillies", crop_common)) %>% 
  mutate(crop_common = ifelse(crop_name == "Cotton","Oilseeds", crop_common)) %>% 
  mutate(crop_common = ifelse(crop_name == "Onion","Onions", crop_common)
  ) %>%
  mutate(crop_common = ifelse(crop_common %in% c("Pearl.millet_bajra","Cereals"),"Millet", crop_common)) %>% 
  mutate(crop_common = ifelse(crop_common == "Other","Horticulture", crop_common)) %>% 
  mutate(crop_common = ifelse(crop_common == "VegetablesANDFruits","Vegetables", crop_common)) %>%  
  mutate(irri_method = ifelse(is.na(irri_method),"Rain",irri_method))


# df_tableBbl_1 ----

# 1. Baseline Data (crop_BL)
# Matching a crop to its growing season, similar to what was documented in the Endline survey.
# Divide acreage equally across intercropped plots (plot_acre / n).
# Align seasons: Kharif takes 2015; Rabi takes the maximum across 2014-15 and 2015-16.
# Classify crops into WaterIntensive_acre vs. Rainfed_acre.


df_tableBbl_1 <- crop_BL %>%
  group_by(hh_id, season, plotID) %>% mutate(n=n()) %>% ungroup() %>% mutate(acre_crop=plot_acre/n) %>% 
  group_by(season, hh_id, crop_common) %>% 
  summarise(acre_crop = sum(acre_crop, na.rm = T), .groups="drop") %>% 
  pivot_wider( names_from=season, values_from=acre_crop, values_fill = NA) %>% 
  mutate( Rabi = pmax(rabi_2014_15, rabi_2015_16, na.rm = TRUE), Kharif=kharif_2015
  )%>%
  select(hh_id, crop_common, Kharif, Rabi) %>%
  pivot_longer(cols = c(Kharif, Rabi), names_to = "season", values_to = "acre_crop"
  ) |> filter(!is.na(acre_crop)) |> 
  mutate(season = case_when(crop_common == "Toor" ~ "Kharif" ,T~ season )) %>%  
  mutate(season = case_when(crop_common == "Sunflower" ~ "Kharif" ,T~ season )) %>%  
  mutate(season = case_when(crop_common == "Maize" ~ "Kharif" ,T~ season )) %>%  
  mutate(season = case_when(crop_common == "Millet" ~ "Kharif" ,T~ season )) %>%  
  mutate(season = case_when(crop_common == "Pulses" ~ "Kharif" ,T~ season )) %>%  
  mutate(season = case_when(crop_common == "Greengram" ~ "Kharif" ,T~ season )
  ) %>%  
  mutate(crop_type = case_when( crop_common %in% c(
    "Chillies","Onions","Sunflower","Oilseeds", "Sugarcane","Wheat", "Horticulture","Vegetables"
  ) ~ "WaterIntensive_acre", TRUE ~ "Rainfed_acre")
  )

# [df_tableBbl]   ----
df_tableBbl <- df_tableBbl_1 |> 
  summarise(val_bl = sum(acre_crop),.by = c(season, hh_id, crop_type)
  ) %>% 
  mutate(vars = paste(crop_type, season, sep = "_")) %>% 
  select(hh_id, vars, val_bl) %>% 
  complete(hh_id, vars, fill = list(val_bl = 0))

# [df_tableC_bl] GCA ACRE crop type ----
df_tableC_bl <- df_tableBbl|> mutate(vars = str_remove(vars, "_Kharif|_Rabi")) |> 
  summarise(val_bl = sum(val_bl,na.rm = T),.by = c(hh_id,vars))

# [df_tableD_bl] % of HH by crop type   ----
# Construct binary adoption indicators (1 if acreage > 0, 0 otherwise).

df_tableD_bl <- df_tableC_bl |> 
  mutate(vars = sub("acre", "adopted", vars),val_bl = +(val_bl != 0))


# hh_members_bl   ----

# Extract gender, age, relation to household head, literacy and education level for each household member.
long_var <- function(df, prefix, value_name) {
  df %>%
    select(hh_id, matches(paste0("^", prefix, "_\\d+$"))) %>%
    pivot_longer(-hh_id,
                 names_to = "id_member",
                 names_pattern = paste0("^", prefix, "_(\\d+)$"),
                 names_transform = \(x) paste0("C_", x),
                 values_to = value_name)
}
vars <- c(C5 = "hh_member", C3 = "gender", C4 = "age", C6 = "literate", C7 = "edu_level")

# Clean the member-level data # recode age 0 to 45; recode negative education codes to NA.
hh_members_bl <- imap(vars, \(name, prefix) long_var(rmtl_baseline2016, prefix, name)) %>%
  reduce(full_join, by = c("hh_id", "id_member")) %>%
  filter(!is.na(age)) %>%
  mutate(age = if_else(age == 0, 45, age), edu_level = if_else(edu_level < 0, NA, edu_level))

# hh_head_ids     ----
# Identify the household head (hh_member == 1).
#   If exactly one member reports being the head, that member is the head, otherwise (no reported head, or more than one), member C_1 is the head.
#   Missing head education (NA) is recoded to 0, a value outside the 1-6 scale.
hh_head_ids <- hh_members_bl %>% select(hh_id, id_member, hh_member) |> 
  group_by(hh_id) %>%
  filter(if (sum(hh_member == 1, na.rm = TRUE) == 1) hh_member == 1 else id_member == "C_1") %>%
  ungroup() |> select(-hh_member)

# hh_head_bl      ----
# Data of household head characteristics: gender, age, literacy and education level.
hh_head_bl <- hh_head_ids |> left_join(hh_members_bl) %>%
  ungroup() %>%
  transmute(hh_id,hh_head_age = age, hh_head_edu_level = replace_na(edu_level, 0), hh_head_gender = gender, hh_head_literate=literate )

# hh literacy rates      ----
# [literacy15] Share of literate household members
literacy15= 
  rmtl_baseline2016 %>% select(hh_id,starts_with("c6" ) ) %>% 
  pivot_longer(!hh_id, names_to = "id_member", values_to = "literate") %>% 
  group_by(hh_id) %>% 
  summarise(literacy_rates=mean(literate,na.rm=T)) %>% 
  mutate(literacy_rates = ifelse(literacy_rates <= 0,NA,literacy_rates))


# df_bl_assets ----
# LIVESTOCK: E6 Cows, E7 Bullock, E8 Buffaloes, E9 Goats&sheep
# E10 Tractor E11 Plough E12 Thresher E13 Seed drill E14 JCB
# E15Cycles, E16Motorcycles, E17 Cars, E18 Fridge, E19	Television

df_bl_assets <- rmtl_baseline2016 %>%
  select(hh_id, 
         E6_1, E7_1, E8_1, E9_1, 
         E10_1, E11_1, E12_1, E13_1, E14_1,
         E16_1, E17_1, E18_1, E19_1) %>%
  transmute(hh_id,
            tractor_dum     = as.numeric(E10_1 >= 1),
            bullocks_dum    = as.numeric(E7_1 >= 1),
            
            traction_dum    = pmax(tractor_dum, bullocks_dum, na.rm = TRUE),
            livestock_total = rowSums(pick(E6_1, E7_1, E8_1, E9_1), na.rm = TRUE),
            livestock_dum   = as.numeric(livestock_total >= 1),
            
            livestock_dairy_total = rowSums(pick(E6_1, E8_1, E9_1), na.rm = TRUE),
            livestock_dairy_dum = as.numeric(livestock_dairy_total >= 1),
            
            machinery_total = rowSums(pick(E10_1, E12_1, E13_1, E14_1), na.rm = TRUE),
            machinery_dum   = as.numeric(machinery_total >= 1),
            
            plough_dum     = as.numeric(E11_1 >= 1),
            thresher_dum     = as.numeric(E12_1 >= 1),
            seed_drill_dum     = as.numeric(E13_1 >= 1),
            jcb_dum     = as.numeric(E14_1 >= 1),
            
            motorcycles_dum     = as.numeric(E16_1 >= 1),
            car_dum     = as.numeric(E17_1 >= 1),
            fridge_dum    = as.numeric(E18_1 >= 1),
            tv_dum     = as.numeric(E19_1 >= 1)
  )


# df_income_f3_bl ----
# Original excerpt: Pasted text(20261116-125312).txt, lines 414-419; copied without editing source lines
df_income_f3_bl <- 
  rmtl_baseline2016  %>% 
  select(hh_id,F3_source, F3_month ,F3_year ) |> 
  mutate(F3_year=ifelse(F3_year==0,NA,F3_year),
         income_bl=(F3_month + F3_year)/1000) |> 
  select(hh_id,income_bl )


# [df_income_f12_bl]  Average total annual household income ----
# Original excerpt: Pasted text(20261116-125312).txt, lines 421-425; copied without editing source lines
df_income_f12_bl <- 
  rmtl_baseline2016  %>% select(hh_id,F12_month ,F12_year ) |> 
  mutate(F12_year=ifelse(F12_year==0,NA,F12_year),
         total_income_bl=(F12_month + F12_year)/1000) |> 
  select(hh_id,total_income_bl )


# land_holding_bl ----
# Depends on bl6_plotAcre, whose original code is located separately in the Baseline script.
# Original excerpt: Pasted text(20261116-125312).txt, lines 125-125; copied without editing source lines
land_holding_bl <- bl6_plotAcre %>% group_by(hh_id) %>% summarise(hh_acre_bl=sum(plot_acre,na.rm = T))


# df_income_NonCrop_bl ----
# Alternative assignments also exist in other scripts; no reconciliation performed.
# Original excerpt: Pasted text (2)(2).txt, lines 297-308; copied without editing source lines
df_income_NonCrop_bl <- 
  rmtl_baseline2016 %>%
  select(hh_id,starts_with("F")) %>% 
  select(hh_id, contains("year"),-F3_year, -F12_year)%>%
  pivot_longer(-hh_id ,
               names_to = "income_type_f",
               values_to = "incomeBL") %>% 
  mutate(income_type=
           ifelse(income_type_f %in% c("F1_year","F2_year","F9_year"),
                  "k_income_assistance","k_income_independent" ))  %>% 
  group_by(hh_id, income_type ) %>% 
  summarise(income_NonCrop = sum(incomeBL,na.rm = T)/1000,.groups = "drop")


# df_inputs_type_bl    ----

cult_acre_bl <- bl_crop_plot_3s %>% 
  filter(season != "rabi_2014_15") %>% 
  select(hh_id, plotID) %>% 
  left_join(bl6_plotAcre) %>%
  summarise(acre = sum(plot_acre,na.rm = T),.by = hh_id )

df_inputs_type_bl <- 
  rmtl_baseline2016 %>% 
  select(hh_id,D49_2015:D60_2014) %>% select(hh_id , contains("2015")) %>% 
  pivot_longer(-hh_id,names_to = "inputs", values_to = "inputs_Rs" ) %>% 
  separate(inputs, into = c("inputs", "year"), sep = "_") %>% 
  select(-year) %>% 
  filter(inputs %in% c( "D58", # "irriEquipment"
                        "D59", # "mechanization"
                        "D60")) %>%  # "labor"
  mutate(inputs = 
           case_match(inputs, "D58" ~ "input_irrigation",
                      "D59" ~ "input_mechanization",
                      "D60" ~ "input_labor",.default = inputs)
  ) %>%
  group_by(hh_id,inputs) %>% 
  summarise(inputs_Rs=sum(inputs_Rs,na.rm = T),.groups = "drop") %>% 
  left_join( cult_acre_bl) %>% mutate(acre=ifelse(acre==0,NA,acre)) %>% 
  group_by(hh_id) %>%
  mutate(new_condition = sum(inputs_Rs, na.rm = TRUE)) %>%
  ungroup() %>% 
  mutate(inputs_Rs = ifelse(new_condition == 0, NA, inputs_Rs))%>% 
  mutate(val_bl = inputs_Rs/acre/1000) %>% 
  rename(vars=inputs ) %>% 
  select(hh_id, vars, val_bl)


# labor_days_BL       ----
# Amount used on plot - Labor	Mandays     
labor_days_BL <- 
  rmtl_baseline2016 %>% 
  select(hh_id, D3, starts_with("D43_uasge"), -ends_with("_0")) %>% 
  pivot_longer(-c(hh_id, D3), 
               names_to = c(NA, NA, "season", NA), names_sep = "_", 
               values_to = "val_bl"
  ) %>% 
  filter(val_bl >= 0, season != "3") %>% 
  summarise(vars = "labor_days_total", val_bl = na_if(sum(val_bl) * first(D3), 0), .by = hh_id
  )

# [edu_level_2nd_gen_15] HH second generation education level ----
#  Education level [1-6 Index]: HH second generation
edu_level_2nd_gen_15 <- rmtl_baseline2016 %>% 
  select(hh_id, starts_with(c("c7", "c5")), -ends_with("_bin"), -contains("os")) %>% 
  pivot_longer(-hh_id,
               names_to = c(".value", "id_member"),
               names_pattern = "(?i)^(c7|c5)_(\\d{1,2})"
  ) %>% 
  rename_with(tolower) %>% 
  summarise(edu_gen2 = mean(c7[c5 %in% c(3, 9, 11:13)], na.rm = TRUE),.by = hh_id
  ) %>% 
  mutate(edu_gen2 = ifelse(is.nan(edu_gen2) | edu_gen2 < 0, NA, edu_gen2))


# [edu_private_15] Household members enrolled in private school -----

# Share of household members enrolled in private school (%)
# Reshape institution type (c10), classify private vs. public, and aggregate to household level
edu_private_15 = 
  rmtl_baseline2016 %>% select(hh_id,starts_with("C10" ) ) %>% 
  pivot_longer(!hh_id, names_to = "id_member", values_to = "institut")%>% 
  mutate(institut = ifelse(!institut %in% c(1,2) ,0,institut), Private =ifelse(institut==2,1,0), public=ifelse(institut==1,1,0)) %>%
  group_by(hh_id) %>% 
  summarise(n_Private =sum(Private ), n_public=sum(public)) %>% 
  mutate(private_school = ifelse(n_Private  > 0, 1, ifelse(n_public > 0, 0, NA))) %>% 
  select(hh_id,private_school)


# [hh_haed_Main_Occupation] HH head primary occupation is in own farm  -----
# HH head primary occupation is in own farm: # Rainy season # Rest of the year
#   What are their main income-earning activities in the [C13] rainy season / [C17]	rest of the year, in order of importance? (Select up to 3).
#   (1) no occupation # (2) student # (3) unpaid house work (housewife) # (4) works on own farm: Cultivation # (5) works on own farm: Dairy # (6) works on own farm: Animal Husbandry # (7) works in household business # (8) unemployed/searching for job # (9) agricultural laborer # (10) casual wage laborer (non-agricultural) # (11) salaried employee
own_farm <- function(prefix, label) {
  rmtl_baseline2016 %>%
    select(hh_id, matches(paste0("^", prefix, "_1_\\d+$"))) %>%
    pivot_longer(-hh_id,
                 names_to = "id_member",
                 names_pattern = paste0("^", prefix, "_1_(\\d+)$"),
                 names_transform = \(x) paste0("C_", x),
                 values_to = "val_bl") %>%
    filter(!is.na(val_bl)) %>%
    mutate(val_bl = as.numeric(val_bl %in% 3:6)) %>%
    right_join(hh_head_ids, by = c("hh_id", "id_member")) %>%
    transmute(hh_id, vars = label, val_bl)
}

hh_haed_Main_Occupation <- bind_rows(
  own_farm("C13", "hh_occupation_ownFarm_rainySeason"),
  own_farm("C17", "hh_occupation_ownFarm_restOFyear"))





# [water_source_bl] Water source for irrigation  -----

# # Water source | Canal
# # Water source | Openwell

water_source_bl <- 
  bl13_source_irrigate %>%
  select(hh_id, irri_source_5y) %>%
  mutate(val = 1) %>%
  pivot_wider(names_from = irri_source_5y, names_prefix = "water_source_",
              values_from = val, values_fill = 0) %>%
  select(-any_of("water_source_NA")) 


# [df_revenue_income_bl] HH Annual income  -----

# Annual income (thousand Rs.): Farming income - Per HH/Per acre
# # Land holding (acre)

df_revenue_income_bl <- 
  df_income_f3_bl %>% 
  left_join(land_holding_bl) %>% 
  mutate( revenue_acre=income_bl/hh_acre_bl) %>% 
  rename(farming_income = income_bl) %>% 
  pivot_longer(-hh_id ,names_to = "vars",values_to = "val_bl") 




# [migrants_work_bl] Seasonal/Permanent Migration  -----
# Migration (Total HH members)

# Seasonal work migration
# # Count of seasonal migrants by work location outside district/state (C21).
# # Non-migrant (0): 1 = Home village; 2 = Other village; 3 = Urban center within district
# # Migrant (1):     4 = Urban center outside district; 5 = Other destination
# Permanent work migration
# # Count of permanent migrants whose primary reason for departure was work (c34).
# # Coded 1 if moved for employment (1); 0 if marriage (2), education (3), or remaining responses
migrants_work_bl <- rmtl_baseline2016 %>% 
  transmute(
    hh_id,
    migrants_work_permanent = rowSums(across(starts_with("C34")) == 1, na.rm = TRUE),
    migrants_work_seasonal  = rowSums(across(starts_with("C21"), ~ .x %in% c(4, 5)))
  )

# [df_work_offFarm_bl]  [df_work_gender_bl] Off-farm work  -----
# Off-farm work (percent of HH members)
# Share of household members whose main income activity past 2 years was off-farm
# Coded 1 if activity in 9:12 (salaried, business, non-ag labor); 0 otherwise
# Main income-earning activities in the rainy season (c13) & the rest of the year (c17)
df_work_offFarm_bl <- rmtl_baseline2016 %>% 
  select(hh_id, matches("^(C13|C17)_[^_]+_[^_]+$")) %>% 
  pivot_longer(-hh_id,
               names_to = c(NA, NA, "hhm"),names_sep = "_",
               values_to = "ans",values_drop_na = TRUE
  ) %>% 
  distinct(hh_id, hhm, val = as.integer(ans %in% 9:12)) %>% 
  summarise(offFarm_work_pct = mean(val),.by = hh_id)


# Off-farm defined as activities in 9:12 (c17); gender 2 indicates female (c3)
df_work_gender_bl <- rmtl_baseline2016 %>% 
  select(hh_id, matches("^(?i)c17_[^_]+_[^_]+$")) %>% 
  pivot_longer(-hh_id,
               names_to = c("rank", "hhm"),names_pattern = "^(?i)c17_([^_]+)_([^_]+)$",
               values_to = "ans",values_drop_na = TRUE
  ) %>% 
  summarise(off_farm = any(ans %in% 9:12), .by = c(hh_id, hhm)) %>% 
  left_join(
    rmtl_baseline2016 %>% select(hh_id, starts_with("c3_")) %>% 
      pivot_longer(-hh_id,
                   names_to = "hhm",names_pattern = "^(?i)c3_(.+)$",
                   values_to = "gender",values_drop_na = TRUE
      ) %>% 
      mutate(gender = if_else(gender == 0, 2, gender)),by = c("hh_id", "hhm")
  ) %>% filter(any(gender == 2, na.rm = TRUE), .by = hh_id) %>% 
  summarise(woman_offFarmwork_pct = mean(gender == 2 & off_farm, na.rm = TRUE), .by = hh_id)





# ==============================================================================
# ENDLINE DATA FRAMES         ----
# ==============================================================================




library(dplyr)
library(tidyr)

library(dplyr)
library(tidyr)
library(haven)
library(purrr)
library(tibble)

# # # [endline_plots_size] ----
# former a_plots_size

# Previous plots
plotPrev <- rmtl_srvy22 %>%
  select(hh_id, matches(
    "^l_plot_status_[0-9]+$|^plot_size_(acre|guntas)_[0-9]+$|^plot_village_[0-9]+$"
  )) %>%
  pivot_longer( 
    -hh_id, names_to = c(".value", "num"),
    names_pattern = "^(l_plot_status|plot_size_acre|plot_size_guntas|plot_village)_([0-9]+)$",
    values_transform = as.character
  ) %>%
  transmute(
    hh_id,plotID = sprintf("plot_%02d", as.integer(num)),
    acre = plot_size_acre,guntas = plot_size_guntas, 
    plotStatus = l_plot_status,plotVillage = plot_village
  ) %>%
  filter(if_any(-c(hh_id, plotID), ~ !is.na(.x) & .x != "" & .x != "NA")
  )

# New plots
plotNew <- rmtl_srvy22 %>%
  select(hh_id, matches("^l31_name_[0-9]+$|^l35_(acre|guntha)_[0-9]+$"
  )) %>%
  pivot_longer(
    -hh_id,names_to = c(".value", "num"),
    names_pattern = "^(l31_name|l35_acre|l35_guntha)_([0-9]+)$",
    values_transform = as.character
  ) %>%
  transmute( hh_id,plotID = paste0("plot_", as.integer(num) + 10),
             acre = l35_acre,guntas = l35_guntha, plotVillage = l31_name
  ) %>%
  filter(if_any(-c(hh_id, plotID),~ !is.na(.x) & .x != "" & .x != "NA"
  )) %>% mutate(plotStatus = "new")

# Combine plots and calculate area
endline_plots_size <- bind_rows(plotPrev, plotNew) %>%
  mutate(
    acre = as.numeric(na_if(na_if(acre, ""), "NA")),
    guntas = as.numeric(na_if(na_if(guntas, ""), "NA")),
    guntas = replace(guntas, guntas %in% -999, 0),
    acres = round(coalesce(acre, 0) + coalesce(guntas, 0) * 0.025, 8),
    acres = na_if(acres, 0), plotVillage = na_if(plotVillage, "")
  ) %>%
  select(hh_id, plotID, plotStatus, plotVillage, acres)


# # # [endline_irri_rain_method]   ----

# Irrigation method by season, plot and crop | former a_irri_rain_method

endline_irri_rain_method <- rmtl_srvy22 %>%
  select(hh_id, matches("^l48a?_(prev|new)_"),-contains("other"),-matches("^l48a?_y")
  ) %>%
  pivot_longer(-hh_id,
               names_to = c(".value", "prevnew", "season", "plot_num", "crop_num"),
               names_pattern = "^(l48a?)_(prev|new)_([^_]+)_([0-9]+)_([0-9]+)$",
               values_transform = as.character
  ) %>%
  mutate(
    irri_method = if_else(l48 == "3", "0", l48a),
    irri_method = recode(
      irri_method,
      "0" = "rain","1" = "flood","2" = "furrows","3" = "drip","4" = "sprinkler","5" = "hose","6" = "hose")
  ) %>%
  filter(!is.na(irri_method), irri_method != "") %>%
  mutate(
    plot_num = as.integer(plot_num) + if_else(prevnew == "new", 10L, 0L),
    plotID = sprintf("plot_%02d", plot_num),
    cropIrri = paste0("cropIrri_", crop_num),
    plot_crop = sprintf("%02d_%s", plot_num, crop_num),
    season = recode(season,
                    "KHA22" = "kharif_2022","kha" = "kharif_2021",
                    "rab" = "rabi_2021_22","rabi" = "rabi_2021_22")
  ) %>% select(hh_id, prevnew, season, plotID,cropIrri, irri_method, plot_crop
  )





# # # [endline_source_irri]  ----------------------------------------------------
# # # 

# Irrigation water sources  | former a_source_irri
endline_source_irri <- rmtl_srvy22 %>%
  select(hh_id, starts_with("l7_rank_")) %>%
  mutate(across(starts_with("l7_rank_"), ~ na_if(as.numeric(.x), -999))) %>%
  mutate(across(starts_with("l7_rank_"),~ replace(.x, .x %in% -888, 7))) %>%
  mutate(
    ramthal = if_any(starts_with("l7_rank_"), ~ .x == 5),
    borwell = if_any(starts_with("l7_rank_"), ~ .x == 4),
    pond = if_any(starts_with("l7_rank_"), ~ .x %in% c(2, 3)),
    canal = if_any(starts_with("l7_rank_"), ~ .x == 7),
    rain = if_any(starts_with("l7_rank_"), ~ .x == 6
    ),
    source_rank1 = case_when(
      l7_rank_1 == 2 ~ "pond",l7_rank_1 == 3 ~ "openwell",l7_rank_1 == 4 ~ "borwell",
      l7_rank_1 == 5 ~ "ramthal",l7_rank_1 == 6 ~ "rain",l7_rank_1 == 7 ~ "canal",TRUE ~ NA_character_
    ),
    source_ramthal = case_when(
      ramthal ~ "ramthal",borwell ~ "borwell",
      pond | canal ~ "pond_Owell_canal",rain ~ "rain",TRUE ~ NA_character_
    ),
    source_borwell = case_when(
      borwell ~ "borwell",ramthal ~ "ramthal",
      pond | canal ~ "pond_Owell_canal",rain ~ "rain", TRUE ~ NA_character_
    ),
    source_pond = case_when(
      pond ~ "pond_Owell",canal ~ "canal",borwell ~ "borwell",
      ramthal ~ "ramthal",rain ~ "rain",TRUE ~ NA_character_
    ),
    source_canal = case_when(
      canal ~ "canal",borwell ~ "borwell", ramthal ~ "ramthal",
      pond ~ "pond_Owell", rain ~ "rain", TRUE ~ NA_character_
    )) %>%
  select(hh_id, source_rank1, source_ramthal,source_borwell, source_canal, source_pond
  )






# # # [endline_plots_revenue]  ----------------------------------------------------


# Revenue by season, plot and crop   | former a_plots_revenue
endline_plots_revenue <- rmtl_srvy22 %>%
  select(hh_id, matches("^l78_reven_(prev|new)_")) %>%
  pivot_longer(
    -hh_id,
    names_to = c("prevnew", "season", "plot_num", "crop_num"),
    names_pattern = "^l78_reven_(prev|new)_(kha|rab|KHA22)_([0-9]+)_([0-9]+)$",
    values_to = "plotRevenue"
  ) %>%
  filter(plotRevenue > 0) %>%
  mutate(
    plot_num = as.integer(plot_num) + if_else(prevnew == "new", 10L, 0L),
    plotID = sprintf("plot_%02d", plot_num),
    cropReve = paste0("cropReve_", crop_num),
    plot_crop = paste0(sprintf("%02d", plot_num), "_", crop_num),
    season = recode(season, "rab" = "rabi")
  ) %>%
  select(hh_id, season, plotID, cropReve, plotRevenue, plot_crop)





# [plots_crop_2022] ----
# L39a	Crop-Plot-Season 21-22
# L39a	Crop-Plot-Season	kharif 2022 # Rabi 2021/2022 # Kharif 2021

# Step 1: Extract all numeric crops (prev + new combined)
regular_crops <- rmtl_srvy22 %>%
  select(hh_id, matches("^l39_(prev|new)_\\d+_\\d+_\\d+$")) %>%
  pivot_longer(-hh_id,
               names_to = c("type", "season", "crop_code", "plot_num"),
               names_pattern = "^l39_(prev|new)_(\\d+)_(\\d+)_(\\d+)$",
               values_to = "val",values_drop_na = TRUE
  ) %>% filter(val > 0) %>% select(-val)

# Step 2: Extract all text "other" crops (prev + new combined)
other_crops <- rmtl_srvy22 %>%
  select(hh_id, matches("^l39_(prev|new)_\\d+_other_\\d+")) %>%
  pivot_longer( -hh_id,
                names_to = c("type", "season", "crop_text", "plot_num"),
                names_pattern = "^l39_(prev|new)_(\\d+)_(other)_(\\d+)",
                values_to = "raw_text",values_drop_na = TRUE
  ) %>% filter(raw_text != "") %>%
  mutate(crop_code = case_match(
    raw_text,
    c("Ajwain", "Ajjawain")   ~ "99",
    "Cucumber"~ "90", "Coriander seeds"~ "96",
    "Fodder for Cattle"~ "91", "mulberry leaves"~ "92",
    "Neem tree"~ "93", "palm tree"~ "94",
    "Sandal and Neem trees" ~ "95",.default = raw_text)
  ) %>% select(hh_id, type, season, crop_code, plot_num)

# Step 3: Combine, format IDs and seasons, and join metadata
plots_crop_2022 <- bind_rows(regular_crops, other_crops) %>%
  mutate(
    crop_code = as.integer(crop_code),
    plot_num  = as.integer(plot_num) + if_else(type == "new", 10L, 0L),
    plotID    = sprintf("plot_%02d", plot_num),
    season    = 
      case_match( season,"1" ~ "kharif_2021", "2" ~ "rabi_2021_22","3" ~ "kharif_2022")
  ) %>% left_join(list_crop, by = "crop_code") %>%
  mutate(crop_num    = row_number(),
         crop_number = paste0("crop", crop_num),
         plot_crop   = sprintf("%02d_%d", plot_num, crop_num),
         .by = c(hh_id, season, plotID)
  ) %>%
  left_join(endline_plots_size %>% select(hh_id, plotID, acres), by = c("hh_id", "plotID")) %>%
  select(hh_id, season, plotID, crop_common, crop_name, crop_number, plot_crop, acres)





# [literacy22] literacy rates ----
# Share of literate household members
literacy22=  
  rmtl_srvy22 %>% select(hh_id,starts_with("r7" ) ) %>% 
  pivot_longer(!hh_id, names_to = "id_member", values_to = "literate") %>% 
  group_by(hh_id) %>% 
  summarise(literacy_rates=mean(literate,na.rm=T)) %>% 
  mutate(literacy_rates = ifelse(literacy_rates <= 0,NA,literacy_rates)) # transfer NaN to NA


# [edu_level_2nd_gen_22] Second-generation educational attainment ----
# Average education level (r8) for second-generation household members.
edu_level_2nd_gen_22 <- 
  rmtl_srvy22 %>% select(hh_id) %>% left_join(
    rmtl_srvy22 %>% select(hh_id, starts_with("r6_"), starts_with("r8_"), -ends_with("_bin"), -contains("new")) %>%
      pivot_longer( -hh_id,
                    names_to = c(".value", "id_member"),
                    names_pattern = "^(r6|r8)_(\\d{1,2})"
      ) %>% filter(r6 %in% c(3, 9, 11:13)) %>%
      group_by(hh_id) %>%
      summarise(edu_gen2 = mean(r8, na.rm = TRUE), .groups = "drop") %>%
      mutate(edu_gen2 = ifelse(edu_gen2 < 0, NA, edu_gen2)), by = "hh_id"
  ) %>% arrange(hh_id)


# Private school enrollment [edu_private_22----
# Binary indicator equal to 1 if any household member attends a private school, 0 if only public, NA otherwise.
edu_private_22 = 
  rmtl_srvy22 %>% select(hh_id,starts_with("r11" ) ) %>% 
  pivot_longer( !hh_id, names_to = "id_member", values_to = "institut")%>% 
  mutate(institut = ifelse(is.na (institut),0,institut), Private =ifelse(institut==2,1,0), public=ifelse(institut==1,1,0)) %>%
  group_by(hh_id) %>% 
  summarise(n_Private =sum(Private ), n_public=sum(public)) %>% 
  mutate(private_school = ifelse(n_Private  > 0, 1, ifelse(n_public > 0, 0, NA))) %>% 
  select(hh_id,private_school)

# Work migration n [migrants_work_22] ----
# Number of household members engaged in seasonal or permanent work migration.

# Seasonal work migration
# # Count of seasonal migrants by primary work location past 2 years (rc3).
# # Non-migrant (0): 1 = Home village; 2 = Other village; 3 = Urban center within district
# # Migrant (1): 4 = Urban center outside district; 5 = Other destination
# Permanent work migration
# # Count of permanent migrants whose primary reason for departure was work (r39).
# # Coded 1 if moved for employment (1); 0 if marriage (2), education (3), or other responses
migrants_work_22 <- rmtl_srvy22 %>% 
  transmute(hh_id,migrants_work_seasonal = rowSums(
    across(starts_with("rc3"), ~ !is.na(.x) & .x %in% c(4, 5)),
    na.rm = T),
    migrants_work_permanent = rowSums(
      across(c(starts_with("r39"), -contains("other")), ~ !is.na(.x) & .x == 1),
      na.rm = T))


# Off-Farm work  [df_work_offFarm_22]      ----
# Share of household members whose main income activity past 2 years was off-farm (rc1).
# Coded 1 if activity in 9:12 (salaried, business, non-ag labor); 0 otherwise
df_work_offFarm_22 <- rmtl_srvy22 %>%
  select(hh_id, matches("^rc1_[^_]+_[^_]+$")) %>%
  pivot_longer(-hh_id,
               names_to = c("ans", "hhm"), names_pattern = "^rc1_([^_]+)_([^_]+)$",
               values_to = "val", values_drop_na = TRUE
  ) %>%
  group_by(hh_id, hhm) %>%
  summarise(works_off_farm = as.integer(any(ans %in% as.character(9:12) & val == 1)),
            .groups = "drop_last") %>%
  summarise( offFarm_work_pct = mean(works_off_farm),.groups = "drop")


# Gender Off-Farm work [df_work_gender_22] ----
# Share of household members who are women engaged in off-farm work.
# Off-farm defined as activities in 9:12 (rc1); gender 2 indicates female (r4)
df_work_gender_22 <- rmtl_srvy22 %>% 
  select(hh_id, matches("^rc1_[^_]+_[^_]+$")) %>% 
  pivot_longer(-hh_id,
               names_to = c("ans", "hhm"),names_pattern = "^rc1_([^_]+)_([^_]+)$",
               values_to = "val",values_drop_na = T) %>% 
  summarise(off_farm = any(ans %in% as.character(9:12) & val == 1), .by = c(hh_id, hhm)) %>% 
  left_join(rmtl_srvy22 %>% 
              select(hh_id, starts_with("r4_hh_gender_")) %>% 
              pivot_longer(-hh_id,
                           names_to = "hhm",names_prefix = "r4_hh_gender_",
                           values_to = "gender",values_drop_na = T),by = c("hh_id", "hhm")
  ) %>% filter(any(gender == 2, na.rm = TRUE), .by = hh_id) %>% 
  summarise(woman_offFarmwork_pct = mean(gender == 2 & off_farm, na.rm = TRUE), .by = hh_id)


# crop_acre_drip     ----
crop_acre_drip <-  plots_crop_2022 %>%
  filter(season != "kharif_2022") %>%
  group_by(hh_id, season, plotID) %>% mutate(n=n())%>% ungroup() %>% 
  mutate(acre_crop=acres/n) %>% 
  select(hh_id, season,plot_crop,crop_common, acre_crop ) %>% 
  left_join(endline_irri_rain_method %>% 
              select(plot_crop,season,hh_id,irri_method) ) %>% 
  mutate(acre_drip_22=ifelse(irri_method=="drip",acre_crop ,0)) %>% 
  summarise(acre_drip_22=sum(acre_drip_22),.by = c(hh_id, crop_common))

# crop_acre_22       ----
crop_acre_22 <-
  plots_crop_2022 %>%
  filter(season != "kharif_2022") %>% 
  mutate(season=ifelse(season=="rabi_2021_22","Rabi","Kharif")
  ) %>% 
  group_by(hh_id, season, plotID) %>% mutate(n=n())%>% ungroup() %>% 
  mutate(acre_crop=acres/n
  ) %>% 
  group_by(hh_id,crop_common) %>% 
  summarise(acre_crop_22 = sum(acre_crop),.groups="drop") 


# crop_acre_drip_22  ----
crop_acre_drip_22 <-
  crop_acre_22 %>% left_join(crop_acre_drip) %>% 
  group_by(hh_id) %>% 
  summarise(acre_crop_22 = sum(acre_crop_22  ),
            drip_acre = sum(acre_drip_22),.groups="drop") %>% 
  mutate(drip_pct =drip_acre / acre_crop_22
  ) %>% select(-acre_crop_22) %>% 
  pivot_longer(-hh_id,names_to = "drip_var",values_to = "drip_22")

# [df_tableB_1 ] Acre crop by Season      ----

#  
df_tableB_1 <- plots_crop_2022 %>%
  filter(season != "kharif_2022") %>% 
  mutate(season=ifelse(season=="rabi_2021_22","Rabi","Kharif"))  %>% 
  group_by(hh_id, season, plotID) %>% mutate(n=n())%>% ungroup() %>% mutate(acre_crop=acres/n) %>% 
  group_by(season,hh_id,crop_common) %>% 
  summarise(acre_crop = sum(acre_crop,na.rm = T ),.groups="drop"
  )

# [df_tableB_22] Acre crop type by Season ----
df_tableB_22 <- df_tableB_1 |> 
  mutate(crop_type = case_when( crop_common %in% c(
    "Chillies","Onions","Sunflower","Oilseeds", "Sugarcane","Wheat", "Horticulture","Vegetables"
  ) ~ "WaterIntensive_acre", TRUE ~ "Rainfed_acre")
  ) %>% 
  summarise(val_22 = sum(acre_crop),.by = c(season, hh_id, crop_type)
  ) %>% 
  mutate(vars = paste(crop_type, season, sep = "_")) %>% 
  select(hh_id, vars, val_22) %>% 
  complete(hh_id, vars, fill = list(val_22 = 0))


# [df_tableC_22] GCA ACRE crop type       ----
df_tableC_22=  df_tableB_22|> mutate(vars = str_remove(vars, "_Kharif|_Rabi")) |> 
  summarise(val_22 = sum(val_22,na.rm = T),.by = c(hh_id,vars))


# [df_tableD_22] % of HH by crop type     ----
# Construct binary adoption indicators (1 if acreage > 0, 0 otherwise).
df_tableD_22 <- df_tableC_22 |> 
  mutate(vars = sub("acre", "adopted", vars),val_22 = +(val_22 != 0))


# df_income_NonCrop_22 ----
df_income_NonCrop_22 <- 
  rmtl_srvy22 %>% 
  select(hh_id, f1_amt, f2_amt,f3_1_amt, f4_amt, f5_amt, f6_amt, f7_amt, f9_amt, f10_amt, f11_amt 
  ) %>% pivot_longer(-hh_id ,
                     names_to = "income_type_f", values_to = "income22") %>% 
  mutate(income22 = ifelse(income22 == -999,0,income22),
         income_type = ifelse(income_type_f %in% c("f1_amt","f2_amt","f9_amt"),
                              "k_income_assistance","k_income_independent" )) %>% 
  group_by(hh_id, income_type ) %>% 
  summarise(income_NonCrop = sum(income22,na.rm = T)/1000,.groups = "drop")


# df_inputs_type_22 ----
# L70		irrigation equipment
# L71		Mechanization
# L72		Fuel
# L73		Labor

land_cult_2022 <- 
  plots_crop_2022 %>% 
  left_join(endline_plots_size) %>% 
  select(hh_id, season, plotID, acres) %>% distinct()  %>% 
  group_by(hh_id,season) %>% summarise(acres=sum(acres,na.rm = T),.groups = "drop") %>% 
  filter(season != "kharif_2022") %>% 
  group_by(hh_id) %>% summarise(cult_acre_22=sum(acres,na.rm = T),.groups = "drop")

df_inputs_type_22 <- 
  rmtl_srvy22 %>% 
  select(hh_id, contains ("l70"),contains ("l71"),# contains ("l72"),
         contains ("l73")) %>% 
  pivot_longer(-hh_id,names_to = "observation",values_to = "inputs_Rs" ) %>% 
  separate(observation, into = c("inputs", "season"), sep = "_") %>% 
  filter(season != "KHA22") %>%
  mutate(inputs = case_match(inputs,
                             "l70" ~ "input_irrigation",
                             "l71" ~ "input_mechanization",
                             "l73" ~ "input_labor",
                             .default = inputs
  )) %>%
  group_by(hh_id,inputs ) %>% 
  summarise(inputs_Rs = sum(inputs_Rs,na.rm = T),.groups = "drop"
  ) %>% 
  left_join(land_cult_2022) %>% 
  mutate(inputs_Rs = ifelse(inputs_Rs < 0, NA, inputs_Rs)) %>% 
  group_by(hh_id) %>%
  mutate(new_condition = sum(inputs_Rs, na.rm = TRUE)) %>%
  ungroup() %>% 
  mutate(inputs_Rs = ifelse(new_condition == 0, NA, inputs_Rs))%>% 
  mutate(val_22 = inputs_Rs/cult_acre_22/1000) %>% 
  rename(vars=inputs ) %>% 
  select(hh_id, vars, val_22)

# Income from farming [df_revenue_22]   ----

df_revenue_22 <- 
  endline_plots_revenue %>% group_by(season,hh_id,plotID) %>% 
  summarise(plotRevenue=sum(plotRevenue,na.rm = T),.groups="drop") %>% 
  filter(season !="KHA22") %>% 
  group_by(hh_id) %>% summarise(revenue22=sum(plotRevenue,na.rm = T)/1000)



# [labor_days_22] Total Annual Field Work Days  ----
labor_days_22 <-
  rmtl_srvy22 %>% 
  select(hh_id, starts_with("l76")) %>% 
  select(!where(is.character)) %>% 
  pivot_longer(cols = -hh_id,names_to = "season",values_to = "days_22") %>% 
  filter(!is.na(days_22)) %>% 
  mutate(
    season = stringr::str_remove(season, "_hh.*"),
    season = stringr::str_replace(season, "l76_[a-zA-Z_]+(?=[0-9])", "season_")
  ) %>% 
  filter(season != "season_3") %>% 
  group_by(hh_id) %>% 
  summarise(labor_days_total = sum(days_22, na.rm = TRUE),.groups = "drop") %>%
  pivot_longer(cols = -hh_id,names_to = "vars",values_to = "val_22"
  )


# ============================================================
# GENERAL | COMBINED Data Frames
# ============================================================


# [irrigation_BL_to_22] Irrigation Methods by Household and Year |  ----
# Irrigation adoption by method over the study period: baseline 2016 - endline 2022 (binary indicators)

## Years 2021-2022 ----
# Database: 2022 Endline survey

priority <- c("drip", "flood", "sprinkler", "rain")

ir_methods_2021_2022 <- endline_irri_rain_method %>%
  mutate(irri_method = case_match(irri_method, c("furrows", "hose") ~ "flood",.default = irri_method
  ),irri_method = factor(irri_method, levels = priority)
  ) %>%
  arrange(hh_id, irri_method) %>%
  group_by(hh_id) %>% slice(1) %>%
  rename(ir_method_2021_2022 = irri_method) %>%
  select(hh_id, ir_method_2021_2022) %>%
  ungroup()

irrigation_2021_22 <- endline_irri_rain_method %>%
  distinct(hh_id, season, irri_method) %>%
  mutate(
    is_drip  = irri_method == "drip",
    is_flood = irri_method %in% c("flood", "furrows", "hose"),
    is_irri  = irri_method != "rain",
    s_2021   = season %in% c("kharif_2021", "rabi_2021_22"),
    s_2022   = season %in% c("kharif_2022", "rabi_2021_22")
  ) %>%
  group_by(hh_id) %>%
  summarise(
    drip_use_2021    = as.integer(any(is_drip & s_2021)),
    drip_use_2022    = as.integer(any(is_drip & s_2022)),
    drip_use_2021_22 = as.integer(any(is_drip)),
    flood_use_2021    = as.integer(any(is_flood & s_2021)),
    flood_use_2022    = as.integer(any(is_flood & s_2022)),
    flood_use_2021_22 = as.integer(any(is_flood)),
    ir_use_2021    = as.integer(any(is_irri & s_2021)),
    ir_use_2022    = as.integer(any(is_irri & s_2022)),
    ir_use_2021_22 = as.integer(any(is_irri)),.groups = "drop"
  )  %>% left_join(ir_methods_2021_2022 ) 

## Years 2018-2020 ----
# Database: 2022 Endline survey

# Inspect original survey value labels to verify numeric coding of irrigation methods
attr(rmtl_srvy22$l48a_y_18_1, "labels")

irrigation_2018_2020 <- rmtl_srvy22 %>%
  select(hh_id, starts_with("l48a_y"), -contains("other")) %>%
  pivot_longer(
    cols = -hh_id,
    names_to = "observation",
    values_to = "irri_method"
  ) %>%
  separate(observation, into = c("L48a", "y", "year_ir", "crop15"), sep = "_") %>%
  mutate(
    year_ir   = as.numeric(year_ir) + 2000,
    irri_code = as.numeric(irri_method)
  ) %>%
  group_by(hh_id, year_ir) %>%
  summarise(
    # Primary method hierarchy: drip (3) > flood (1, 2, 6) > sprinkler (4) > rain
    ir_method = case_when(
      any(irri_code == 3, na.rm = TRUE)          ~ "drip",
      any(irri_code %in% c(1, 2, 6), na.rm = TRUE) ~ "flood",
      any(irri_code == 4, na.rm = TRUE)          ~ "sprinkler",
      TRUE                                       ~ "rain"
    ),
    drip_use  = as.integer(any(irri_code == 3, na.rm = TRUE)),
    flood_use = as.integer(any(irri_code %in% c(1, 2, 6), na.rm = TRUE)),
    ir_use    = as.integer(any(irri_code %in% c(1, 2, 3, 4, 6), na.rm = TRUE)),
    .groups   = "drop"
  ) %>%
  pivot_wider(
    names_from = year_ir,
    values_from = c(ir_method, drip_use, flood_use, ir_use),
    names_glue = "{.value}_{year_ir}"
  )

## Year 2017 ----
# Database: 2018 MIDline survey
# irri_method:  1 Flood | 2 Furrows | 3 Drip | 4 Sprinkler | 5 Manual | 6 Hose |
irrigation_2017 <- 
  ml18_irri_methods %>% 
  rename(ir_method_2017=irri_method  ) %>%
  mutate(
    drip_use_2017=ifelse(irri %in% c(3,32),1,0),
    flood_use_2017  =ifelse(irri %in% c(1,2,5,6),1,0),
    ir_use_2017 = ifelse(irri %in% c(1:6,24,32),1,0)
  ) 

## Year Baseline 2016 ----
# Database: 2016 Baseline survey

priority <- c("drip", "flood", "sprinkler", "rain")

irrigation_BL <- BL_2015_16_crop_IRsource_IRmethod %>%
  select(hh_id, irri_method) %>%
  mutate(
    irri_clean = tolower(irri_method),
    irri_clean = case_match( irri_clean, c("manual", NA) ~ "flood",.default = irri_clean),
    irri_clean = factor(irri_clean, levels = priority)
  ) %>%
  arrange(hh_id, irri_clean) %>%
  group_by(hh_id) %>% slice(1) %>%
  rename(ir_method_BL = irri_clean) %>%
  mutate(
    drip_use_BL  = as.integer(ir_method_BL == "drip"),
    flood_use_BL = as.integer(ir_method_BL == "flood"),
    ir_use_BL    = as.integer(ir_method_BL != "rain")
  ) %>%
  select(hh_id, ir_method_BL, drip_use_BL, flood_use_BL, ir_use_BL) %>%
  ungroup()


## Merge DFs  ----

# Merge all periods and compute aggregate indicators across years
irrigation_BL_to_22 <- list(
  irrigation_2021_22,
  irrigation_2018_2020,
  irrigation_2017,
  irrigation_BL
) %>%
  purrr::reduce(full_join, by = "hh_id") %>%
  mutate(
    # 1 if used in ANY period, 0 otherwise (treats NA as FALSE)
    flood_use_6y = as.integer(if_any(starts_with("flood_use"), ~ .x == 1 & !is.na(.x))),
    drip_use  = as.integer(if_any(starts_with("drip_use"),  ~ .x == 1 & !is.na(.x))),
    ir_use_6y = as.integer(if_any(starts_with("ir_use"),    ~ .x == 1 & !is.na(.x)))
  ) %>% 
  left_join(rmtl_srvy22 %>% select(mm5,hh_id)) %>%
  mutate(drip_use_6y = case_when( 
    drip_use == 1 | mm5 == 1 ~ 1L,
    is.na(drip_use) & is.na(mm5) ~ NA_integer_, T ~ 0L
  ))


# [rmtl_cntrl_vars] Control variables ----
### Control variables: building the data frame for analysis

## The treatment variable (in_project = 1) and project areas
df_bl_00 <- rmtl_16_18_22_sample |> select(hh_id, in_project, cardinal_direction)

## Plot distance from the project boundary – positive values for 'inside', negative values for 'outside'.
df_bl_01 <- ramthal_distance_boundary_outlets_plots |> mutate(dist_Km_boundary = round(dist_Km_boundary, digits = 10),
                                                              dist_to_boundary_m = round(dist_to_boundary_m, digits = 10))

## hh haed_age. gender, education level [1-6 index]
df_bl_02 <- hh_head_bl |> select(hh_id, hh_head_age, hh_head_gender, hh_head_edu_level )

df_bl_12 <- hh_members_bl |> summarise(literate_hh_pct=mean(literate,na.rm=T),.by = hh_id)

## Total acre  +  housing type: 1 Kutcha House, 2 Semi Pucca House, 3 Pucca House 
quantile(rmtl_baseline2016$D2, 0.995, na.rm = TRUE)
df_bl_03 <-  rmtl_baseline2016 %>%
  transmute(hh_id,
            housing_str321 = ifelse(B1 == 1, 3, ifelse(B1 == 3, 1, 2)),
            total_acre16   = D2,
            total_acre16   = if_else(total_acre16 > quantile(total_acre16, 0.998, na.rm = TRUE),
                                     NA_real_, total_acre16))

## job_income_sourceS: Salaried job or Casual work or daily labor by current household members
#  govPnsin_scheme: Government pension or scheme
#  rent_property:Rent/lease of property or land (land, house, vehicle, electronic appliances, tractor, etc.)
df_bl_04 <- rmtl_baseline2016 %>%
  select(hh_id, F5_source, F6_source, F7_source, F9_source, F10_source, F11_source) %>%
  mutate(across(-hh_id, ~ replace(.x, .x == 2, 0))) %>%
  transmute(hh_id,
            job_income_sourceS = F5_source + F6_source + F7_source + F11_source,
            govPnsin_scheme    = F9_source,
            rent_property      = F10_source)

## Asset ownership – binary variable: livestock_dairy, Bullock, Tractor, Plough, Thresher, Seed_drill, Motorcycle, Fridge
df_bl_05 <- df_bl_assets %>% mutate(across(-hh_id, ~ replace_na(.x, 0))) %>% 
  select(hh_id, livestock_dairy = livestock_dairy_dum, livestock_total, Bullock = bullocks_dum, Tractor = tractor_dum, Plough = plough_dum, Thresher = thresher_dum, Seed_drill = seed_drill_dum, Motorcycle = motorcycles_dum, Fridge = fridge_dum)

## Farmers report that they are in Ramhtal project
df_bl_06 <- rmtl_srvy22 %>% select(hh_id, im_in_project = mm2_1)


# Final data for analysis
rmtl_cntrl_vars  <- 
  list(df_bl_00, df_bl_01, df_bl_02, df_bl_12,
       df_bl_03, df_bl_04, 
       df_bl_05,df_bl_06) %>%
  reduce(left_join, by = "hh_id") |> 
  right_join(hh_2022 |> select(hh_id))|>
  mutate(hh_head_edu_level=replace_na(hh_head_edu_level, 0)
  )







# ==============================================================================
#  IMPACT ANALYSIS  Merging Endline & Baseline Datasets ----
# ==============================================================================

# Data Frames for Impact Analysis


# Input Data Frames: df_tableB_22 | df_tableBbl | df_tableC_22 | df_tableC_bl 
# # # # df_tableD_22 | df_tableD_bl | df_revenue_22 | df_income_f3_bl 
# # # # land_holding_bl | rmtl_cntrl_vars | df_income_NonCrop_22 | 
# # # # df_income_NonCrop_bl | df_inputs_type_22 | df_inputs_type_bl | 
# # # # labor_days_22 | labor_days_BL | rmtl_srvy22 | df_bl_assets | 
# # # # endline_plots_size | literacy22 | edu_level_2nd_gen_22 | 
# # # # edu_private_22 | migrants_work_22 | df_work_offFarm_22 | 
# # # # df_work_gender_22 | literacy15 | edu_level_2nd_gen_15 | 
# # # # edu_private_15 | migrants_work_bl | df_work_offFarm_bl | 
# # # # df_work_gender_bl | irrigation_BL_to_22 | crop_acre_drip_22 | 
# # # # crop_acre_drip_BL | endline_source_irri | bl13_source_irrigate


library(dplyr)
library(tidyr)
library(haven)
library(purrr)
library(tibble)


#  DF [Impact_Agriculture]         ----

# [df_tableB] SEASONAL ACRE crop type by Season ----
df_tableB <- left_join(df_tableB_22, df_tableBbl)

# [df_tableC] GCA ACRE crop type -----
df_tableC <- df_tableC_22 |> left_join(df_tableC_bl) |> mutate(val_bl = replace_na(val_bl, 0))

# [df_tableD] % of HH by crop type -----
df_tableD <- df_tableD_22 |> left_join(df_tableD_bl) |> mutate(val_bl = replace_na(val_bl, 0))

### Merging dataframes of agricultural metrics- Trim top 0.5 percentile of values within each variable to reduce outlier influence.
df_tableA_995 <- df_tableC %>% rbind(df_tableB) %>%
  group_by(vars) %>%
  mutate(val_bl = ifelse(val_bl > quantile(val_bl, 0.995, na.rm = TRUE), NA, val_bl),
         val_22 = ifelse(val_22 > quantile(val_22, 0.995, na.rm = TRUE), NA, val_22)
  ) %>% ungroup()

Impact_Agriculture <- bind_rows(df_tableA_995, df_tableD)


#  DF [Impact_Economic]            ----

### [df_return_invest]  Farming Income per Household/Acre  ----

bv_revenue_income_22bl <- 
  df_revenue_22 %>%                  # Endline income from farming 
  left_join(df_income_f3_bl) %>% # Baseline income from farming 
  left_join(land_holding_bl) %>% 
  left_join(rmtl_cntrl_vars %>% select(hh_id,total_acre16)) %>% 
  mutate(reve_acre_22= revenue22/total_acre16,reve_acre_bl=income_bl/hh_acre_bl)

df_return_invest <- 
  bv_revenue_income_22bl %>% 
  select(hh_id,income_bl, revenue22, reve_acre_bl, reve_acre_22) %>% 
  rename(income_22=revenue22,
         revenue_per_acre_22=reve_acre_22,
         revenue_per_acre_bl=reve_acre_bl) %>%
  pivot_longer(
    cols = -hh_id,
    names_to = c("economic_vars", ".value"),
    names_sep = "_(?=[^_]+$)"
  ) %>% rename(val_22 = `22`, val_bl = bl) |> 
  mutate(economic_vars=if_else(economic_vars=="income","Farming_income",economic_vars))





### [df_income_NonCrop] Non-Farming Income                ----
df_income_NonCrop <- 
  df_income_NonCrop_22 %>% rename(vars=income_type, val_22= income_NonCrop) %>%
  left_join(df_income_NonCrop_bl %>% rename(vars=income_type, val_bl= income_NonCrop) 
  )

### [df_inputs]  Farming Inputs per Acre                   ----
df_inputs <- df_inputs_type_22 %>% left_join(df_inputs_type_bl)

### [df_labor_days]  Total Annual Field Work Days          ----
df_labor_days <- labor_days_22 %>% left_join(labor_days_BL) 

### Merging dataframes     ----
### Trim top 0.5 percentile of values within each variable to reduce outlier influence.
Economic_clean_995 <- 
  df_return_invest %>% rename(vars=economic_vars) %>% 
  rbind(df_income_NonCrop) %>% 
  rbind(df_inputs) %>%
  group_by(vars) %>% 
  mutate(val_bl = ifelse(val_bl > quantile(val_bl, 0.995, na.rm = TRUE), NA, val_bl),
         val_22 = ifelse(val_22 > quantile(val_22, 0.995, na.rm = TRUE), NA, val_22)
  ) %>% ungroup()

Economic_clean_99 <- df_labor_days %>% 
  mutate(val_bl = ifelse(val_bl > quantile(val_bl, 0.99, na.rm = TRUE), NA, val_bl),
         val_22 = ifelse(val_22 > quantile(val_22, 0.99, na.rm = TRUE), NA, val_22)
  ) %>% ungroup()

### [Impact_Economic] Combine outcomes into a single dataset.
Impact_Economic <-
  Economic_clean_995 %>% 
  rbind(Economic_clean_99) 


#  DF [df_assets] Household asset ownership - % of HH     ----


# --- 1. Endline: 
df_22 <- rmtl_srvy22 %>% select(hh_id,e6,e7,e8,e9,e10,e12,e13,e14,e17,e18,e19)
df_22[, 6:11] <- +(df_22[, 6:11] >= 1)
df_22$Livestock_n <- rowSums(df_22[, c( "e6","e7","e8","e9")], na.rm = TRUE)
df_22$Farm_equipments <- rowSums(df_22[, c("e13","e14", "e10", "e12")] > 0, na.rm = TRUE)
df_assets22 <- df_22 %>% 
  select(-c(e6:e9)) %>% 
  pivot_longer(-hh_id ,names_to = "vars",values_to = "val_22") %>% 
  mutate(vars = case_match( 
    vars, "e10" ~ "Tractor", "e12" ~ "Thresher", "e13" ~ "Seed_drill", 
    "e14" ~ "JCB", "e17" ~ "Car", "e18" ~ "Fridge", "e19" ~ "Television",
    .default = vars))

# --- 2. Baseline:
df_assets15 <- df_bl_assets %>%  
  transmute(hh_id, 
            Tractor=tractor_dum, Thresher=thresher_dum, Seed_drill=seed_drill_dum, JCB=jcb_dum,
            Car=car_dum, Fridge=fridge_dum, Television=tv_dum,
            Farm_equipments=machinery_total, Livestock_n=livestock_total) %>%  
  pivot_longer(-hh_id ,names_to = "vars",values_to = "val_bl")


# --- 3. Aggregate land holdings for baseline and endline.
df_land_holding <- 
  endline_plots_size %>% filter(!plotStatus %in% c("1","6")) %>% 
  group_by(hh_id) %>% 
  summarise(val_22=sum(acres,na.rm = T)) %>% 
  mutate(vars= "land_holding" ) %>% 
  select(hh_id, vars, val_22) %>% 
  left_join(rmtl_cntrl_vars) %>% rename(val_bl=total_acre16 ) %>% 
  select(hh_id, vars, val_22, val_bl) %>% 
  mutate(val_22 = ifelse(vars == "land_holding" & val_22 > 39, NA, val_22)) 

# --- 4.  Combine outcomes into a single dataset.
df_assets <- df_assets22 %>% inner_join(df_assets15) %>% rbind(df_land_holding)

#  DF [Impact_Social]              ----


# Merging baseline and endline rounds
# Endline:
df_social_22 <- 
  literacy22 %>% 
  left_join(edu_level_2nd_gen_22) %>%
  left_join(edu_private_22) %>%
  left_join(migrants_work_22) %>%
  left_join(df_work_offFarm_22) %>%
  left_join(df_work_gender_22) %>% 
  pivot_longer(-hh_id,names_to = "vars", values_to = "val_22")

# Baseline:
df_social_bl <- 
  literacy15 %>% 
  left_join(edu_level_2nd_gen_15) %>%
  left_join(edu_private_15) %>%
  left_join(migrants_work_bl) %>%
  left_join(df_work_offFarm_bl) %>%
  left_join(df_work_gender_bl) %>% 
  pivot_longer(-hh_id, names_to = "vars", values_to = "val_bl")

# Combined panel of social indicators across both rounds
Impact_Social <- left_join(df_social_22,df_social_bl)


#  DF [df_socioeconomic_stance_22]              ----
library(dplyr)
library(tidyr)
library(haven)
library(purrr)

####  Socio-political point of view Questions
####

# Data frame for socio-political point of view Questions
df_social_views_22 <- 
  rmtl_srvy22 %>% select(hh_id, farmers_hh, starts_with("h"))

# Question H1
H1 <- df_social_views_22 %>% select(hh_id, farmers_hh,h1 ) %>% 
  group_by(farmers_hh) %>% 
  summarise(h1=mean(h1, na.rm = T) ) 

# Questio H2
H2 <- df_social_views_22 %>%
  mutate(h2_label = as_factor(h2)) %>%
  count(farmers_hh, h2_label) %>%
  group_by(farmers_hh) %>%
  mutate(pct = round(n / sum(n), 3)) %>% ungroup

# Question H3
H3 <- df_social_views_22 %>% 
  select(hh_id, farmers_hh, starts_with("h3_"),-h3__777 ) %>% 
  pivot_longer(-c(hh_id ,farmers_hh) ,names_to = "ans", values_to = "n") %>% 
  group_by(farmers_hh,ans) %>% 
  summarise(pct =mean(n),.groups = "drop" ) %>% 
  mutate(Ans = recode(ans,
                      "h3_1" = "Skill/knowledge",
                      "h3_2" = "Access to Gov. schemes",
                      "h3_3" = "Ability to get loans" , # Ability to get loans (credit)
                      "h3_4" = "Having money to invest", # Having money to invest in inputs and machinery"
                      "h3_5" = "Political connections",
                      "h3_6" = "Luck/Good fortune", # Good fortune/luck/divine grace
                      "h3_7" = "Hard work")  ) 


# Question H4
H4 <- df_social_views_22 %>% 
  select(hh_id, farmers_hh, starts_with("h4_"),-h4__777 ) %>% 
  pivot_longer(-c(hh_id ,farmers_hh) ,
               names_to = "ans", values_to = "n") %>% 
  group_by(farmers_hh,ans) %>% 
  summarise(pct =mean(n),.groups = "drop" ) %>% 
  mutate(Ans = recode(ans,
                      "h4_1" = "Skill/knowledge",
                      "h4_2" = "Access to Gov. schemes",
                      "h4_3" = "Ability to get loans" , # Ability to get loans (credit)
                      "h4_4" = "Having money to invest", # Having money to invest in inputs and machinery"
                      "h4_5" = "Political connections",
                      "h4_6" = "Luck/Good fortune", # Good fortune/luck/divine grace
                      "h4_7" = "Hard work") )

# Question H18-23
labels_df <- map_dfr(names(select(df_social_views_22, h18:h23)), function(col) {
  lbls <- attr(df_social_views_22[[col]], "labels")
  tibble(
    var = col,
    label_1 = names(lbls)[lbls == 1],
    label_10 = names(lbls)[lbls == 10]
  )
})

H18_H23 <- df_social_views_22 %>%
  select(farmers_hh, h18:h23) %>%
  mutate(across(h18:h23, ~ as.numeric(zap_missing(.x)))) %>%
  group_by(farmers_hh) %>%
  summarise(across(h18:h23, ~ round(mean(.x, na.rm = TRUE), 2)), .groups = "drop") %>%
  pivot_longer(-farmers_hh, names_to = "var", values_to = "mean") %>%
  pivot_wider(names_from = farmers_hh, values_from = mean) %>%
  left_join(labels_df, by = "var") %>%
  select(var, label_1, label_10, everything())



#  DF [df_drip_17_22]  Drip adoption rate ----

#  Drip adoption by year and all 6 years (2017–2022)
df_drip_use_Y_1to6 <- irrigation_BL_to_22 %>% select(hh_id, starts_with("drip"),-drip_use_BL) %>%pivot_longer(-hh_id, names_to = "vars", values_to = "val_22")

#  In baseline
df_drip_use_bl <- irrigation_BL_to_22 %>% select(hh_id, drip_use_BL) %>% rename(val_bl=drip_use_BL)

#  Reported project participation
df_im_in_project <- rmtl_cntrl_vars %>% select(hh_id,im_in_project) %>% pivot_longer(-hh_id, names_to = "vars", values_to = "val_22")

## Merge databases
df_drip_17_22 <- rbind(df_drip_use_Y_1to6,df_im_in_project) %>% left_join(df_drip_use_bl)


#  DF [df_drip_land_and_water_source]  Irrigated land | Water sources ----

# Irrigated land:
# Share of drip area and drip irrigated acre.
# Merge Endline and Baseline databases
df_drip_acre_pct <- 
  crop_acre_drip_22 %>% left_join(crop_acre_drip_BL) %>% 
  rename_with(~ c("hh_id", "vars", "val_22", "val_bl"))

# Water sources:
# Any source and project source (2016–2022)

# Endline: 
df_source_irri_22 <- endline_source_irri %>%
  mutate(source_ramthal= ifelse(source_ramthal=="ramthal",1,0)) %>%
  mutate(across(c(source_borwell, source_canal, source_pond), ~ if_else(.x %in% c("ramthal", "rain"), 0, 1))) |> 
  mutate(any_source = if_else(source_borwell + source_canal + source_pond > 0, 1, 0)) |> 
  select(hh_id,source_ramthal  , any_source) |> 
  pivot_longer(cols = c(source_ramthal, any_source),names_to = "vars", values_to = "val_22")

# Baseline: 
df_source_irri_BL <- 
  bl13_source_irrigate |> mutate(irri_source_5y= ifelse(is.na(irri_source_5y ),0,1)) |> 
  summarise(val_bl=sum(irri_source_5y),.by=hh_id )|> mutate(val_bl= ifelse(val_bl==0,0,1)) |> 
  mutate(vars=c("any_source"))
df_source_irri_BL = df_source_irri_BL |> bind_rows(df_source_irri_BL |> mutate(val_bl=0, vars="source_ramthal"))


# Merge Irrigated land and Water sources databases
df_drip_land_and_water_source <- 
  df_drip_acre_pct %>%
  mutate(val_22=ifelse(vars=="drip_pct" & val_22==1,NA,val_22) ) %>%
  rbind( df_source_irri_22 %>% left_join(df_source_irri_BL) )


#===============================================================================
# SUMMARY STATISTICS  ----
#===============================================================================
# Summary statistics appear several times in the paper:
#
#   1. Section - Regional Agricultural Practices
#   2. Figure - Drip irrigation and water source 2016–2022
#   3. Appendix Table - Crop Cultivation Area and Adoption Rates
#
#...............................................................................
#   Section: Regional Agricultural Practices   ----
#...........................................................................----
# Summary data frames: baseline indicators (one data frame per indicator group)
# Below are the data frames that compose df_summaries

# Input Data Frames: df_tableBbl | df_tableC_bl | df_tableD_bl | df_tableBbl_1 
#                    irrigation_BL_to_22 | water_source_bl | df_bl_assets 
#                    df_income_f3_bl | land_holding_bl | df_income_NonCrop_bl | df_income_f12_bl


library(dplyr)
library(tidyr)
library(stringr)
library(tibble)
library(tidyverse)

# Ave. acre land cultivated per hh in Rabi and Kharif
df_summary1_acres_per_hh_season <- df_tableBbl %>%
  mutate(vars = str_remove(vars, "^[^_]+_[^_]+_")) %>%
  group_by(hh_id, vars) %>%
  summarise(val_bl = sum(val_bl, na.rm = TRUE), .groups = "drop") %>%
  group_by(vars) %>%
  summarise(mean_acre = mean(val_bl, na.rm = TRUE), .groups = "drop")

# % of gross cultivated area by crop category
df_summary2_GCA_share_by_crop  <- df_tableC_bl %>% group_by(vars) %>%
  summarise(val_bl = sum(val_bl, na.rm = TRUE), .groups = "drop") |> 
  mutate(pct_cultivated_acre_crop_type = val_bl/ sum(df_tableC_bl$val_bl, na.rm = TRUE) )

# % of households growing "target crops"
df_summary3_pct_hh_target_crops <- df_tableD_bl %>% group_by(vars) %>% summarise(mean_val_bl = mean(val_bl, na.rm = TRUE), .groups = "drop")

# Total cultivated area per season
season_totals <- df_tableBbl_1 %>% group_by(season) %>% summarise(season_total_acres = sum(acre_crop, na.rm = TRUE))

df_summary4_CROP_season_land_pct_AND_hh_grow_pct <- df_tableBbl_1 %>%
  group_by(season, crop_common) %>%
  summarise(total_acres = sum(acre_crop, na.rm = TRUE),
            total_farmers = n_distinct(hh_id),
            farmer_participation_pct = (total_farmers / n_distinct(df_tableBbl$hh_id)),
            .groups = "drop") %>%
  left_join(season_totals, by = "season") %>%
  mutate(pct_of_season_land = (total_acres / season_total_acres) ) %>%
  group_by(crop_common) %>%
  slice_max(total_farmers, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(season ,crop_common, pct_of_season_land) %>% 
  filter(crop_common %in% c("Bengal_gram", "Sorghum_jowar", "Greengram", "Toor", "Sunflower", "Oilseeds"))

# Households using flood or drip irrigation
df_summary5_drip_OR_flood_irrigation_hh_share <- 
  irrigation_BL_to_22 |> summarise(mean(drip_use_BL,na.rm=T), mean(flood_use_BL,na.rm=T))

# Water source for irrigation
df_summary6_water_source_hh_share <- water_source_bl |> summarise(
  Canal=mean(water_source_Canal ,na.rm=T), 
  Openwell=mean(water_source_Openwell ,na.rm=T), 
  Surface_water= mean(water_source_River_Pond_Lake ,na.rm=T),
  Borewell= mean(water_source_Borewell ,na.rm=T))

# hh owning assets 
df_summary7_asset_own_hh_share <- df_bl_assets %>%
  summarise(across(c(traction_dum, tractor_dum, bullocks_dum, livestock_dum, machinery_dum), ~ mean(.x, na.rm = TRUE)))

# Average annual household agricultural income: per HH and per acre
df_summary8_farming_incom <- df_income_f3_bl %>%
  left_join(land_holding_bl) %>%  transmute(hh_id,HH_farming_incom=income_bl, farming_incom_per_acre=income_bl/hh_acre_bl) %>% 
  pivot_longer(-hh_id, names_to = "vars",values_to = "val_bl")%>%
  group_by(vars) %>%
  mutate( val_bl = ifelse(val_bl > quantile(val_bl, 0.995, na.rm = TRUE), NA, val_bl)) |> 
  group_by(vars) |> summarise(`mean_Rs.`=mean(val_bl,na.rm=T)*1000)

# Farms relying exclusively on agricultural revenue OR depending on off-farm income
df_summary9_income_source_type <- 
  df_income_NonCrop_bl |>
  mutate(val_bl = as.numeric(income_NonCrop >= 0.01)) |>
  pivot_wider(names_from = income_type, values_from = val_bl, values_fill = 0) |> 
  summarise(k_income_assistance =sum(k_income_assistance ), k_income_independent=sum(k_income_independent ),.by = hh_id) |> count(income = case_when(
    k_income_independent == 1 & k_income_assistance == 1 ~ "Both",
    k_income_independent == 1 ~ "Off-farm income",
    k_income_assistance == 1 ~ "External income sources",
    TRUE ~ "Farming only")) |>
  mutate(pct = n / sum(n))

# Average total annual household income
df_summary10_HH_total_incom <- df_income_f12_bl |> mutate( total_income_bl = ifelse(total_income_bl > quantile(total_income_bl, 0.995, na.rm = TRUE), NA, total_income_bl)) |>  
  summarise(total_hh_income=mean(total_income_bl,na.rm=T)*1000)

# # Combine the results
library(tibble)

df_summaries <- lst(
  df_summary1_acres_per_hh_season,
  df_summary2_GCA_share_by_crop,
  df_summary3_pct_hh_target_crops,
  df_summary4_CROP_season_land_pct_AND_hh_grow_pct,
  df_summary5_drip_OR_flood_irrigation_hh_share,
  df_summary6_water_source_hh_share,
  df_summary7_asset_own_hh_share,
  df_summary8_farming_incom,
  df_summary9_income_source_type,
  df_summary10_HH_total_incom
)

names(df_summaries) <- sub("^df_summary[0-9]+_", "", names(df_summaries))


#...............................................................................
#   Figure : Drip irrigation and water source 2016–2022  ----
#..........................................................................----
# 
# Input Data Frames: rmtl_srvy22 | irrigation_BL_to_22 | crop_acre_drip_22 | hh_2022
library(dplyr)
library(tidyr)
library(tibble)

ft_01 <- setNames( rmtl_srvy22 |> summarise(mean(mm4),.by = in1_out0),
                   c("Reported that infrastructure was installed on their plot", "Freq"))

ft_02 <- setNames(rmtl_srvy22 |> summarise(mean(mm2_1),.by = in1_out0),
                  c("I'm in Ramthal project", "Freq"))

ft_03 <- setNames(rmtl_srvy22 |> select(hh_id, in1_out0) |> left_join(irrigation_BL_to_22) |> 
                    summarise(Drip_freq = mean(drip_use_2021_22,na.rm=T),.by = in1_out0),
                  c("% of drip users 2021-22", "Freq"))

ft_04 <- setNames(rmtl_srvy22 |> select(hh_id, in1_out0) |> left_join(irrigation_BL_to_22) |> 
                    summarise(Flood_freq = mean(flood_use_2021_22, na.rm=T),.by = in1_out0),
                  c("% of floode users 2021-22", "Freq"))

ft_06_Percentage_of_Drip_irrigated_land_and_Acre_size <- 
  setNames(rmtl_srvy22 |> select(hh_id, in1_out0) |> 
             inner_join(crop_acre_drip_22) |> 
             summarise(vars = mean(drip_22, na.rm=T),
                       .by = c(drip_var, in1_out0)) |> 
             arrange(vars),c("vars","in_project", "Value"))

ft_05_water_source <- endline_source_irri %>%
  left_join(hh_2022, by = join_by(hh_id)) %>%
  group_by(in_project) %>%
  summarise(
    rain_rank1 = mean(source_rank1 == "rain", na.rm = TRUE),
    ramthal = mean(source_ramthal == "ramthal", na.rm = TRUE),
    borwell = mean(source_borwell == "borwell", na.rm = TRUE),
    canal = mean(source_canal == "canal", na.rm = TRUE),
    pond = mean(source_pond == "pond_Owell", na.rm = TRUE)
  )


drip_adoption <- irrigation_BL_to_22 |> select(hh_id,drip_use_2017, drip_use_2018, drip_use_2019,drip_use_2020, drip_use_2021, drip_use_2022,drip_use_6y ,drip_use)|> 
  right_join(hh_2022)

ft_8_Use_Drip_at_Least_Once <- drip_adoption |> 
  summarise(Use_drip_2017_2022 =mean(drip_use_6y , na.rm = TRUE),.by = in_project)

ft_10_Percentage_of_drip_adopters <- drip_adoption |> group_by(in_project ) |> 
  summarise(across(starts_with("drip_use_20"), ~ mean(.x, na.rm = TRUE)))

ft_11_cumulative_percent_of_adopters_by_year <- drip_adoption %>%
  mutate(ever_adopted_17_22 = rowSums(select(., starts_with("drip_use_20")), na.rm = TRUE) > 0) %>%
  filter(in_project == 1, ever_adopted_17_22) %>%
  pivot_longer(cols = starts_with("drip_use_20"), names_to = "year", values_to = "adopted"
  ) %>% arrange(hh_id, year) %>%
  group_by(hh_id) %>%
  mutate(cum_adopted = cummax(replace_na(adopted, 0))) %>%
  group_by(year) %>% 
  summarise(n_cum = sum(cum_adopted), cum_percent = round(mean(cum_adopted) * 100, 2),.groups = "drop") %>% select( year,cum_percent)


ft_12_percent_of_NEW_adopters <- drip_adoption %>% filter(in_project == 1) %>%
  pivot_longer( cols = starts_with("drip_use_20"), names_to = "year",values_to = "adopted"
  ) %>%
  mutate(adopted = replace_na(adopted, 0)) %>%
  arrange(hh_id, year) %>%
  group_by(hh_id) %>%
  mutate(is_new = as.integer(adopted == 1 & cumsum(adopted) == 1)) %>%
  group_by(year) %>%
  summarise(new_adopters_pct = round(mean(is_new) * 100, 2),.groups = "drop"
  )


Avg_total_years_of_drip_use <- rmtl_srvy22  %>%
  select(hh_id, starts_with("m20_")) %>%
  pivot_longer(-hh_id,names_to = "M20",values_to = "val") %>%
  separate(M20, into = c("var", "season", "year"), sep = "_", remove = F) %>%
  group_by(hh_id,year) %>% summarise(use=sum(val,na.rm = T)) %>%
  mutate(use=ifelse(use==2,1,use)) %>%
  summarise(drip_use_total_years=sum(use)) %>%
  count(drip_use_total_years) %>% filter(drip_use_total_years>0) %>%
  mutate(N=sum(n),pct = paste0(round(n/N*100), "%")) %>% select(drip_use_total_years, pct)

# # Combine the results
library(tibble)
drip_water_source_DFs <- 
  lst( ft_01, ft_02, ft_03, ft_04,
       ft_06_Percentage_of_Drip_irrigated_land_and_Acre_size, 
       ft_05_water_source,
       ft_8_Use_Drip_at_Least_Once,
       ft_10_Percentage_of_drip_adopters,
       ft_11_cumulative_percent_of_adopters_by_year, 
       ft_12_percent_of_NEW_adopters,
       Avg_total_years_of_drip_use
  )

#...............................................................................
#   Appendix Table:  Crop Cultivation Area and Adoption Rates  ----
#  ...............  ........................................
#
# Input Data Frames: df_tableBbl_1 | rmtl_16_18_22_sample | df_tableD_bl 
#                    df_tableB_1 | df_tableD | df_tableC


library(dplyr)
library(tidyr)
library(tibble)

##   Baseline | Reshape crop data:  ----

# Complete zero-acreage combinations across seasons and merge sample status
df_bl_cultivation <- 
  df_tableBbl_1 |> rename(val_bl = acre_crop, vars = crop_common)%>% select(-crop_type ) %>% 
  complete(season, hh_id, vars, fill = list(val_bl = 0)) %>%
  left_join(rmtl_16_18_22_sample %>% select(hh_id, in_project) )

# Count unique households: Full sample, treatment and control
n_total_BL <- n_distinct(df_bl_cultivation$hh_id)
n_out_BL   <- n_distinct(df_bl_cultivation$hh_id[df_bl_cultivation$in_project == 0])
n_in_BL    <- n_distinct(df_bl_cultivation$hh_id[df_bl_cultivation$in_project == 1])


##   Baseline | Adoption rate: By Crop            ----

# Aggregate grower adoption shares per crop
crop_adopters_summary_BL <- df_bl_cultivation |> select(-season) %>% mutate( val_bl = +(val_bl != 0)) |> distinct() %>%
  group_by(vars) %>%
  summarise( # Full sample
    num_growers_all = sum(val_bl > 0, na.rm = TRUE),
    pct_growers_all_BL = num_growers_all / n_total_BL,
    
    # Inside the project
    num_growers_IN  = sum(val_bl > 0 & in_project == 1, na.rm = TRUE),
    pct_growers_IN_BL  = num_growers_IN / n_in_BL,
    
    # Outside the project
    num_growers_OUT = sum(val_bl > 0 & in_project == 0, na.rm = TRUE),
    pct_growers_OUT_BL = num_growers_OUT / n_out_BL
  ) %>% select(vars, pct_growers_all_BL ,pct_growers_IN_BL, pct_growers_OUT_BL )

##   Baseline | Adoption rate: By Crop type       ----

# Aggregate grower adoption shares by crop category (Traditional vs Target)
crop_type_adopters_summary_BL <- df_tableD_bl %>%
  left_join(rmtl_16_18_22_sample %>% select(hh_id, in_project) ) %>%
  group_by(vars) %>%
  summarise( # Full sample
    num_growers_all = sum(val_bl > 0, na.rm = TRUE),
    pct_growers_all_BL = num_growers_all / n_total_BL,
    num_growers_IN  = sum(val_bl > 0 & in_project == 1, na.rm = TRUE),
    pct_growers_IN_BL  = num_growers_IN / n_in_BL,
    num_growers_OUT = sum(val_bl > 0 & in_project == 0, na.rm = TRUE),
    pct_growers_OUT_BL = num_growers_OUT / n_out_BL
  ) %>% select(vars, pct_growers_all_BL ,pct_growers_IN_BL, pct_growers_OUT_BL ) |> 
  mutate(vars=ifelse(vars=="Rainfed_adopted","Traditional crop","Target crop"))

##   Baseline | Cultivated Acreage: By Crop       ----

# Aggregate mean acreage per crop, filtered to peak-grower season
crop_acre_summary_BL <- df_bl_cultivation %>%
  summarise( 
    num_growers_all = sum(val_bl > 0, na.rm = TRUE),
    mean_acre_all_BL   = mean(val_bl, na.rm = TRUE), # full sample
    mean_acre_IN_BL    = mean(val_bl[in_project == 1], na.rm = TRUE),
    mean_acre_OUT_BL   = mean(val_bl[in_project == 0], na.rm = TRUE),
    .by = c(season, vars)
  )|> group_by(vars) %>%
  slice_max(num_growers_all, n = 1, with_ties = FALSE) %>%
  ungroup()  %>% select(-season, -num_growers_all)

##   Baseline | Cultivated Acreage: By Crop type  ----

# Aggregate mean household acreage by crop category (Traditional vs Target)
crop_type_acre_summary_BL <- df_tableBbl_1 |> 
  summarise(val_bl = sum(acre_crop),.by = c(hh_id, crop_type)) %>% 
  rename(vars = crop_type) %>%  complete(hh_id, vars, fill = list(val_bl = 0)) |>   
  left_join(rmtl_16_18_22_sample %>% select(hh_id, in_project) ) |> 
  summarise( 
    mean_acre_all_BL   = mean(val_bl, na.rm = TRUE), # full sample
    mean_acre_IN_BL    = mean(val_bl[in_project == 1], na.rm = TRUE),
    mean_acre_OUT_BL   = mean(val_bl[in_project == 0], na.rm = TRUE),
    .by = vars
  )|> 
  mutate(vars=ifelse(vars=="Rainfed_acre","Traditional crop","Target crop"))


##   Baseline | Combine DFs         ----
##  Combine baseline ACREAGE and ADOPTION summaries

crop_summary_BL <- 
  crop_acre_summary_BL |> rbind(crop_type_acre_summary_BL) |> 
  left_join(crop_adopters_summary_BL |> rbind(crop_type_adopters_summary_BL))



# ........................................................................

##   Endline  | Reshape crop data:  ----

#   Complete zero-acreage combinations across seasons and merge sample status
df_22_cultivation <- 
  df_tableB_1 |> rename(val_22 = acre_crop, vars = crop_common) %>% 
  complete(season, hh_id, vars, fill = list(val_22 = 0)) %>%
  left_join(rmtl_16_18_22_sample %>% select(hh_id, in_project) )

# Count unique households: Full sample, treatment and control
n_total_22 <- n_distinct(df_22_cultivation$hh_id)
n_out_22   <- n_distinct(df_22_cultivation$hh_id[df_22_cultivation$in_project == 0])
n_in_22    <- n_distinct(df_22_cultivation$hh_id[df_22_cultivation$in_project == 1])


##   Endline  | Adoption rate: By Crop            ----

# Aggregate grower adoption shares per crop
crop_adopters_summary_22 <- df_22_cultivation |> select(-season) %>% mutate( val_22 = +(val_22 != 0)) |> distinct() %>%
  left_join(rmtl_16_18_22_sample %>% select(hh_id, in_project) ) %>% 
  group_by(vars) %>%
  summarise(
    num_growers_all = sum(val_22 > 0, na.rm = TRUE),
    pct_growers_all_22 = num_growers_all / n_total_22,
    num_growers_IN  = sum(val_22 > 0 & in_project == 1, na.rm = TRUE),
    pct_growers_IN_22  = num_growers_IN / n_in_22,   
    num_growers_OUT = sum(val_22 > 0 & in_project == 0, na.rm = TRUE),
    pct_growers_OUT_22 = num_growers_OUT / n_out_22
  ) %>% select(vars, pct_growers_all_22 ,pct_growers_IN_22, pct_growers_OUT_22 )

##   Endline  | Adoption rate: By Crop type       ----

# Aggregate grower adoption shares by crop category (Traditional vs Target)
crop_type_adopters_summary_22 <- df_tableD %>%
  left_join(rmtl_16_18_22_sample %>% select(hh_id, in_project) ) %>%
  group_by(vars) %>%
  summarise( # Full sample
    num_growers_all = sum(val_22 > 0, na.rm = TRUE),
    pct_growers_all_22 = num_growers_all / n_total_22,
    num_growers_IN  = sum(val_22 > 0 & in_project == 1, na.rm = TRUE),
    pct_growers_IN_22  = num_growers_IN / n_in_22,
    num_growers_OUT = sum(val_22 > 0 & in_project == 0, na.rm = TRUE),
    pct_growers_OUT_22 = num_growers_OUT / n_out_22
  ) %>% select(vars, pct_growers_all_22 ,pct_growers_IN_22, pct_growers_OUT_22 )|> 
  mutate(vars=ifelse(vars=="Rainfed_adopted","Traditional crop","Target crop")) 


##   Endline  | Cultivated Acreage: By Crop       ----
#
# Aggregate mean acreage per crop, filtered to peak-grower season
crop_acre_summary_22 <- df_22_cultivation %>%
  summarise( 
    num_growers_all = sum(val_22 > 0, na.rm = TRUE),
    mean_acre_all_22   = mean(val_22, na.rm = TRUE), # full sample
    mean_acre_IN_22    = mean(val_22[in_project == 1], na.rm = TRUE),
    mean_acre_OUT_22   = mean(val_22[in_project == 0], na.rm = TRUE),
    .by = c(season, vars)
  )|> group_by(vars) %>%
  slice_max(num_growers_all, n = 1, with_ties = FALSE) %>%
  ungroup()  %>% select(-season, -num_growers_all) |> 
  arrange(desc(mean_acre_all_22 ))


##   Endline  | Cultivated Acreage: By Crop type  ----
#
# Aggregate mean household acreage by crop category (Traditional vs Target)
crop_type_acre_summary_22 <- df_tableC |> 
  summarise(val_22 = sum(val_22),.by = c(hh_id, vars)) |>   
  left_join(rmtl_16_18_22_sample %>% select(hh_id, in_project) ) |> 
  summarise( 
    mean_acre_all_22   = mean(val_22, na.rm = TRUE), # full sample
    mean_acre_IN_22   = mean(val_22[in_project == 1], na.rm = TRUE),
    mean_acre_OUT_22   = mean(val_22[in_project == 0], na.rm = TRUE),
    .by = vars)|> 
  mutate(vars=ifelse(vars=="Rainfed_acre","Traditional crop","Target crop"))

##   Endline  | Combine DFs         ----

##  Combine endline ACREAGE and ADOPTION summaries
crop_summary_22 <- 
  crop_acre_summary_22 |> rbind(crop_type_acre_summary_22) |> 
  left_join(crop_adopters_summary_22 |> rbind(crop_type_adopters_summary_22))




## Final DF [crop_summary_Paper]            ----
#
# Merge Endline and Baseline metrics into a single comparison table

crop_summary_22BL <- 
  crop_acre_summary_22 |> rbind(crop_type_acre_summary_22) |> 
  left_join(crop_acre_summary_BL |> rbind(crop_type_acre_summary_BL)) |> 
  left_join(crop_adopters_summary_22 |> rbind(crop_type_adopters_summary_22)) |> 
  left_join(crop_adopters_summary_BL |> rbind(crop_type_adopters_summary_BL)) 

crop_summary_22BL$vars[crop_summary_22BL$vars=="Bengal_gram" ] <- "Chichpeas"
crop_summary_22BL$vars[crop_summary_22BL$vars=="Oilseeds" ] <- "Oil seeds"
crop_summary_22BL$vars[crop_summary_22BL$vars=="Onions" ] <- "Onion"
crop_summary_22BL$vars[crop_summary_22BL$vars=="Sorghum_jowar" ] <- "Sorghum (Jowar)"
names(crop_summary_22BL)[names(crop_summary_22BL) == "vars"] <- "Crop"

new_row <- tibble(
  Crop               = "Total N",
  mean_acre_all_22   = n_total_22,
  mean_acre_IN_22    = n_in_22,
  mean_acre_OUT_22   = n_out_22,
  mean_acre_all_BL   = n_total_BL,
  mean_acre_IN_BL    = n_in_BL,
  mean_acre_OUT_BL   = n_out_BL,
  pct_growers_all_22 = n_total_22,
  pct_growers_IN_22  = n_in_22,
  pct_growers_OUT_22 = n_out_22,
  pct_growers_all_BL = n_total_BL,
  pct_growers_IN_BL  = n_in_BL,
  pct_growers_OUT_BL = n_out_BL
)

crop_summary_Paper <- bind_rows(new_row, crop_summary_22BL)


# ==============================================================================
# BALANCE TEST: Data frame for t-test [df_for_ttest]  ----
# ==============================================================================
#
#  Baseline indicators for balance tests

library(tidyverse)

### ---- Data frame 1

DF1_balanc <- 
  # Generate HH index
  rmtl_baseline2016 %>% select(hh_id) |> left_join(hh_head_ids) |> 
  # Head of HH gender [Male]
  # Head of HH age
  # Literate HH head
  # Education level [1-6 Index]: HH Head
  left_join(hh_head_bl) %>% select(-id_member) |> 
  # Share of literate HH members (%)
  left_join(hh_members_bl |> summarise(hh_pct_literate =mean(literate,na.rm=T),.by = hh_id)) |> 
  # Education level [1-6 Index]: HH second generation
  left_join(edu_level_2nd_gen_15) |> 
  # Share of household members enrolled in private school (%)
  left_join(edu_private_15) |>
  # No. of members in the HH 
  left_join(rmtl_baseline2016 %>% select(hh_id, C1) %>% rename(total_hh_mmbr=C1)) |> 
  # HH Has a BPL Ration Card
  # No. of rooms in the house
  left_join(rmtl_baseline2016 %>% select(hh_id,B2, B8, B9) %>% 
              rename(total_rooms=B2, hh_BPL_Card=B8, Govt_Transfers = B9)) |> 
  pivot_longer(-hh_id, names_to = "vars",values_to = "val_bl") |> 
  # HH head primary occupation in own farm: # Rainy season # Rest of the year
  rbind(hh_haed_Main_Occupation) 

### ---- Data frame 2

DF2_balanc <- 
  # Generate HH index
  rmtl_baseline2016 %>% select(hh_id) |>
  # # Water source | Canal
  # # Water source | Openwell
  left_join(water_source_bl |> select(hh_id,water_source_Openwell ,water_source_Canal)) |>
  # Flood irrigation
  # Practices drip irrigation
  left_join(irrigation_BL_to_22 %>% select(hh_id,flood_use_BL, drip_use_BL)) |>
  # No. of plots owned
  left_join(rmtl_baseline2016 %>% transmute(hh_id, total_plot = D3) )%>%
  # Farm equipment (count, see notes)
  # Livestock (count)
  left_join(df_bl_assets |> select(hh_id ,machinery_total, livestock_total)) |>
  pivot_longer(-hh_id, names_to = "vars", values_to = "val_bl")

### ---- Data frame 3
DF3_balanc <- 
  # Gross Cropped Area (GCA): target crops
  # Gross Cropped Area (GCA): traditional crops
  # Rabi target crops (acre)
  # Rabi traditional crops (acre)
  # Kharif target crops (acre)
  # Kharif traditional crops (acre)
  # HH Cultivates target crops (Binary)
  # HH Cultivates traditional crops (Binary)
  rbind(df_tableBbl, df_tableC_bl, df_tableD_bl) |>
  # Inputs (thousand Rs. per acre): Irrigation # Mechanization # Labor
  rbind(df_inputs_type_bl, 
        # Annual income (thousand Rs.): Farming income - Per HH/Per acre
        # # Land holding (acre)
        df_revenue_income_bl,
        # Govt. Transfers # Off-farm earnings 
        df_income_NonCrop_bl |> rename(vars = income_type, val_bl = income_NonCrop) )%>%
  group_by(vars) %>%
  mutate( val_bl = ifelse(val_bl > quantile(val_bl, 0.995, na.rm = TRUE), NA, val_bl)) %>% ungroup() |> 
  # Labor: On-Farm Labor (annual person-days) # Off-farm work (% of HH members) # Off-farm work females 
  rbind(labor_days_BL |> mutate( val_bl = ifelse(val_bl > quantile(val_bl, 0.99, na.rm = TRUE), NA, val_bl))
  ) 

### ---- Data frame 4 
DF4_balanc <- 
  # Migration (Total HH members): Seasonal # Permanent
  migrants_work_bl %>%  
  # Off-farm work (percent of HH members) # Off-farm work, females
  left_join(df_work_offFarm_bl) %>% left_join(df_work_gender_bl) %>% 
  pivot_longer(-hh_id, names_to = "vars", values_to = "val_bl")



### ---- Final data frame[df_for_ttest]
#
## Merge data frames for final table results 

df_for_ttest = 
  rbind(DF1_balanc, 
        DF2_balanc, 
        DF3_balanc,
        DF4_balanc
  ) |> left_join(hh_baseline)


# ==============================================================================
# CHAPTER: Predictors of Drip Adoption                                                -----
#============================================================================
# Input Data Frames: irrigation_BL_to_22 | rmtl_cntrl_vars | rmtl_baseline2016 | hh_2022
library(dplyr)
library(tidyr)

### --- Building the data frame of predictors variables for analysis 

# Irrigation Indicators
df1 <- irrigation_BL_to_22 %>% 
  select(hh_id, drip_use_6y, flood_use_6y, ir_use_BL)

# Demographics, Land and Livestock Ownership
df3 <- rmtl_cntrl_vars %>%
  select(hh_id, in_project, 
         hh_head_age, hh_head_gender, literate_hh_pct, 
         total_acre16,livestock_total,
  ) %>% mutate(own_livestock_01=ifelse(livestock_total == 0,0,1),
               total_acre16=ifelse(total_acre16 > 39, NA, total_acre16 ))

# Sources of Income
df5 <- rmtl_baseline2016 %>%
  select(hh_id, F5_year, F6_year, F7_year, F11_year) %>%
  pivot_longer(-hh_id ,names_to = "income_type_f",values_to = "income22")  %>%   
  group_by(hh_id) %>% 
  summarise(income_NonCrop = sum(income22,na.rm = T),.groups = "drop") %>% 
  mutate(income_NonCrop=ifelse(income_NonCrop == 0,0,1) 
  )

# Participation in Expansion
df6 <- rmtl_baseline2016 %>%
  select(hh_id,I34) %>%
  mutate(across(where(is.numeric), ~replace_na(., 0))) %>% 
  setNames(c("hh_id", "attended_to_trainings")
  )

##  Unified Data
df_project <-
  df3 %>% 
  left_join(df1) %>%
  left_join(df5) %>%
  left_join(df6) %>%
  filter(in_project == 1) %>%
  mutate(total_acre16=total_acre16/10, hh_head_age=hh_head_age/10)

# ==============================================================================
# CHAPTER: Barriers to implementation          ----
#  Households in this sample are:
#  Farmer use the drip at least once since installation
#  (Only farmers who are connected to the Ramthal infrastructure)

# Interviews 2024 dataframe
int_2024 <- ramthal_interviews_2024

# Survey 2022  dataframe
rmtl_In_srvy2022 <- rmtl_srvy22 %>% filter(mm4 == 1, in1_out0 == 1)

#   Farmers cited personal reasons regarding the low utilization of the drip irrigation system.
df_why_low_drip_utilization <- 
  int_2024 %>%
  filter(Q1_why_little_or_no_drip_YN == 1) %>%
  summarise(across(starts_with("Q1_Ans"), ~ mean(.x %in% 1))) %>%
  pivot_longer(everything(), names_to = "reason", values_to = "pct") %>%
  mutate(reason = sub("^Q1_Ans ", "", reason),
         category = case_when(
           reason %in% c("low pressure", "Insufficient water", "high pressure",
                         "Uncertainty of water availability", "No water supply")
           ~ "Insufficiency of water supply",
           reason %in% c("Low company maintenance", "Low quality pipes",
                         "Shepherds cut the pipes", "Pipes were burned or stolen",
                         "Farmers break the plot pipe", "Farmers break the main pipe",
                         "Pipes damaged in accidents")
           ~ "Infrastructure damage",
           reason %in% c("Nearby village uses Ramtal to fill ponds",
                         "Farmers reconfiguring the pipes to flood")
           ~ "On-field pipe reconfiguration",
         .default = "else"
  ) )


#  1 Insufficiency of water supply      ----

#  Volume Water released
#  % Water released of the allocated: Data from an internal report by Jain
df_jain_report <-
  data.frame(
    year = c("2017", "2018", "2019", "2020", "2021"),
    project_year = c("1st", "2nd", "3rd", "4th", "5th"),
    kharif = c(0.79, 0.43, 0.13, 0.20, 0.24),
    rabi   = c(0.85, 0.88, 0.61, 0.78, 0.23))

df_jain_report2 <- df_jain_report %>%  
  pivot_longer(cols = c(kharif, rabi),
               names_to = "season",
               values_to = "pct_Water_released_jain"
  ) %>% mutate(year=as.numeric(year)) 

#  Drip irrigation adoption by season
df_ir_year_season <- 
  rmtl_In_srvy2022 %>% filter(mm5 == 1) %>%
  select(hh_id, starts_with(c("m20_kharif", "m20_rabi")), -ends_with("_2022") 
  ) %>% 
  pivot_longer( -hh_id,
                names_to = c("season", "year"),
                names_pattern = "m20_(.*)_(.*)",
                names_transform = list(year = as.integer),
                values_to = "use_ir") %>%
  summarise(n = sum(use_ir, na.rm = T), N = n(),.by = c(year, season)
  ) %>%
  mutate(pct_users_the_water_for_irrigation = n / N)

#   When water is provided, in which month does it start?  (2022 Survey)
df_month_water_provided  <- 
  rmtl_In_srvy2022 %>% select(mw12) |> 
  filter(mw12 %in% c(1:12)) %>%
  mutate(
    season = if_else(mw12 %in% 6:10, "Kharif",
                     if_else(mw12  %in% c(4:5),"Summer","Rabi" ) ),
    Water_delivery_timing = if_else(mw12 %in% c(6, 11), "On Time", "Delayed"),
    Water_delivery_timing = if_else(season == "Summer", NA, Water_delivery_timing)
  )

#  3 On-field pipe reconfiguration      ----
# Has it ever happened to you that farmers before you used a large amount, leaving you without water?
df_mm10 <- rmtl_In_srvy2022 |> filter(!is.na(mm10)) %>% 
  transmute(hh_id,location_on_pipe = mm9+1, mm10) |> 
  drop_na() |> 
  mutate(category = case_when( 
    mm10 == 1  ~ "Never happened", mm10 %in% c(2,3,4) ~ "Happens", 
    T~ "Happens rarely"))

# --- C. Regression Models: Distance from an Farmer Plot to a Water Outlet   ------

# Required dataframe from the repository: 
# ramthal_outlets_plots_distance

# # # Merge by hh_id and retain project households only.
df_proximity_outlets_analysis <- 
  rmtl_cntrl_vars %>%
  filter(in_project == 1) %>%
  left_join(irrigation_BL_to_22 %>% select(hh_id, drip_use_6y), by = "hh_id") %>%
  left_join(endline_source_irri %>% select(hh_id, source_ramthal), by = "hh_id") %>%
  mutate(
    ramthal_source = as.integer(source_ramthal == "ramthal"),
    distance_100m = distance_outlet_m / 100
  )

# ==============================================================================

#  CHAPTER: Evaluating information, extension, and perception ----
### Drip advantages
#Are you aware of any advantages of drip irrigation over other irrigation methods?	
df_drip_advantages <- 
  rmtl_In_srvy2022[1:2,] %>% 
  select(hh_id, m3_0:m3_5) %>%
  pivot_longer(-hh_id, names_to = "drip_advantages", values_to = "yn") %>% 
  mutate(drip_advantages = recode_values( 
    drip_advantages,
    "m3_0" ~ "No knowledge","m3_1" ~ "Increased yields", "m3_2" ~ "Water saving",
    "m3_3" ~ "Fertilizer saving","m3_4" ~ "Less weeds", "m3_5" ~ "Less labor requirements"
  ))

# END ----------------------------------------------------





















