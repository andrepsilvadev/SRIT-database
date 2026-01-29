## Mammal traits ##
## Afonso Barrocal & Inês Silva ##
## August 01st, 2025 ##

source("./src/libraries.R")
#setwd("")

if (length(list.files(pattern = "mammalTraits_.*\\.csv$")) != 0) {
  mammalTraits_data <- read_csv(list.files(pattern = "mammalTraits_.*\\.csv$"))
} else {
  
  ##########
  # STEP 1 # Bind terrestrial with freshwater mammals
  ##########
  
  # printing message
  cat(bold(red("No file detected:"),green("creating mammal trait database...")))
  
  # import IUCN terrestrial mammals .shp
  IUCN_mammals <- sf::st_read("./externalData/MAMMALS_TERRESTRIAL_ONLY/MAMMALS_TERRESTRIAL_ONLY.shp")
  
  # import IUCN freshwater mammals .shp
  #IUCN_freshMammals <- sf::st_read("./externalData/MAMMALS_FRESHWATER/MAMMALS_FRESHWATER/MAMMALS_FRESHWATER.shp")
  
  # if (all(colnames(IUCN_freshMammals) == colnames(IUCN_terrMammals))) {
  #   # if all columns match, bind the 2 datasets
  #   combined_data <- rbind(IUCN_terrMammals, IUCN_freshMammals)
  #   
  # } else {
  #   
  #   # see whcich columns in IUCN_mammals are missing in 
  #   missing_cols <- setdiff(names(IUCN_terrMammals), names(IUCN_freshMammals))
  #   
  #   # Add missing columns to galemys (filled with NA)
  #   IUCN_freshMammals[missing_cols] <- NA
  #   
  #   # Reorder galemys columns to match IUCN_mammals
  #   IUCN_freshMammals <- IUCN_freshMammals[, names(IUCN_terrMammals)]
  #   
  #   # Combine both datasets
  #   IUCN_mammals <- rbind(IUCN_terrMammals, IUCN_freshMammals)
  # }
  
  # remove unecessary objects
  #rm(IUCN_freshMammals, IUCN_terrMammals)
  invisible(gc())
  
  ##########
  # STEP 2 # Intersect mammals range with ecoregions & continents
  ##########
  
  # work on a flat earth
  sf_use_s2(FALSE)
  
  # import the biome data
  biomes <- read_sf("./externalData/Ecoregions2017/Ecoregions2017.shp") %>%
    st_make_valid() %>%
    naniar::replace_with_na(list(BIOME_NAME = c("N/A"))) %>%
    dplyr::select('BIOME_NAME') %>%
    distinct() %>%
    drop_na()
  invisible(gc())
  
  # import the continent data (https://figshare.com/articles/dataset/Continent_Polygons/12555170)
  continent <- read_sf("./externalData/continent/Continents.shp")[,2]
  
  # intersect ecoregions and continents shapefiles
  biomes <- st_intersection(st_make_valid(biomes),st_make_valid(continent))
  invisible(gc())
  
  # intersect IUCN and ecoregions and continents shapefiles
  biomes <- st_intersection(st_make_valid(biomes),st_make_valid(IUCN_mammals))
  invisible(gc())
  
  # subset of the necessary variables
  sps_biome <- biomes %>%
    dplyr::select('BIOME_NAME', 'sci_name', "CONTINENT") %>% 
    st_drop_geometry() %>%
    distinct()
  invisible(gc())
  
  # remove unnecessary objects
  rm(biomes,continent)
  invisible(gc())
  
  ##########
  # STEP 3 # Import external trait datasets
  ##########
  
  # import traits from the IUCN shapefile
  sps_traits<- IUCN_mammals %>%
    distinct(sci_name, .keep_all = TRUE) %>%
    dplyr::select(sci_name, family, order_) %>%
    st_drop_geometry()
  invisible(gc())
  
  # import PHYLACINE1.2 data
  PHYLACINE1.2_traits <- read_csv("./externalData/PHYLACINE_1.2.1/Data/Traits/Trait_data.csv")
  # modify columns as needed
  PHYLACINE1.2_traits$Binomial.1.2 <- str_replace_all(PHYLACINE1.2_traits$Binomial.1.2, "_", " ") #remove "_" between the generic name and the specific epithet and replace with a "space"
  PHYLACINE1.2_traits$Diet.Meat <- PHYLACINE1.2_traits$Diet.Vertebrate+PHYLACINE1.2_traits$Diet.Invertebrate
  
  # download PANTHERIA data
  #pantheria <- read_tsv("https://esapubs.org/archive/ecol/E090/184/PanTHERIA_1-0_WR05_Aug2008.txt") %>%
  # naniar::replace_with_na_all(condition = ~.x == -999)
  
  # import SANTINI et al 2022
  santini2022 <- read_excel("./externalData/geb13476-sup-0002-tables1.xls") #reports error of RMSE_bvs instead of numeric (it's ok)
  
  # import ANIMAL DIVERSITY WEB data
  ADW_202404081457 <- read_excel("./externalData/ADW_202404081457.xls")
  #unique(ADW_202404081457$`Mating System`)
  
  # import COMBINE database
  combine <- read_csv("./externalData/ecy3344-sup-0001-datas1/COMBINE_archives/trait_data_imputed.csv")
  
  # import home range data
  HomeRangeData <- read_csv("./externalData/HomeRangeData_2025_04_11_1/HomeRangeData_2025_04_11.csv")
  #GetHomeRangeData
  
  # filter home range 
  HomeRange_sps <- HomeRangeData #%>% dplyr::filter(n() > 30)
  
  # processing data (tacking character values from the isopleth column)
  HomeRange_sps <- HomeRange_sps[!(HomeRange_sps$Isopleth_Size %in% c("Home range","Core area",
                                                                      "70 - 100","75-95","95-99",
                                                                      "60 - 90","65 - 90","50-95",
                                                                      ">95")),]
  
  # processing data (tacking NAs out)
  HomeRange_sps <- HomeRange_sps[-(which(is.na(HomeRange_sps$Isopleth_Size))),]
  # processing data (make isopleth column)
  HomeRange_sps$Isopleth_Size <- as.numeric(HomeRange_sps$Isopleth_Size)
  # processing data (selecting home ranges with isopleth that contain 90% or more)
  HomeRange_sps <- HomeRange_sps[HomeRange_sps$Isopleth_Size >= 90,]
  # calculate maximum and minimum Home Range dimension in km2
  HomeRange_sps <- HomeRange_sps %>%
    group_by(Species) %>%
    mutate(Max_Home_Range_km2 = max(Home_Range_km2),
           Mean_HomeRange_km2 = mean(Home_Range_km2),
           Min_Home_Range_km2 = min(Home_Range_km2)) %>%
    dplyr::select(Species, Max_Home_Range_km2,Min_Home_Range_km2, Mean_HomeRange_km2) %>%
    distinct(Species, .keep_all = TRUE)
  
  
  # table with info on the n of species per dataset
  datasets_info <- tibble(
    dataset = c("PHYLACINE1.2_traits", "santini2022", "ADW_202404081457", "combine", "HomeRange_sps"),
    n_sps = c(length(unique(PHYLACINE1.2_traits$Binomial.1.2)), length(unique(santini2022$Species)),
              length(unique(combine$iucn2020_binomial)), length(unique(combine$iucn2020_binomial)),
              length(unique(HomeRange_sps$Species))))
  invisible(gc())
  
  ##########
  # STEP 4 # Combine everything into  the FINAL DATASET 
  ##########
  
  # combining traits
  combined_mammalTraits <- sps_traits %>%
    left_join(combine, by = c('sci_name' = 'iucn2020_binomial')) %>%
    left_join(PHYLACINE1.2_traits, by = c("sci_name" = "Binomial.1.2")) %>%
    #left_join(pantheria, by = c("sci_name" = "scientificNameStd")) %>% 
    left_join(ADW_202404081457, by = c('sci_name'= 'Species')) %>% 
    left_join(santini2022, by = c('sci_name'= 'Species')) %>% 
    left_join(HomeRange_sps, by = c('sci_name' ='Species')) %>%
    left_join(sps_biome, by = c('sci_name' = 'sci_name')) %>%
    mutate(Combined_HomRange_km2 = coalesce(Mean_HomeRange_km2, home_range_km2)) %>% 
    dplyr::select(
      # taxonomic info from IUCN & combine
      'sci_name', 'family.x', 'order_', 
      # Diet & Body size info from PHYLACINE 1.2
      'Diet.Meat', 'Diet.Plant','trophic_level','Mass.g',
      # Age & Reproduction info from COMBINE
      'max_longevity_d', 'weaning_mass_g','age_first_reproduction_d', 'litter_size_n', 'litters_per_year_n', 
      # Mating system from ADW
      'Mating System',
      # Abundance info from Santini et al 
      'PredMd','up75',
      # habitat info from ecorregionn, continents, homeRange pckg and COMBINE
      'BIOME_NAME', 'CONTINENT', 'Mean_HomeRange_km2', 'Max_Home_Range_km2', 'Min_Home_Range_km2', 'home_range_km2', 'Combined_HomRange_km2' 
      ) %>%
    distinct() %>%
    # remove sps with all traits in blank
    filter(!if_all(3:22, is.na))
  
  # write .csv file with trait data
  write.csv(combined_mammalTraits, paste0("./SRIT-database/output/mammalTraits_",Sys.Date(),".csv"), row.names = FALSE)
  
  ##########
  # STEP 5 # Summary Info
  ##########
  
  # Quick overview of trait completness fro all unique species
  completeness_overview <- combined_mammalTraits %>% 
    distinct(sci_name, .keep_all = TRUE) %>% 
    naniar::vis_miss()
  
  ggsave(plot = completeness_overview,
         filename = paste0("./SRIT-database/output/mammalTraitsCompletnessOverview_", Sys.Date(), ".png"),
         bg = "white", width = 550, height = 210, units = "mm", dpi = 300)
  
  # % completeness per trait
  trait_completeness <- combined_mammalTraits %>%
    summarise(across(-sci_name, ~mean(!is.na(.)))) %>%
    tidyr::pivot_longer(everything(), names_to = "trait", values_to = "proportion_complete") %>%
    mutate(proportion_complete = proportion_complete*100) %>% 
    arrange(proportion_complete)
  cat("\n\n### Trait completeness summary ###\n")
  print(trait_completeness)
  
  # missing traits per continent
  missing_by_continent <- combined_mammalTraits %>%
    group_by(CONTINENT)  %>%
    summarise(across(where(is.numeric),
                     ~mean(!is.na(.)),
                     .names = "{.col}_complete")) %>%
    arrange(CONTINENT)
  cat("\n\n### Trait completeness by continent ###\n")
  print(missing_by_continent)
  
  # species with >= 70% trait completeness
  species_completeness <- combined_mammalTraits %>%
    # calculate proportion of NON-missing traits per row
    mutate(completeness_score = rowMeans(across(-c(sci_name), ~!is.na(.)))) %>%
    arrange(desc(completeness_score))
  
  well_sampled_species <- species_completeness %>% 
    filter(completeness_score >= 0.7) %>%
    dplyr::select(sci_name, completeness_score) %>% 
    mutate(completeness_score = round(completeness_score, 1)) %>% 
    distinct()
  cat("\nTotal species ≥ 70% complete:", nrow(well_sampled_species), "\n")
  
  # save summary info into .xlsx file
  
  # Create workbook
  wb <- createWorkbook()
  ### Sheet 1 - Trait Database
  addWorksheet(wb, "Trait_Database")
  writeData(wb, "Trait_Database", combined_mammalTraits)
  ### Sheet 2 — Trait completeness
  addWorksheet(wb, "Trait_Completeness")
  writeData(wb, "Trait_Completeness", trait_completeness)
  ### Sheet 3 — Trait completeness by continent
  addWorksheet(wb, "Continent_Completeness")
  writeData(wb, "Continent_Completeness", missing_by_continent)
  ### Sheet 4 — Species ≥ 70% complete
  addWorksheet(wb, "Well_Sampled_Species")
  writeData(wb, "Well_Sampled_Species", well_sampled_species)
  # file name
  xlsx_file <- paste0("./SRIT-database/output/TraitCompleteness_results_", Sys.Date(), ".xlsx")
  # save file
  saveWorkbook(wb, file = xlsx_file, overwrite = TRUE)
  
  
  # summary infor
  # complete_data_sps <-data.frame(unique(combined_mammalTraits$sci_name))
  # names(complete_data_sps) <-"Species"
  # print(paste("NºSpecies:",nrow(complete_data_sps)))
  # mammalsPerBiomeContinet <- combined_mammalTraits %>%
  #   group_by(BIOME_NAME, CONTINENT) %>%
  #   summarise(n_species = n_distinct(sci_name), .groups = "drop") %>%
  #   arrange(desc(n_species))
  # print(mammalsPerBiomeContinet)
}



