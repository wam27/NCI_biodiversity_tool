harmonize_taxonomy <- function(df, avilist, bow_corr = NULL) {
  
  library(dplyr)
  
  # store original avilist columns
  avilist_cols <- names(avilist)
  
  lut_subsp <- avilist %>%
    filter(!is.na(Subspecies)) %>%
    distinct(Subspecies, .keep_all = TRUE) %>%
    rename_with(~ paste0(.x, "_subsp"), -Subspecies)
  
  lut_sci <- avilist %>%
    distinct(Scientific_name, .keep_all = TRUE) %>%
    rename_with(~ paste0(.x, "_sci"), -Scientific_name)
  
  lut_bl <- avilist %>%
    filter(!is.na(English_name_BirdLife_v9)) %>%
    distinct(English_name_BirdLife_v9, .keep_all = TRUE) %>%
    rename_with(~ paste0(.x, "_bl"), -English_name_BirdLife_v9)
  
  lut_avi <- avilist %>%
    filter(!is.na(English_name_AviList)) %>%
    distinct(English_name_AviList, .keep_all = TRUE) %>%
    rename_with(~ paste0(.x, "_avi"), -English_name_AviList)
  
  lut_bow <- avilist %>%
    distinct(Scientific_name, .keep_all = TRUE) %>%
    rename(Scientific_name_bow = Scientific_name) %>%
    rename_with(~ paste0(.x, "_bow"), -Scientific_name_bow)
  
  # apply BOW correction if provided
  if (!is.null(bow_corr)) {
    df <- df %>% left_join(bow_corr, by = "sci_name")
  }
  
  out <- df %>%
    left_join(lut_subsp, by = c("sci_name" = "Subspecies")) %>%
    left_join(lut_sci,   by = c("sci_name" = "Scientific_name")) %>%
    left_join(lut_bl,    by = c("common_name" = "English_name_BirdLife_v9")) %>%
    left_join(lut_avi,   by = c("common_name" = "English_name_AviList"))
  
  if (!is.null(bow_corr)) {
    out <- out %>%
      left_join(lut_bow, by = c("sci_name_BOW" = "Scientific_name_bow"))
  }
  
  # guarantee optional columns exist
  if (!"sci_name_BOW" %in% names(out)) {
    out$sci_name_BOW <- NA_character_
  }
  
  if (!"AvibaseID_bow" %in% names(out)) {
    out$AvibaseID_bow <- NA_character_
  }
  
  if (!"Family_English_name_bow" %in% names(out)) {
    out$Family_English_name_bow <- NA_character_
  }
  
  if (!"Species_code_Cornell_Lab_bow" %in% names(out)) {
    out$Species_code_Cornell_Lab_bow <- NA_character_
  }
  
  if (!"BirdLife_DataZone_URL_bow" %in% names(out)) {
    out$BirdLife_DataZone_URL_bow <- NA_character_
  }
  
  if (!"Birds_of_the_World_URL_bow" %in% names(out)) {
    out$Birds_of_the_World_URL_bow <- NA_character_
  }
  
  out <- out %>%
    mutate(
      Family_English_name = if (!is.null(bow_corr)) {
        coalesce(
          Family_English_name_subsp,
          Family_English_name_sci,
          Family_English_name_bl,
          Family_English_name_avi,
          Family_English_name_bow
        )
      } else {
        coalesce(
          Family_English_name_subsp,
          Family_English_name_sci,
          Family_English_name_bl,
          Family_English_name_avi
        )
      },
      
      match_type = case_when(
        !is.na(AvibaseID_subsp) ~ "subspecies",
        !is.na(AvibaseID_sci)   ~ "scientific",
        !is.na(AvibaseID_bl)    ~ "BL_common",
        !is.na(AvibaseID_avi)   ~ "AviList_common",
        !is.null(bow_corr) & !is.na(AvibaseID_bow) ~ "BOW",
        TRUE ~ "unmatched"
      ),
      
      Scientific_name = case_when(
        match_type == "subspecies"     ~ Scientific_name_subsp,
        match_type == "scientific"     ~ sci_name,
        match_type == "BL_common"      ~ Scientific_name_bl,
        match_type == "AviList_common" ~ Scientific_name_avi,
        match_type == "BOW"            ~ sci_name_BOW,
        TRUE                           ~ NA_character_
      ),
      
      AvibaseID = if (!is.null(bow_corr)) {
        coalesce(AvibaseID_subsp, AvibaseID_sci,
                 AvibaseID_bl, AvibaseID_avi, AvibaseID_bow)
      } else {
        coalesce(AvibaseID_subsp, AvibaseID_sci,
                 AvibaseID_bl, AvibaseID_avi)
      },
      
      Species_code_Cornell_Lab = if (!is.null(bow_corr)) {
        coalesce(
          Species_code_Cornell_Lab_subsp,
          Species_code_Cornell_Lab_sci,
          Species_code_Cornell_Lab_bl,
          Species_code_Cornell_Lab_avi,
          Species_code_Cornell_Lab_bow
        )
      } else {
        coalesce(
          Species_code_Cornell_Lab_subsp,
          Species_code_Cornell_Lab_sci,
          Species_code_Cornell_Lab_bl,
          Species_code_Cornell_Lab_avi
        )
      },
      
      BirdLife_DataZone_URL = if (!is.null(bow_corr)) {
        coalesce(
          BirdLife_DataZone_URL_subsp,
          BirdLife_DataZone_URL_sci,
          BirdLife_DataZone_URL_bl,
          BirdLife_DataZone_URL_avi,
          BirdLife_DataZone_URL_bow
        )
      } else {
        coalesce(
          BirdLife_DataZone_URL_subsp,
          BirdLife_DataZone_URL_sci,
          BirdLife_DataZone_URL_bl,
          BirdLife_DataZone_URL_avi
        )
      },
      
      Birds_of_the_World_URL = if (!is.null(bow_corr)) {
        coalesce(
          Birds_of_the_World_URL_subsp,
          Birds_of_the_World_URL_sci,
          Birds_of_the_World_URL_bl,
          Birds_of_the_World_URL_avi,
          Birds_of_the_World_URL_bow
        )
      } else {
        coalesce(
          Birds_of_the_World_URL_subsp,
          Birds_of_the_World_URL_sci,
          Birds_of_the_World_URL_bl,
          Birds_of_the_World_URL_avi
        )
      },
      
      English_name_BirdLife_v9 = common_name,
      Subspecies = if_else(match_type == "subspecies", sci_name, NA_character_)
    )
  
  
  # rebuild all avilist columns automatically
  for (col in avilist_cols) {
    
    candidates <- paste0(col, c("_subsp","_sci","_bl","_avi","_bow"))
    candidates <- candidates[candidates %in% names(out)]
    
    if (length(candidates) > 0) {
      out[[col]] <- dplyr::coalesce(!!!out[candidates])
    }
    
  }
  
  
  out %>%
    select(any_of(c(names(df), avilist_cols, "match_type"))) %>%
    select(
      -ends_with("_subsp"),
      -ends_with("_sci"),
      -ends_with("_bl"),
      -ends_with("_avi"),
      -ends_with("_bow")
    )
}