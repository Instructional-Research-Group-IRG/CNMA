# This script performs a component network meta-analysis (cNMA) of mathematics education interventions using outcomes in the whole and ration numbers domains. 

# Variable for defining outcome domain: intervention_content
# Disaggregated by domain: Yes

# Load required packages

  ## Install 'devel' version of metafor package
  #install.packages("remotes") 
  #remotes::install_github("wviechtb/metafor") 
  
  ## Install and load other required packages
  #install.packages("pacman") 
  pacman::p_load(metafor, googlesheets4, dplyr, tidyr, skimr, testit, assertable, meta, netmeta, stringr, janitor, naniar, igraph, multcomp, broom, gridExtra, ggplot2, writexl, readr, grid, gridExtra, cowplot, extrafont, purrr, corrplot, circlize, ComplexHeatmap, UpSetR)
  
# Load (read) data (i.e., copy data to 'dat')
CNMA_Data <- read_sheet("https://docs.google.com/spreadsheets/d/1oCcRHU6OSc64OWVNLx1uksOu4QQlf2Xo7p4SZahPMio/edit?gid=931222966#gid=931222966&fvid=1356828720", sheet="Master Database") # <<CNMA master database>>
  
  ## Explore data  
  CNMA_Data %>% count() 
  head(CNMA_Data)
  skim(CNMA_Data)
  CNMA_Data$contrast_id <- as.character(CNMA_Data$contrast_id)
  CNMA_Data %>% count(study_id, contrast_id) %>% print(n= Inf)
  CNMA_Data %>% count(domain, measure_name) %>% print(n= Inf)
  
  ## Check ratings
  CNMA_Data %>% group_by(wwc_rating) %>% count() %>% ungroup()
  CNMA_Data %>% group_by(domain, wwc_rating) %>% count() %>% ungroup() %>% print(n= Inf)
  CNMA_Data %>% group_by(intervention_content, wwc_rating) %>% count() %>% ungroup() %>% print(n= Inf)  
  CNMA_Data %>% group_by(intervention_content, domain, wwc_rating) %>% count() %>% ungroup() %>% print(n= Inf)  
  
  ## Check for full duplicates
  dups <- anyDuplicated(CNMA_Data)
  assert("assert no duplicate entries", dups == 0) #No full duplicates.
  
  ## Check key columns/variables
  
    inspect_categorical <- function(data, column) {
      col <- dplyr::pull(data, {{ column }})
      print(class(col))
      janitor::tabyl(col)
    }
    
    inspect_continuous <- function(data, column) {
      data %>%
        summarise(
          n_missing = sum(is.na({{ column }})),
          n_nonmissing = sum(!is.na({{ column }})),
          min  = min({{ column }}, na.rm = TRUE),
          max  = max({{ column }}, na.rm = TRUE),
          mean = mean({{ column }}, na.rm = TRUE)
        )
    }
      
    ### Domain
    inspect_categorical(CNMA_Data, intervention_content)

    ### Sample sizes
    CNMA_Data %>% count(intervention_n, comparison_n, full_sample_size) %>% print(n = Inf)
    
    ### Statistics
    inspect_continuous(CNMA_Data, effect_size)
    inspect_continuous(CNMA_Data, standard_error)
    
    ### Components
    
      #### Number Line- Primary or one of many
      inspect_categorical(CNMA_Data, NL_TX) # Column AB
      inspect_categorical(CNMA_Data, N_TX) # Column AC
      
      inspect_categorical(CNMA_Data, NL_COMP) # Column BZ
      inspect_categorical(CNMA_Data, N_COMP) # Column CA
      
      CNMA_Data %>% count(NL_TX, N_TX, NL_COMP, N_COMP) %>% print(n = Inf)
      
      #### Representations- Students use or view
      inspect_categorical(CNMA_Data, R_TX) # Column AE
      inspect_categorical(CNMA_Data, RV_TX) # Column AF
      
      inspect_categorical(CNMA_Data, R_COMP) # Column CC
      inspect_categorical(CNMA_Data, RV_COMP) # Column CD
      
      CNMA_Data %>% count(R_TX, RV_TX, R_COMP, RV_COMP) %>% print(n = Inf)      
      
      #### Student Explanations- Taught or given opportunities
      inspect_categorical(CNMA_Data, ME_TX) # Column AH
      inspect_categorical(CNMA_Data, ME_COMP) # Column CF 
      
      inspect_categorical(CNMA_Data, VT_TX) # Column AI
      inspect_categorical(CNMA_Data, VT_COMP) # Column CG       
      
      CNMA_Data %>% count(ME_TX, VT_TX, ME_COMP, VT_COMP) %>% print(n = Inf)  
      
      #### Vocabulary
      inspect_categorical(CNMA_Data, WTS_TX) # Column AK
      inspect_categorical(CNMA_Data, SV_TX) # Column AM   
      
      inspect_categorical(CNMA_Data, WTS_COMP) # Column CI
      CNMA_Data$SV_COMP <- as.numeric(CNMA_Data$SV_COMP) #Change from class "logical" to "numeric". Imports as logical because all vlaues "N/A".
      inspect_categorical(CNMA_Data, SV_COMP) # Column CK
      
      CNMA_Data %>% count(WTS_TX, SV_TX, WTS_COMP, SV_COMP) %>% print(n = Inf)
      
      #### Fluency- Feedback, goals, content, count of activities
      inspect_categorical(CNMA_Data, FF_TX) # Column AO
      inspect_categorical(CNMA_Data, FO_TX) # Column AP   

      inspect_categorical(CNMA_Data, FF_COMP) # Column CM
      inspect_categorical(CNMA_Data, FO_COMP) # Column CN  
      
      CNMA_Data %>% count(FF_TX, FO_TX, FF_COMP, FO_COMP) %>% print(n = Inf)
      
      #### Positive Reinforcement- Math or Behavior (Bx)
      inspect_categorical(CNMA_Data, BR_TX) # Column BJ
      inspect_categorical(CNMA_Data, MR_TX) # Column BK   
      inspect_categorical(CNMA_Data, PREXTRA_TX) # Column BL
      inspect_categorical(CNMA_Data, BX_TX) # Column BM   
      
      inspect_categorical(CNMA_Data, BR_COMP) # Column DH
      inspect_categorical(CNMA_Data, MR_COMP) # Column DI  
      inspect_categorical(CNMA_Data, PREXTRA_COMP) # Column DJ
      inspect_categorical(CNMA_Data, BX_COMP) # Column DK 
      
      CNMA_Data %>% count(BR_TX, MR_TX, PREXTRA_TX, BX_TX, BR_COMP, MR_COMP, PREXTRA_COMP, BX_COMP) %>% print(n = Inf)
      
      #### Worked Examples
      inspect_categorical(CNMA_Data, WXA_TX) # Column BO
      inspect_categorical(CNMA_Data, WXP_TX) # Column BP   
      
      inspect_categorical(CNMA_Data, WXA_COMP) # Column DM
      inspect_categorical(CNMA_Data, WXP_COMP) # Column DN  
      
      CNMA_Data %>% count(WXA_TX, WXP_TX, WXA_COMP, WXP_COMP) %>% print(n = Inf)      
      
      #### Strategy Instruction-  multi step strategy or basic fact strategy taught
      CNMA_Data <- CNMA_Data %>% rename(WP2_TX = `2_WPS_word problem specific [strategy]`)
      
      inspect_categorical(CNMA_Data, MSS_TX) # Column BR
      inspect_categorical(CNMA_Data, WPS_TX) # Column BS   
      inspect_categorical(CNMA_Data, WP2_TX) # Column BT
      inspect_categorical(CNMA_Data, MS_TX) # Column BU
      inspect_categorical(CNMA_Data, BFS_TX) # Column BV   
      
      inspect_categorical(CNMA_Data, MSS_COMP) # Column DP
      inspect_categorical(CNMA_Data, WPS_COMP) # Column DQ  
      inspect_categorical(CNMA_Data, WP2_COMP) # Column DR
      inspect_categorical(CNMA_Data, MS_COMP) # Column DS
      inspect_categorical(CNMA_Data, BFS_COMP) # Column DT 
      
      CNMA_Data %>% count(MSS_TX, WPS_TX, WP2_TX, MS_TX, BFS_TX, MSS_COMP, WPS_COMP, WP2_COMP, MS_COMP, BFS_COMP) %>% print(n = Inf) 
      
      #### Other- for mirrored contrasts
      inspect_categorical(CNMA_Data, O_TX) # Column BW  
      
      CNMA_Data %>% count(O_TX) %>% print(n = Inf) 
      
# Additional modifications CNMA analysis dataset
  
  ## Replace n/A with zeros in components   
  
  replace_na_specific <- function(df, cols) {
    df %>%
      mutate(across(
        all_of(cols),
        ~ replace(.x, is.na(.x), 0)
      ))
  } 
  
  CNMA_Data %>% count(NL_TX, N_TX, NL_COMP, N_COMP) %>% print(n = Inf)
  CNMA_Data <- replace_na_specific(CNMA_Data, c("NL_TX", "N_TX", "NL_COMP", "N_COMP"))  
  CNMA_Data %>% count(NL_TX, N_TX, NL_COMP, N_COMP) %>% print(n = Inf)
  
  CNMA_Data %>% count(R_TX, RV_TX, R_COMP, RV_COMP) %>% print(n = Inf)  
  CNMA_Data <- replace_na_specific(CNMA_Data, c("R_TX", "RV_TX", "R_COMP", "RV_COMP"))  
  CNMA_Data %>% count(R_TX, RV_TX, R_COMP, RV_COMP) %>% print(n = Inf) 
  
  CNMA_Data %>% count(ME_TX, VT_TX, ME_COMP, VT_COMP) %>% print(n = Inf) 
  CNMA_Data <- replace_na_specific(CNMA_Data, c("ME_TX", "VT_TX", "ME_COMP", "VT_COMP"))
  CNMA_Data %>% count(ME_TX, VT_TX, ME_COMP, VT_COMP) %>% print(n = Inf)   
  
  CNMA_Data %>% count(WTS_TX, SV_TX, WTS_COMP, SV_COMP) %>% print(n = Inf)
  CNMA_Data <- replace_na_specific(CNMA_Data, c("WTS_TX", "SV_TX", "WTS_COMP", "SV_COMP"))  
  CNMA_Data %>% count(WTS_TX, SV_TX, WTS_COMP, SV_COMP) %>% print(n = Inf)
  
  CNMA_Data %>% count(FF_TX, FO_TX, FF_COMP, FO_COMP) %>% print(n = Inf)
  CNMA_Data <- replace_na_specific(CNMA_Data, c("FF_TX", "FO_TX", "FF_COMP", "FO_COMP"))  
  CNMA_Data %>% count(FF_TX, FO_TX, FF_COMP, FO_COMP) %>% print(n = Inf)  
  
  CNMA_Data %>% count(BR_TX, MR_TX, PREXTRA_TX, BX_TX, BR_COMP, MR_COMP, PREXTRA_COMP, BX_COMP) %>% print(n = Inf)
  CNMA_Data <- replace_na_specific(CNMA_Data, c("BR_TX", "MR_TX", "PREXTRA_TX", "BX_TX", "BR_COMP", "MR_COMP", "PREXTRA_COMP", "BX_COMP"))  
  CNMA_Data %>% count(BR_TX, MR_TX, PREXTRA_TX, BX_TX, BR_COMP, MR_COMP, PREXTRA_COMP, BX_COMP) %>% print(n = Inf)  
  
  CNMA_Data %>% count(WXA_TX, WXP_TX, WXA_COMP, WXP_COMP) %>% print(n = Inf)   
  CNMA_Data <- replace_na_specific(CNMA_Data, c("WXA_TX", "WXP_TX", "WXA_COMP", "WXP_COMP"))  
  CNMA_Data %>% count(WXA_TX, WXP_TX, WXA_COMP, WXP_COMP) %>% print(n = Inf)  
  
  CNMA_Data %>% count(MSS_TX, WPS_TX, WP2_TX, MS_TX, BFS_TX, MSS_COMP, WPS_COMP, WP2_COMP, MS_COMP, BFS_COMP) %>% print(n = Inf) 
  CNMA_Data <- replace_na_specific(CNMA_Data, c("MSS_TX", "WPS_TX", "WP2_TX", "MS_TX", "BFS_TX", "MSS_COMP", "WPS_COMP", "WP2_COMP", "MS_COMP", "BFS_COMP"))
  CNMA_Data %>% count(MSS_TX, WPS_TX, WP2_TX, MS_TX, BFS_TX, MSS_COMP, WPS_COMP, WP2_COMP, MS_COMP, BFS_COMP) %>% print(n = Inf) 
  
  CNMA_Data %>% count(O_TX) %>% print(n = Inf) 
  CNMA_Data <- replace_na_specific(CNMA_Data, c("O_TX"))
  CNMA_Data %>% count(O_TX) %>% print(n = Inf)   
      
  ## Create intervention and comparison bundles  

    ### Create intervention_component_bundle
    make_indicator_labels_plus <- function(df, cols, new_col = "intervention_component_bundle") {
      df %>%
        rowwise() %>%
        mutate(
          {{ new_col }} := cols %>%
            keep(~ get(.x) == 1) %>%     # keep only column names where value == 1
            str_c(collapse = " + ")      # join with "+"
        ) %>%
        ungroup()
    }
    
    CNMA_Data <- make_indicator_labels_plus(CNMA_Data, c("NL_TX", "R_TX", "ME_TX", "VT_TX", "WTS_TX", "FF_TX", "WXA_TX", "MSS_TX", "BFS_TX")) #This version only includes the componets we are entering as modertors in the CNMA fitted with the rma.mv() function below: NL + R + ME + VT + WTS + FF + WXA + MSS + BFS
    tabyl(CNMA_Data$intervention_component_bundle)
    class(CNMA_Data$intervention_component_bundle)
    CNMA_Data %>% count(intervention_component_bundle, NL_TX, R_TX, ME_TX, VT_TX, WTS_TX, FF_TX, WXA_TX, MSS_TX, BFS_TX) %>% print(n = Inf)
    
    ### Create intervention_component_bundle_oth
    #-> Note: This versison includes the "Other" component ("O_TX") for mirrored contrasts
    make_indicator_labels_plus <- function(df, cols, new_col = "intervention_component_bundle_oth") {
      df %>%
        rowwise() %>%
        mutate(
          {{ new_col }} := cols %>%
            keep(~ get(.x) == 1) %>%     # keep only column names where value == 1
            str_c(collapse = " + ")      # join with "+"
        ) %>%
        ungroup()
    }
    
    CNMA_Data <- make_indicator_labels_plus(CNMA_Data, c("NL_TX", "R_TX", "ME_TX", "VT_TX", "WTS_TX", "FF_TX", "WXA_TX", "MSS_TX", "BFS_TX", "O_TX")) #This version only includes the componets we are entering as modertors in the CNMA fitted with the rma.mv() function below: NL + R + ME + VT + WTS + FF + WXA + MSS + BFS
    tabyl(CNMA_Data$intervention_component_bundle_oth)
    class(CNMA_Data$intervention_component_bundle_oth)
    CNMA_Data %>% count(intervention_component_bundle_oth, NL_TX, R_TX, ME_TX, VT_TX, WTS_TX, FF_TX, WXA_TX, MSS_TX, BFS_TX, O_TX) %>% print(n = Inf)
    
    ### comparison_component_bundle
    make_indicator_labels_plus <- function(df, cols, new_col = "comparison_component_bundle") {
      df %>%
        rowwise() %>%
        mutate(
          {{ new_col }} := cols %>%
            keep(~ get(.x) == 1) %>%     # keep only column names where value == 1
            str_c(collapse = " + ")      # join with "+"
        ) %>%
        ungroup()
    }
    
    CNMA_Data <- make_indicator_labels_plus(CNMA_Data, c("NL_COMP", "R_COMP", "ME_COMP", "VT_COMP", "WTS_COMP", "FF_COMP", "WXA_COMP", "MSS_COMP", "BFS_COMP")) #This version only includes the componets we are entering as modertors in the CNMA fitted with the rma.mv() function below: NL + R + ME + VT + WTS + FF + WXA + MSS + BFS
    CNMA_Data <- CNMA_Data %>% mutate(comparison_component_bundle = if_else(comparison_component_bundle == "", "BAU", comparison_component_bundle))
    tabyl(CNMA_Data$comparison_component_bundle)
    class(CNMA_Data$comparison_component_bundle)
    CNMA_Data %>% count(comparison_component_bundle, NL_COMP, R_COMP, ME_COMP, VT_COMP, WTS_COMP, FF_COMP, WXA_COMP, MSS_COMP, BFS_COMP) %>% print(n = Inf)
    
  ## Create contrast codes   
  make_contrast_column <- function(df, col1, col2, new_col) {
    df %>%
      mutate(
        {{ new_col }} := case_when(
          .data[[col1]] == 1 & .data[[col2]] == 0 ~ 1,
          .data[[col1]] == 0 & .data[[col2]] == 1 ~ -1,
          .data[[col1]] == 1 & .data[[col2]] == 1 ~ 0,
          .data[[col1]] == 0 & .data[[col2]] == 0 ~ 0,
          TRUE ~ NA_real_
        )
      )
  }  
  
  CNMA_Data <- make_contrast_column(CNMA_Data, "NL_TX", "NL_COMP", NL)
  CNMA_Data %>% count(NL_TX, NL_COMP, NL) %>% print(n = Inf)
  
  CNMA_Data <- make_contrast_column(CNMA_Data, "N_TX", "N_COMP", N)
  CNMA_Data %>% count(N_TX, N_COMP, N) %>% print(n = Inf)
  
  CNMA_Data <- make_contrast_column(CNMA_Data, "R_TX", "R_COMP", R)
  CNMA_Data %>% count(R_TX, R_COMP, R) %>% print(n = Inf)
  
  CNMA_Data <- make_contrast_column(CNMA_Data, "RV_TX", "RV_COMP", RV)
  CNMA_Data %>% count(RV_TX, RV_COMP, RV) %>% print(n = Inf)
  
  CNMA_Data <- make_contrast_column(CNMA_Data, "ME_TX", "ME_COMP", ME)
  CNMA_Data %>% count(ME_TX, ME_COMP, ME) %>% print(n = Inf)
  
  CNMA_Data <- make_contrast_column(CNMA_Data, "VT_TX", "VT_COMP", VT)
  CNMA_Data %>% count(VT_TX, VT_COMP, VT) %>% print(n = Inf)
  
  CNMA_Data <- make_contrast_column(CNMA_Data, "WTS_TX", "WTS_COMP", WTS)
  CNMA_Data %>% count(WTS_TX, WTS_COMP, WTS) %>% print(n = Inf)
  
  CNMA_Data <- make_contrast_column(CNMA_Data, "SV_TX", "SV_COMP", SV)
  CNMA_Data %>% count(SV_TX, SV_COMP, SV) %>% print(n = Inf)
  
  CNMA_Data <- make_contrast_column(CNMA_Data, "FF_TX", "FF_COMP", FF)
  CNMA_Data %>% count(FF_TX, FF_COMP, FF) %>% print(n = Inf)
  
  CNMA_Data <- make_contrast_column(CNMA_Data, "FO_TX", "FO_COMP", FO)
  CNMA_Data %>% count(FO_TX, FO_COMP, FO) %>% print(n = Inf)  
  
  CNMA_Data <- make_contrast_column(CNMA_Data, "BR_TX", "BR_COMP", BR)
  CNMA_Data %>% count(BR_TX, BR_COMP, BR) %>% print(n = Inf)
  
  CNMA_Data <- make_contrast_column(CNMA_Data, "MR_TX", "MR_COMP", MR)
  CNMA_Data %>% count(MR_TX, MR_COMP, MR) %>% print(n = Inf)
  
  CNMA_Data <- make_contrast_column(CNMA_Data, "PREXTRA_TX", "PREXTRA_COMP", PREXTRA)
  CNMA_Data %>% count(PREXTRA_TX, PREXTRA_COMP, PREXTRA) %>% print(n = Inf)
  
  CNMA_Data <- make_contrast_column(CNMA_Data, "BX_TX", "BX_COMP", BX)
  CNMA_Data %>% count(BX_TX, BX_COMP, BX) %>% print(n = Inf)  
  
  CNMA_Data <- make_contrast_column(CNMA_Data, "WXA_TX", "WXA_COMP", WXA)
  CNMA_Data %>% count(WXA_TX, WXA_COMP, WXA) %>% print(n = Inf)
  
  CNMA_Data <- make_contrast_column(CNMA_Data, "WXP_TX", "WXP_COMP", WXP)
  CNMA_Data %>% count(WXP_TX, WXP_COMP, WXP) %>% print(n = Inf)  

  CNMA_Data <- make_contrast_column(CNMA_Data, "MSS_TX", "MSS_COMP", MSS)
  CNMA_Data %>% count(MSS_TX, MSS_COMP, MSS) %>% print(n = Inf)
  
  CNMA_Data <- make_contrast_column(CNMA_Data, "WPS_TX", "WPS_COMP", WPS)
  CNMA_Data %>% count(WPS_TX, WPS_COMP, WPS) %>% print(n = Inf)
  
  CNMA_Data <- make_contrast_column(CNMA_Data, "WP2_TX", "WP2_COMP", WP2)
  CNMA_Data %>% count(WP2_TX, WP2_COMP, WP2) %>% print(n = Inf)  
  
  CNMA_Data <- make_contrast_column(CNMA_Data, "MS_TX", "MS_COMP", MS)
  CNMA_Data %>% count(MS_TX, MS_COMP, MS) %>% print(n = Inf)
  
  CNMA_Data <- make_contrast_column(CNMA_Data, "BFS_TX", "BFS_COMP", BFS)
  CNMA_Data %>% count(BFS_TX, BFS_COMP, BFS) %>% print(n = Inf)  
  
  CNMA_Data <- CNMA_Data %>% mutate(O_COMP=0) #Note: Create dummy "Other" component for comparison so that the contrast code functions for creating the O contrast code from O_TX, which is used for the mirrored contrasts.
  tabyl(CNMA_Data$O_COMP)
  CNMA_Data <- make_contrast_column(CNMA_Data, "O_TX", "O_COMP", O)
  CNMA_Data %>% count(O_TX, O_COMP, O) %>% print(n = Inf)  
  
  ## Check for mirrored contrasts and lone components
  
  # Note: Mirrored contrasts are those that have the exact same (bundle of) components on both sides of the contrast.
  #       Lone components are those that appear in a mirrored contrast and do not appear in any other T v BAU contrast.
  
  tabyl(CNMA_Data$intervention_component_bundle)
  tabyl(CNMA_Data$intervention_component_bundle_oth)
  tabyl(CNMA_Data$comparison_component_bundle)
  CNMA_Data %>% count(intervention_component_bundle, intervention_component_bundle_oth, comparison_component_bundle) %>% print(n = Inf) 
  CNMA_Data %>% count(O_TX, O, intervention_component_bundle, intervention_component_bundle_oth, comparison_component_bundle) %>% print(n = Inf) 
  CNMA_Data %>% filter(simple_number %in% c(27, 64, 66, 69)) %>% count(study_id, contrast_id, simple_number, O_TX, O, intervention_component_bundle, intervention_component_bundle_oth, comparison_component_bundle) %>% print(n = Inf) #<- Checking changes to component codes made late Novemeber 2026.
  
  CNMA_Data <- CNMA_Data %>% mutate(intervention_component_bundle_clean = str_replace_all(intervention_component_bundle, "_TX", ""))
  CNMA_Data <- CNMA_Data %>% mutate(intervention_component_bundle_oth_clean = str_replace_all(intervention_component_bundle_oth, "_TX", ""))
  CNMA_Data <- CNMA_Data %>% mutate(comparison_component_bundle_clean = str_replace_all(comparison_component_bundle, "_COMP", ""))
  tabyl(CNMA_Data$intervention_component_bundle_clean)
  tabyl(CNMA_Data$intervention_component_bundle_oth_clean)
  tabyl(CNMA_Data$comparison_component_bundle_clean)
  CNMA_Data %>% count(intervention_component_bundle_clean, intervention_component_bundle_oth_clean, comparison_component_bundle_clean) %>% print(n = Inf)
  CNMA_Data %>% count(O_TX, O, intervention_component_bundle_clean, intervention_component_bundle_oth_clean, comparison_component_bundle_clean) %>% print(n = Inf)
  CNMA_Data %>% filter(simple_number %in% c(27, 64, 66, 69)) %>% count(study_id, contrast_id, simple_number, O_TX, O, intervention_component_bundle_clean, intervention_component_bundle_oth_clean, comparison_component_bundle_clean) %>% print(n = Inf) #<- Checking changes to component codes made late Novemeber 2026.
  
  CNMA_Data <- CNMA_Data %>% mutate(intervention_component_bundle_clean = str_replace_all(intervention_component_bundle_clean, " \\+ ", "."))
  CNMA_Data <- CNMA_Data %>% mutate(intervention_component_bundle_oth_clean = str_replace_all(intervention_component_bundle_oth_clean, " \\+ ", "."))
  CNMA_Data <- CNMA_Data %>% mutate(comparison_component_bundle_clean = str_replace_all(comparison_component_bundle_clean, " \\+ ", "."))
  tabyl(CNMA_Data$intervention_component_bundle_clean)
  tabyl(CNMA_Data$intervention_component_bundle_oth_clean)
  tabyl(CNMA_Data$comparison_component_bundle_clean)
  CNMA_Data %>% count(intervention_component_bundle_clean, intervention_component_bundle_oth_clean, comparison_component_bundle_clean) %>% print(n = Inf)
  CNMA_Data %>% count(O_TX, O, intervention_component_bundle_clean, intervention_component_bundle_oth_clean, comparison_component_bundle_clean) %>% print(n = Inf)  
  CNMA_Data %>% filter(simple_number %in% c(27, 64, 66, 69)) %>% count(study_id, contrast_id, simple_number, O_TX, O, intervention_component_bundle_clean, intervention_component_bundle_oth_clean, comparison_component_bundle_clean) %>% print(n = Inf) #<- Checking changes to component codes made late Novemeber 2026.
  
  
  CNMA_Data <- CNMA_Data %>% mutate(mirrored_contrast = if_else(intervention_component_bundle_clean == comparison_component_bundle_clean, "YES", "NO"))
  tabyl(CNMA_Data$mirrored_contrast)
  CNMA_Data %>% count(mirrored_contrast, intervention_component_bundle_clean, intervention_component_bundle_oth_clean, comparison_component_bundle_clean) %>% print(n = Inf)
  CNMA_Data %>% count(mirrored_contrast, intervention_component_bundle_clean, intervention_component_bundle_oth_clean, comparison_component_bundle_clean, O_TX, O) %>% print(n = Inf)
  CNMA_Data %>% count(mirrored_contrast, O_TX, O) %>% print(n = Inf)
  
    ### Create dataset without mirrored contrasts
    CNMA_Data_nomirrors <- CNMA_Data %>% filter(mirrored_contrast == "NO")
    tabyl(CNMA_Data_nomirrors$mirrored_contrast)
    CNMA_Data_nomirrors %>% count(mirrored_contrast, intervention_component_bundle_clean, intervention_component_bundle_oth_clean, comparison_component_bundle_clean) %>% print(n = Inf)
    CNMA_Data_nomirrors %>% count(mirrored_contrast, O_TX, O) %>% print(n = Inf)
    
    ### Look for lone compnents
    CNMA_Data_lc <- CNMA_Data %>% dplyr::select(mirrored_contrast, intervention_component_bundle_clean, comparison_component_bundle_clean)
    CNMA_Data_lc <- CNMA_Data_lc %>% arrange(mirrored_contrast)
    print(CNMA_Data_lc, n=Inf)
      
  
#================================================================= CNMA =================================================================#
  
  
# Execute additive component network meta-analysis using a contrast-based random-effects model using BAU as the reference condition
   
    
  #################################### MIRRORED CONTRASTS INCLUDED ####################################
    
  ## Sample counts
    CNMA_Data %>% count()
    CNMA_Data_c <- CNMA_Data %>% distinct(contrast_id, .keep_all = TRUE)
    CNMA_Data_c %>% count()
    tabyl(CNMA_Data_c$mirrored_contrast)
    
  ## Add contrast matrix to dataset
    #Note: Contrast-coded columns for each component were created above.
    
  ## Calculate the variance-covariance matrix for multi-treatment studies
    V_list_cnma <- vcalc(variance, cluster= study_id, obs= es_id, rho=0.6, grp1=intervention_component_bundle, grp2=comparison_component_bundle, w1=intervention_n, w2=comparison_n, data=CNMA_Data)
    V_list_cnma    
    V_list_cnma <- data.frame(V_list_cnma)
    write_csv(V_list_cnma, file = "output/V_list_cnma.csv")
    
  ## Run additive cNMA with the unique intervention components as moderators  
    
    ### Fit additive CNMA model
    
      #### CNMA with "Other" component included for mirrored contrasts
      res_mod_cnma <- rma.mv(effect_size, V_list_cnma, 
                                 # mods = ~ NL + N + R + RV + ME + VT + WTS + SV + FF + FO + BR + MR + PREXTRA + BX + WXA + WXP + MSS + WPS + WP2 + BFS - 1, # Full list of available contrast-coded components for reference.
                                 # mods = ~ NL + R + ME + VT + WTS + FF + BR + MR + WXA + MSS + BFS - 1, # Original shortlist of components for inlcudion in CNMA for reference.
                                 mods = ~ NL + R + ME + VT + WTS + FF + WXA + MSS + BFS + O - 1, # BAU is excluded to serve as the reference level for the comparisons.
                                 random = ~ 1 | study_id/contrast_id/es_id,
                                 rho=0.60, 
                                 data=CNMA_Data)
      summary(res_mod_cnma) 
      
      #### CNMA without "Other" component included for mirrored contrasts
      # res_mod_cnma_nooth <- rma.mv(effect_size, V_list_cnma,
      #                            # mods = ~ NL + N + R + RV + ME + VT + WTS + SV + FF + FO + BR + MR + PREXTRA + BX + WXA + WXP + MSS + WPS + WP2 + BFS - 1, # Full list of available contrast-coded components for reference.
      #                            # mods = ~ NL + R + ME + VT + WTS + FF + BR + MR + WXA + MSS + BFS - 1, # Original shortlist of components for inlcudion in CNMA for reference.
      #                            mods = ~ NL + R + ME + VT + WTS + FF + WXA + MSS + BFS - 1, # BAU is excluded to serve as the reference level for the comparisons.
      #                            random = ~ 1 | study_id/contrast_id/es_id,
      #                            rho=0.60,
      #                            data=CNMA_Data)
      # summary(res_mod_cnma_nooth)
    
    ### Estimate all pairwise differences between treatments
    contr <- data.frame(t(combn(names(coef(res_mod_cnma)), 2)))
    contr <- contrmat(contr, "X1", "X2")
    rownames(contr) <- paste(contr$X1, "-", contr$X2)
    contr <- as.matrix(contr[-c(1:2)])
    sav <- predict(res_mod_cnma, newmods=contr)
    sav[["slab"]] <- rownames(contr)
    sav
    
    ### Create league table (create diagonal matrix from output sav)
    lt_info_df <- as.data.frame(sav, optional = TRUE)
    lt_info_df <- cbind(Comparison = rownames(lt_info_df), lt_info_df)
    lt_info_df2 <- lt_info_df %>% separate_wider_delim(Comparison, delim = ' - ', names = c('comp1', 'comp2'))
    round_digits <- function(x) {
      round(x, digits = 2)
    }
    convert_to_character <- function(x) {
      as.character(x)
    }
    lt_info_df2[c("pred","ci.lb","ci.ub")] <- lapply(lt_info_df2[c("pred","ci.lb","ci.ub")], round_digits)
    lt_info_df2[c("pred","ci.lb","ci.ub")] <- lapply(lt_info_df2[c("pred","ci.lb","ci.ub")], as.character)
    lt_info_df2$ci.lb <- paste("(", lt_info_df2$ci.lb, " ,", sep= "")
    lt_info_df2$ci.ub <- paste(lt_info_df2$ci.ub, ")", sep= "")
    lt_info_df2 <- lt_info_df2 %>% unite(pred_cis, pred, ci.lb, ci.ub, sep= " ", remove = FALSE )
    print(lt_info_df2)
    lt_info_df3 <- lt_info_df2 %>% pivot_wider(id_cols= "comp1", names_from= "comp2", values_from = "pred_cis") #This creates the league table formatted as "left vs top".
    lt_info_df3 <- rename(lt_info_df3, Intervention = comp1)
    print(lt_info_df3)
    write_csv(lt_info_df3, file = "output/cnma_league_table.csv")
    
    ### Review component correlations
    res_mod_cnma_model_matrix <- model.matrix(res_mod_cnma)
    cor(res_mod_cnma_model_matrix)
    corrplot::corrplot(cor(res_mod_cnma_model_matrix))
    
    # res_mod_cnma_nooth_model_matrix <- model.matrix(res_mod_cnma_nooth)
    # cor(res_mod_cnma_nooth_model_matrix)
    # corrplot::corrplot(cor(res_mod_cnma_nooth_model_matrix))
    
    ### Create CNMA Visualizations
    
      #-> Note: The CNMA databases, both at the measure level (CNMA_data) and the contrast level (CNMA_data_c), are currently stored in wide format, with
      #         the intervention and comparison component bundles contained in separate columns. For the CNMA data visualizations below, we use the contrast-level
      #         database (CNMA_data_c) because each row represents a unique study contrast. Some contrasts contribute multiple outcome measures, and using the
      #         measure-level database would result in those study contrasts being counted multiple times when calculating component correlations.
      #         
      #         The scripts below are adapted from the supplemental materials of Freeman et al. (2023). Their approach identifies components that occur together within 
      #         intervention bundles using binary (1/0) indicators, where each column corresponds to a component and indicates whether that component is present in a given bundle. 
      #
      #         Our CNMA database already contains component columns, but these are contrast-coded (1, 0, -1) for model estimation. A value of 1 indicates that a component appears 
      #         only on the intervention side of a contrast, -1 indicates that it appears only on the comparison side, and 0 indicates either that the component is absent from both 
      #         arms or that it appears in both arms and therefore cancels out in the contrast coding. These contrast-coded variables cannot be used directly to calculate component 
      #         correlations because they do not represent simple component presence within intervention bundles. Components occurring on the comparison side of treatment-versus-treatment 
      #         contrasts would be omitted, and components appearing in both arms would be coded as 0 despite being present in the underlying bundles.
      #
      #         Therefore, we first remove the contrast-coded component columns and pivot the intervention and comparison bundles into long format so that each bundle occupies its own row 
      #         within a single component-bundle column. We then create new binary (1/0) presence indicators for each component. This ensures that all component bundles, regardless of whether 
      #         they originally appeared on the intervention or comparison side of a contrast, contribute equally to the component co-occurrence and correlation analyses.
      
      #### Pivot long so that components given together on the "comparison" side of TvsT contrasts also get included in the correlations
        
        #-> Pivot long with respect to the study arms
        CNMA_Data_c %>% count(intervention_component_bundle_oth_clean, comparison_component_bundle_clean) %>% print(n=Inf)
        CNMA_Data_c_pivotlong_pre <- CNMA_Data_c %>% dplyr::select(study_id, contrast_id, intervention_component_bundle_oth_clean, comparison_component_bundle_clean) %>% 
          rename(intervention= intervention_component_bundle_oth_clean, comparison= comparison_component_bundle_clean)
        print(CNMA_Data_c_pivotlong_pre)
        CNMA_Data_c_pivotlong_post <- CNMA_Data_c_pivotlong_pre %>% pivot_longer(c(intervention, comparison), names_to= "component_bundle_clean", values_to= "component_bundle" )
        print(CNMA_Data_c_pivotlong_post, n=Inf)
        CNMA_Data_c_pivotlong_post %>% count(component_bundle) %>% print(n=Inf)
        
        #-> Create component binaries 
        create_component_flag <- function(data, component, bundle_col = "component_bundle") {
          data %>%
            dplyr::mutate(
              !!component :=
                as.integer(
                  stringr::str_detect(
                    .data[[bundle_col]],
                    paste0("(^|\\.)", component, "(\\.|$)")
                  )
                )
            )
        }
        
        CNMA_Data_c_pivotlong_post <- create_component_flag (data = CNMA_Data_c_pivotlong_post, component = "NL")
        CNMA_Data_c_pivotlong_post <- create_component_flag (data = CNMA_Data_c_pivotlong_post, component = "R")
        CNMA_Data_c_pivotlong_post <- create_component_flag (data = CNMA_Data_c_pivotlong_post, component = "ME")
        CNMA_Data_c_pivotlong_post <- create_component_flag (data = CNMA_Data_c_pivotlong_post, component = "VT")
        CNMA_Data_c_pivotlong_post <- create_component_flag (data = CNMA_Data_c_pivotlong_post, component = "WTS")
        CNMA_Data_c_pivotlong_post <- create_component_flag (data = CNMA_Data_c_pivotlong_post, component = "FF")
        CNMA_Data_c_pivotlong_post <- create_component_flag (data = CNMA_Data_c_pivotlong_post, component = "WXA")
        CNMA_Data_c_pivotlong_post <- create_component_flag (data = CNMA_Data_c_pivotlong_post, component = "MSS")
        CNMA_Data_c_pivotlong_post <- create_component_flag (data = CNMA_Data_c_pivotlong_post, component = "BFS")
        
        CNMA_Data_c_pivotlong_post %>% count(component_bundle, NL, R, ME, VT, WTS, FF, WXA, MSS, BFS) %>% print(n=Inf)
        print(CNMA_Data_c_pivotlong_post, n=Inf)
    
     #### Create heat map of component correaltions indicating how often two components are given together

        #-> Create component labels
        labdat <- data.frame(coding1 = c("NL", "R", "ME", "VT", "WTS", "FF", "WXA", "MSS", "BFS"))
        labs <- c("NL", "R", "ME", "VT", "WTS", "FF", "WXA", "MSS", "BFS")
        
        #-> Generate object with data for plot - Which trial arms feature each component
        datas <- vector("list",2)
        for (i in 1:length(labdat$coding1)) {
          x <- as.character(labdat$coding1[i])
          lab <- as.character(labdat$coding1[i])
          datas[[i]] <- rownames(subset(CNMA_Data_c_pivotlong_post, get(x) == 1))
          names(datas)[i] <- lab
          rm(x,lab,i)
        }
        
        print(datas)
        
        #-> Check output in `datas` matches tabulations of each cmoponent
        tabyl(CNMA_Data_c_pivotlong_post$NL)
        tabyl(CNMA_Data_c_pivotlong_post$R)
        tabyl(CNMA_Data_c_pivotlong_post$ME)
        tabyl(CNMA_Data_c_pivotlong_post$VT)
        tabyl(CNMA_Data_c_pivotlong_post$WTS)
        tabyl(CNMA_Data_c_pivotlong_post$FF)
        tabyl(CNMA_Data_c_pivotlong_post$WXA)
        tabyl(CNMA_Data_c_pivotlong_post$MSS)
        tabyl(CNMA_Data_c_pivotlong_post$BFS)
        
        #-> Reduce data down to component columns and add component labels
        comp <- labdat$coding1
        x <- CNMA_Data_c_pivotlong_post[,comp]
        names(x) <- labs
        
        #-> compute phi-coefficients:
        y <- cor(x)
        
        #-> create correlation plot:
        corrplot(y, method = "color", type = "upper", diag = FALSE, 
                 tl.cex = 1, tl.col = "black",
                 number.cex = 1, number.font = 2, number.digits = 2,
                 col=COL2("PRGn"), addCoef.col="black")
        
        #-> Compare output to raw data by tabulating the number of times each intervention bundle appears across both the "treatment" and "comparison" sides of all contrasts in the data
        tabyl(CNMA_Data_c_pivotlong_post$component_bundle)
        
     #### Create heat map of the number of trial arms in which two components are both included.
        
        #-> Create component labels
        labdat <- data.frame(coding1 = c("NL", "R", "ME", "VT", "WTS", "FF", "WXA", "MSS", "BFS"))
        labs <- c("NL", "R", "ME", "VT", "WTS", "FF", "WXA", "MSS", "BFS")
        
        #   Generate object with data for plot - Which trial arms feature each component
        datas <- vector("list",2)
        for (i in 1:length(labdat$coding1)) {
          x <- as.character(labdat$coding1[i])
          lab <- as.character(labdat$coding1[i])
          datas[[i]] <- rownames(subset(CNMA_Data_c_pivotlong_post, get(x) == 1))
          names(datas)[i] <- lab
          rm(x,lab,i)
        }
        
        print(datas)
        
        #   Calculate number of components with each arm    
        comp <- labdat$coding1
        x <- CNMA_Data_c_pivotlong_post[,comp]
        x$ncomps <- apply(x,1,sum)
        
        # Number of components
        ncomps <- length(comp)
        
        # Set up empty matrix for matrix with number of pairs of component combinations
        a <- matrix(nrow = ncomps, ncol = ncomps,
                    dimnames = list(labs,labs))
        
        #   Fill in the matrix:
        for (i in 1: ncomps){
          r <- x[,comp[i]]
          for (j in 1:ncomps){
            c <- x[,comp[j]]
            a[i,j] <- with(x, sum(r==1 & c==1))
            rm(j,c)
          }
          rm(i,r)
        }
        
        # Choose colour scale for heatmap
        col_fun = colorRamp2(c(0, 30), c("white", "red"))
        
        # Create lower triangle of a heatmap
        Heatmap(a,
                name = "N arms with\ncombination\n",
                col = col_fun,
                cluster_rows = FALSE, 
                cluster_columns = FALSE, 
                row_names_side = "left", 
                row_names_max_width = unit(10, "cm"),
                row_names_gp = gpar(fontsize = 15),
                column_names_side = "bottom",
                column_names_max_height = unit(10, "cm"),
                column_names_gp = gpar(fontsize = 15),
                column_title_gp = gpar(fontsize = 16, fontface = "bold"),
                rect_gp = gpar(type = "none"),        
                cell_fun = function(j, i, x, y, w, h, fill){
                  if( i>=j ){
                    grid.rect(x, y, w, h, 
                              gp = gpar(fill = fill, col = fill))
                    grid.text(sprintf("%.0f", a[i, j]), 
                              x, y, 
                              gp = gpar(fontsize = 15))
                  }        
                }
        )
        
        #-> Compare output to raw data
        tabyl(CNMA_Data_c_pivotlong_post$NL)
        tabyl(CNMA_Data_c_pivotlong_post$R)
        tabyl(CNMA_Data_c_pivotlong_post$ME)
        tabyl(CNMA_Data_c_pivotlong_post$VT)
        tabyl(CNMA_Data_c_pivotlong_post$WTS)
        tabyl(CNMA_Data_c_pivotlong_post$FF)
        tabyl(CNMA_Data_c_pivotlong_post$WXA)
        tabyl(CNMA_Data_c_pivotlong_post$MSS)
        tabyl(CNMA_Data_c_pivotlong_post$BFS)
        
        CNMA_Data_c_pivotlong_post %>% count(NL, R)
        CNMA_Data_c_pivotlong_post %>% count(NL, ME)
        CNMA_Data_c_pivotlong_post %>% count(FF, WTS)
        CNMA_Data_c_pivotlong_post %>% count(MSS, VT)
    
      #### Create UpSet plot
        
        #-> Convert CNMA data file for visualizations from tibble to data.fram
        CNMA_Data_c_pivotlong_post_df <- as.data.frame(CNMA_Data_c_pivotlong_post)
        CNMA_Data_c_pivotlong_post_df
        
        #-> Create UpSet plot
        upset(CNMA_Data_c_pivotlong_post_df, nsets = 9, nintersects = NA, number.angles = 0, 
              point.size = 2, 
              line.size = 0.7, 
              order.by = "freq",
              matrix.color = "#1a5276",
              main.bar.color = "#6c3483",
              sets.bar.color = "#138d75",
              set_size.show = TRUE,
              mainbar.y.label = "No. of Trial Arms featuring combination",
              sets.x.label = "No. of Trial Arms featuring component",
              mainbar.y.max = 18,
              text.scale = 1.15)
        
        #-> Compare output to raw data
        tabyl(CNMA_Data_c_pivotlong_post_df$WXA)
        tabyl(CNMA_Data_c_pivotlong_post_df$ME)
        tabyl(CNMA_Data_c_pivotlong_post_df$NL)
        tabyl(CNMA_Data_c_pivotlong_post_df$WTS)
        tabyl(CNMA_Data_c_pivotlong_post_df$BFS)
        tabyl(CNMA_Data_c_pivotlong_post_df$FF)
        tabyl(CNMA_Data_c_pivotlong_post_df$MSS)
        tabyl(CNMA_Data_c_pivotlong_post_df$VT)
        tabyl(CNMA_Data_c_pivotlong_post_df$R)
        
        tabyl(CNMA_Data_c_pivotlong_post_df$component_bundle)
        
  ## Run interaction cNMA with the unique intervention components and selected interaction terms as moderators  
    
    ### Generate interaction terms
    
      #### Function for creating interaction columns
      create_interaction_binary <- function(data, col1, col2, negative = FALSE) {
        
        col1_name <- deparse(substitute(col1))
        col2_name <- deparse(substitute(col2))
        
        new_col_name <- paste0(col1_name, "_x_", col2_name)
        
        interaction_value <- ifelse(negative, -1L, 1L)
        
        data <- data %>%
          mutate(
            !!new_col_name := case_when(
              is.na(.data[[col1_name]]) | is.na(.data[[col2_name]]) ~ NA_integer_,
              .data[[col1_name]] == 1 & .data[[col2_name]] == 1 ~ interaction_value,
              TRUE ~ 0L
            )
          )
      
        # Print crosstab
        print(
          data %>%
            count(
              !!sym(col1_name),
              !!sym(col2_name),
              !!sym(new_col_name),
              name = "n"
            )
        )
        
        return(data)
      }
      
      #### Create interaction columns using function
        
        #-> FF*MSS 
        CNMA_Data <- create_interaction_binary (
          data = CNMA_Data,
          FF_TX, MSS_TX
        )
        
        CNMA_Data <- create_interaction_binary (
          data = CNMA_Data,
          FF_COMP, MSS_COMP,
          negative= TRUE
        )
        
        CNMA_Data <- CNMA_Data %>% mutate(FF_x_MSS = FF_TX_x_MSS_TX + FF_COMP_x_MSS_COMP)
        CNMA_Data %>% count(FF_TX_x_MSS_TX, FF_COMP_x_MSS_COMP, FF_x_MSS)
        CNMA_Data %>% count(FF_x_MSS, intervention_component_bundle_oth_clean, FF_TX_x_MSS_TX, comparison_component_bundle_clean, FF_COMP_x_MSS_COMP) %>% print(n=Inf)
        
        #-> VT*MSS 
        CNMA_Data <- create_interaction_binary (
          data = CNMA_Data,
          VT_TX, MSS_TX
        )
        
        CNMA_Data <- create_interaction_binary (
          data = CNMA_Data,
          VT_COMP, MSS_COMP,
          negative= TRUE
        )
        
        CNMA_Data <- CNMA_Data %>% mutate(VT_x_MSS = VT_TX_x_MSS_TX + VT_COMP_x_MSS_COMP)
        CNMA_Data %>% count(VT_TX_x_MSS_TX, VT_COMP_x_MSS_COMP, VT_x_MSS)
        CNMA_Data %>% count(VT_x_MSS, intervention_component_bundle_oth_clean, VT_TX_x_MSS_TX, comparison_component_bundle_clean, VT_COMP_x_MSS_COMP) %>% print(n=Inf)
        
        #-> R*MSS 
        CNMA_Data <- create_interaction_binary (
          data = CNMA_Data,
          R_TX, MSS_TX
        )
        
        CNMA_Data <- create_interaction_binary (
          data = CNMA_Data,
          R_COMP, MSS_COMP,
          negative= TRUE
        )
        
        CNMA_Data <- CNMA_Data %>% mutate(R_x_MSS = R_TX_x_MSS_TX + R_COMP_x_MSS_COMP)
        CNMA_Data %>% count(R_TX_x_MSS_TX, R_COMP_x_MSS_COMP, R_x_MSS)
        CNMA_Data %>% count(R_x_MSS, intervention_component_bundle_oth_clean, R_TX_x_MSS_TX, comparison_component_bundle_clean, R_COMP_x_MSS_COMP) %>% print(n=Inf)
        
        #-> BFS*MSS 
        CNMA_Data <- create_interaction_binary (
          data = CNMA_Data,
          BFS_TX, MSS_TX
        )
        
        CNMA_Data <- create_interaction_binary (
          data = CNMA_Data,
          BFS_COMP, MSS_COMP,
          negative= TRUE
        )     
        
        CNMA_Data <- CNMA_Data %>% mutate(BFS_x_MSS = BFS_TX_x_MSS_TX + BFS_COMP_x_MSS_COMP)
        CNMA_Data %>% count(BFS_TX_x_MSS_TX, BFS_COMP_x_MSS_COMP, BFS_x_MSS)
        CNMA_Data %>% count(BFS_x_MSS, intervention_component_bundle_oth_clean, BFS_TX_x_MSS_TX, comparison_component_bundle_clean, BFS_COMP_x_MSS_COMP) %>% print(n=Inf)
        
        #-> FF*BFS 
        CNMA_Data <- create_interaction_binary (
          data = CNMA_Data,
          FF_TX, BFS_TX
        )
        
        CNMA_Data <- create_interaction_binary (
          data = CNMA_Data,
          FF_COMP, BFS_COMP,
          negative= TRUE
        )     
        
        CNMA_Data <- CNMA_Data %>% mutate(FF_x_BFS = FF_TX_x_BFS_TX + FF_COMP_x_BFS_COMP)
        CNMA_Data %>% count(FF_TX_x_BFS_TX, FF_COMP_x_BFS_COMP, FF_x_BFS)
        CNMA_Data %>% count(FF_x_BFS, intervention_component_bundle_oth_clean, FF_TX_x_BFS_TX, comparison_component_bundle_clean, FF_COMP_x_BFS_COMP) %>% print(n=Inf)
        
        
        #-> WTS*ME
        CNMA_Data <- create_interaction_binary (
          data = CNMA_Data,
          WTS_TX, ME_TX
        )
        
        CNMA_Data <- create_interaction_binary (
          data = CNMA_Data,
          WTS_COMP, ME_COMP,
          negative= TRUE
        )
        
        CNMA_Data <- CNMA_Data %>% mutate(WTS_x_ME = WTS_TX_x_ME_TX + WTS_COMP_x_ME_COMP)
        CNMA_Data %>% count(WTS_TX_x_ME_TX, WTS_COMP_x_ME_COMP, WTS_x_ME)
        CNMA_Data %>% count(WTS_x_ME, intervention_component_bundle_oth_clean, WTS_TX_x_ME_TX, comparison_component_bundle_clean, WTS_COMP_x_ME_COMP) %>% print(n=Inf)
        
        #-> NL*ME
        CNMA_Data <- create_interaction_binary (
          data = CNMA_Data,
          NL_TX, ME_TX
        )
        
        CNMA_Data <- create_interaction_binary (
          data = CNMA_Data,
          NL_COMP, ME_COMP,
          negative= TRUE
        )       
        
        CNMA_Data <- CNMA_Data %>% mutate(NL_x_ME = NL_TX_x_ME_TX + NL_COMP_x_ME_COMP)
        CNMA_Data %>% count(NL_TX_x_ME_TX, NL_COMP_x_ME_COMP, NL_x_ME)
        CNMA_Data %>% count(NL_x_ME, intervention_component_bundle_oth_clean, NL_TX_x_ME_TX, comparison_component_bundle_clean, NL_COMP_x_ME_COMP) %>% print(n=Inf)
        
        #-> MSS*ME
        CNMA_Data <- create_interaction_binary (
          data = CNMA_Data,
          MSS_TX, ME_TX
        )
        
        CNMA_Data <- create_interaction_binary (
          data = CNMA_Data,
          MSS_COMP, ME_COMP,
          negative= TRUE
        )
        
        CNMA_Data <- CNMA_Data %>% mutate(MSS_x_ME = MSS_TX_x_ME_TX + MSS_COMP_x_ME_COMP)
        CNMA_Data %>% count(MSS_TX_x_ME_TX, MSS_COMP_x_ME_COMP, MSS_x_ME)
        CNMA_Data %>% count(MSS_x_ME, intervention_component_bundle_oth_clean, MSS_TX_x_ME_TX, comparison_component_bundle_clean, MSS_COMP_x_ME_COMP) %>% print(n=Inf)
    
    ### Fit interaction CNMA models
        
      #### CNMA with "Other" component included for mirrored contrasts
        
        #-> 1. FF_x_MSS
        res_mod_cnma_int_FF_x_MSS <- rma.mv(effect_size, V_list_cnma, 
                               # mods = ~ NL + N + R + RV + ME + VT + WTS + SV + FF + FO + BR + MR + PREXTRA + BX + WXA + WXP + MSS + WPS + WP2 + BFS - 1, # Full list of available contrast-coded components for reference.
                               # mods = ~ NL + R + ME + VT + WTS + FF + BR + MR + WXA + MSS + BFS - 1, # Original shortlist of components for inlcudion in CNMA for reference.
                               mods = ~ NL + R + ME + VT + WTS + FF + WXA + MSS + BFS + O + FF_x_MSS - 1, # BAU is excluded to serve as the reference level for the comparisons.
                               random = ~ 1 | study_id/contrast_id/es_id,
                               rho=0.60, 
                               data=CNMA_Data)
        summary(res_mod_cnma_int_FF_x_MSS) 
        
        ##-> Review component correlations
        res_mod_cnma_model_matrix <- model.matrix(res_mod_cnma_int_FF_x_MSS)
        cor(res_mod_cnma_model_matrix)
        corrplot::corrplot(cor(res_mod_cnma_model_matrix))
        
        #-> 2. VT_x_MSS
        res_mod_cnma_int_VT_x_MSS <- rma.mv(effect_size, V_list_cnma, 
                                            # mods = ~ NL + N + R + RV + ME + VT + WTS + SV + FF + FO + BR + MR + PREXTRA + BX + WXA + WXP + MSS + WPS + WP2 + BFS - 1, # Full list of available contrast-coded components for reference.
                                            # mods = ~ NL + R + ME + VT + WTS + FF + BR + MR + WXA + MSS + BFS - 1, # Original shortlist of components for inlcudion in CNMA for reference.
                                            mods = ~ NL + R + ME + VT + WTS + FF + WXA + MSS + BFS + O + VT_x_MSS - 1, # BAU is excluded to serve as the reference level for the comparisons.
                                            random = ~ 1 | study_id/contrast_id/es_id,
                                            rho=0.60, 
                                            data=CNMA_Data)
        summary(res_mod_cnma_int_VT_x_MSS) 
        
        ##-> Review component correlations
        res_mod_cnma_model_matrix <- model.matrix(res_mod_cnma_int_VT_x_MSS)
        cor(res_mod_cnma_model_matrix)
        corrplot::corrplot(cor(res_mod_cnma_model_matrix))
        
        #-> 3. R_x_MSS
        res_mod_cnma_int_R_x_MSS <- rma.mv(effect_size, V_list_cnma, 
                                            # mods = ~ NL + N + R + RV + ME + VT + WTS + SV + FF + FO + BR + MR + PREXTRA + BX + WXA + WXP + MSS + WPS + WP2 + BFS - 1, # Full list of available contrast-coded components for reference.
                                            # mods = ~ NL + R + ME + VT + WTS + FF + BR + MR + WXA + MSS + BFS - 1, # Original shortlist of components for inlcudion in CNMA for reference.
                                            mods = ~ NL + R + ME + VT + WTS + FF + WXA + MSS + BFS + O + R_x_MSS - 1, # BAU is excluded to serve as the reference level for the comparisons.
                                            random = ~ 1 | study_id/contrast_id/es_id,
                                            rho=0.60, 
                                            data=CNMA_Data)
        summary(res_mod_cnma_int_R_x_MSS) 
        
        ##-> Review component correlations
        res_mod_cnma_model_matrix <- model.matrix(res_mod_cnma_int_R_x_MSS)
        cor(res_mod_cnma_model_matrix)
        corrplot::corrplot(cor(res_mod_cnma_model_matrix))
        
        #-> 4. BFS_x_MSS
        res_mod_cnma_int_BFS_x_MSS <- rma.mv(effect_size, V_list_cnma, 
                                            # mods = ~ NL + N + R + RV + ME + VT + WTS + SV + FF + FO + BR + MR + PREXTRA + BX + WXA + WXP + MSS + WPS + WP2 + BFS - 1, # Full list of available contrast-coded components for reference.
                                            # mods = ~ NL + R + ME + VT + WTS + FF + BR + MR + WXA + MSS + BFS - 1, # Original shortlist of components for inlcudion in CNMA for reference.
                                            mods = ~ NL + R + ME + VT + WTS + FF + WXA + MSS + BFS + O + BFS_x_MSS - 1, # BAU is excluded to serve as the reference level for the comparisons.
                                            random = ~ 1 | study_id/contrast_id/es_id,
                                            rho=0.60, 
                                            data=CNMA_Data)
        summary(res_mod_cnma_int_BFS_x_MSS) 
        
        ##-> Review component correlations
        res_mod_cnma_model_matrix <- model.matrix(res_mod_cnma_int_BFS_x_MSS)
        cor(res_mod_cnma_model_matrix)
        corrplot::corrplot(cor(res_mod_cnma_model_matrix))
        
        #-> 5. FF_x_BFS
        res_mod_cnma_int_FF_x_BFS <- rma.mv(effect_size, V_list_cnma, 
                                            # mods = ~ NL + N + R + RV + ME + VT + WTS + SV + FF + FO + BR + MR + PREXTRA + BX + WXA + WXP + MSS + WPS + WP2 + BFS - 1, # Full list of available contrast-coded components for reference.
                                            # mods = ~ NL + R + ME + VT + WTS + FF + BR + MR + WXA + MSS + BFS - 1, # Original shortlist of components for inlcudion in CNMA for reference.
                                            mods = ~ NL + R + ME + VT + WTS + FF + WXA + MSS + BFS + O + FF_x_BFS - 1, # BAU is excluded to serve as the reference level for the comparisons.
                                            random = ~ 1 | study_id/contrast_id/es_id,
                                            rho=0.60, 
                                            data=CNMA_Data)
        summary(res_mod_cnma_int_FF_x_BFS) 
        
        ##-> Review component correlations
        res_mod_cnma_model_matrix <- model.matrix(res_mod_cnma_int_FF_x_BFS)
        cor(res_mod_cnma_model_matrix)
        corrplot::corrplot(cor(res_mod_cnma_model_matrix))
        
        #-> 6. WTS_x_ME
        res_mod_cnma_int_WTS_x_ME <- rma.mv(effect_size, V_list_cnma, 
                                            # mods = ~ NL + N + R + RV + ME + VT + WTS + SV + FF + FO + BR + MR + PREXTRA + BX + WXA + WXP + MSS + WPS + WP2 + BFS - 1, # Full list of available contrast-coded components for reference.
                                            # mods = ~ NL + R + ME + VT + WTS + FF + BR + MR + WXA + MSS + BFS - 1, # Original shortlist of components for inlcudion in CNMA for reference.
                                            mods = ~ NL + R + ME + VT + WTS + FF + WXA + MSS + BFS + O + WTS_x_ME - 1, # BAU is excluded to serve as the reference level for the comparisons.
                                            random = ~ 1 | study_id/contrast_id/es_id,
                                            rho=0.60, 
                                            data=CNMA_Data)
        summary(res_mod_cnma_int_WTS_x_ME) 
        
        ##-> Review component correlations
        res_mod_cnma_model_matrix <- model.matrix(res_mod_cnma_int_WTS_x_ME)
        cor(res_mod_cnma_model_matrix)
        corrplot::corrplot(cor(res_mod_cnma_model_matrix))
        
        #-> 7. NL_x_ME
        res_mod_cnma_int_NL_x_ME <- rma.mv(effect_size, V_list_cnma, 
                                            # mods = ~ NL + N + R + RV + ME + VT + WTS + SV + FF + FO + BR + MR + PREXTRA + BX + WXA + WXP + MSS + WPS + WP2 + BFS - 1, # Full list of available contrast-coded components for reference.
                                            # mods = ~ NL + R + ME + VT + WTS + FF + BR + MR + WXA + MSS + BFS - 1, # Original shortlist of components for inlcudion in CNMA for reference.
                                            mods = ~ NL + R + ME + VT + WTS + FF + WXA + MSS + BFS + O + NL_x_ME - 1, # BAU is excluded to serve as the reference level for the comparisons.
                                            random = ~ 1 | study_id/contrast_id/es_id,
                                            rho=0.60, 
                                            data=CNMA_Data)
        summary(res_mod_cnma_int_NL_x_ME) 
        
        ##-> Review component correlations
        res_mod_cnma_model_matrix <- model.matrix(res_mod_cnma_int_NL_x_ME)
        cor(res_mod_cnma_model_matrix)
        corrplot::corrplot(cor(res_mod_cnma_model_matrix))
        
        #-> 8. MSS_x_ME
        res_mod_cnma_int_MSS_x_ME <- rma.mv(effect_size, V_list_cnma, 
                                            # mods = ~ NL + N + R + RV + ME + VT + WTS + SV + FF + FO + BR + MR + PREXTRA + BX + WXA + WXP + MSS + WPS + WP2 + BFS - 1, # Full list of available contrast-coded components for reference.
                                            # mods = ~ NL + R + ME + VT + WTS + FF + BR + MR + WXA + MSS + BFS - 1, # Original shortlist of components for inlcudion in CNMA for reference.
                                            mods = ~ NL + R + ME + VT + WTS + FF + WXA + MSS + BFS + O + MSS_x_ME - 1, # BAU is excluded to serve as the reference level for the comparisons.
                                            random = ~ 1 | study_id/contrast_id/es_id,
                                            rho=0.60, 
                                            data=CNMA_Data)
        summary(res_mod_cnma_int_MSS_x_ME) 
        
        ##-> Review component correlations
        res_mod_cnma_model_matrix <- model.matrix(res_mod_cnma_int_MSS_x_ME)
        cor(res_mod_cnma_model_matrix)
        corrplot::corrplot(cor(res_mod_cnma_model_matrix))
        
     
  #################################### NO MIRRORED CONTRASTS ####################################
  # 
  # ## Sample counts
  #   CNMA_Data_nomirrors %>% count()
  #   CNMA_Data_nomirrors_c <- CNMA_Data_nomirrors %>% distinct(contrast_id, .keep_all = TRUE)
  #   CNMA_Data_nomirrors_c %>% count()
  #   tabyl(CNMA_Data_nomirrors$mirrored_contrast)
  #   tabyl(CNMA_Data_nomirrors$O)
  # 
  # ## Add contrast matrix to dataset
  #   #Note: Contrast-coded columns for each component were created above.
  # 
  # ## Calculate the variance-covariance matrix for multi-treatment studies
  #   V_list_cnma_nomirrors <- vcalc(variance, cluster= study_id, obs= es_id, rho=0.6, grp1=intervention_component_bundle, grp2=comparison_component_bundle, w1=intervention_n, w2=comparison_n, data=CNMA_Data_nomirrors)
  #   V_list_cnma_nomirrors    
  #   V_list_cnma_nomirrors <- data.frame(V_list_cnma_nomirrors)
  #   write_csv(V_list_cnma_nomirrors, file = "output/V_list_cnma_nomirrors.csv")
  # 
  # ## Run additive cNMA with the unique intervention components as moderators  
  # 
  #   ### Fit additive CNMA model
  #   res_mod_nomirrors_cnma <- rma.mv(effect_size, V_list_cnma_nomirrors, 
  #                               # mods = ~ NL + N + R + RV + ME + VT + WTS + SV + FF + FO + BR + MR + PREXTRA + BX + WXA + WXP + MSS + WPS + WP2 + BFS - 1, # Full list of available contrast-coded components for reference.
  #                               # mods = ~ NL + R + ME + VT + WTS + FF + BR + MR + WXA + MSS + BFS - 1, # Original shortlist of components for inlcudion in CNMA for reference.
  #                               mods = ~ NL + R + ME + VT + WTS + FF + WXA + MSS + BFS - 1, # BAU is excluded to serve as the reference level for the comparisons.
  #                               random = ~ 1 | study_id/contrast_id/es_id,
  #                               rho=0.60, 
  #                               data=CNMA_Data_nomirrors)
  #   summary(res_mod_nomirrors_cnma) 
  #   
  #   ### Estimate all pairwise differences between treatments
  #   contr <- data.frame(t(combn(names(coef(res_mod_nomirrors_cnma)), 2)))
  #   contr <- contrmat(contr, "X1", "X2")
  #   rownames(contr) <- paste(contr$X1, "-", contr$X2)
  #   contr <- as.matrix(contr[-c(1:2)])
  #   sav <- predict(res_mod_nomirrors_cnma, newmods=contr)
  #   sav[["slab"]] <- rownames(contr)
  #   sav
  #       
  #   ### Create league table (create diagonal matrix from output sav)
  #   lt_info_df <- as.data.frame(sav, optional = TRUE)
  #   lt_info_df <- cbind(Comparison = rownames(lt_info_df), lt_info_df)
  #   lt_info_df2 <- lt_info_df %>% separate_wider_delim(Comparison, delim = ' - ', names = c('comp1', 'comp2'))
  #   round_digits <- function(x) {
  #     round(x, digits = 2)
  #   }
  #   convert_to_character <- function(x) {
  #     as.character(x)
  #   }
  #   lt_info_df2[c("pred","ci.lb","ci.ub")] <- lapply(lt_info_df2[c("pred","ci.lb","ci.ub")], round_digits)
  #   lt_info_df2[c("pred","ci.lb","ci.ub")] <- lapply(lt_info_df2[c("pred","ci.lb","ci.ub")], as.character)
  #   lt_info_df2$ci.lb <- paste("(", lt_info_df2$ci.lb, " ,", sep= "")
  #   lt_info_df2$ci.ub <- paste(lt_info_df2$ci.ub, ")", sep= "")
  #   lt_info_df2 <- lt_info_df2 %>% unite(pred_cis, pred, ci.lb, ci.ub, sep= " ", remove = FALSE )
  #   print(lt_info_df2)
  #   lt_info_df3 <- lt_info_df2 %>% pivot_wider(id_cols= "comp1", names_from= "comp2", values_from = "pred_cis") #This creates the league table formatted as "left vs top".
  #   lt_info_df3 <- rename(lt_info_df3, Intervention = comp1)
  #   print(lt_info_df3)
  #   write_csv(lt_info_df3, file = "output/cnma_league_table_nomirrors.csv")
  #   
    
#================================================================= NMA =================================================================#    
    
    
# Execute network meta-analysis (NMA) using a contrast-based random-effects model using BAU as the reference condition
    
  #################################### MIRRORED CONTRASTS ####################################
    
  ## Create NMA analysis dataset
    #-> Note: Need to remove the contrast-coded component columns because some of the interventions are comprised of single components. 
    #         If the contrast-coded component columns are not removed, the contrmat function below will create a duplicate column for any component that is itelf its own "component bundle" 
    #         that will not be equal to the contrast-coded component column of the same name. We don't want to mix these columns up in the NMA moderators below.
    NMA_Data_temp <- CNMA_Data %>% dplyr::select(-(NL:O))   
    
  ## Add contrast matrix to dataset
    NMA_Data <- contrmat(NMA_Data_temp, grp1="intervention_component_bundle_oth_clean", grp2="comparison_component_bundle_clean")
    #NMA_Data_nooth <- contrmat(NMA_Data_temp, grp1="intervention_component_bundle_clean", grp2="comparison_component_bundle_clean")
    
  ## Calculate the variance-covariance matrix for multi-treatment studies
    V_list_nma <- vcalc(variance, cluster= study_id, obs= es_id, rho=0.6, grp1=intervention_component_bundle_oth, grp2=comparison_component_bundle, w1=intervention_n, w2=comparison_n, data=NMA_Data)
    V_list_nma   
    V_list_nma <- data.frame(V_list_nma)
    #write_csv(V_list_nma, 'V_list_nma')
    
    # V_list_nma_nooth <- vcalc(variance, cluster= study_id, obs= es_id, rho=0.6, grp1=intervention_component_bundle, grp2=comparison_component_bundle, w1=intervention_n, w2=comparison_n, data=NMA_Data)
    # V_list_nma_nooth    
    # V_list_nma_nooth <- data.frame(V_list_nma_nooth)
    #write_csv(V_list_nma_nooth, 'V_list_nma_nooth')
    
  ##Run standard NMA with the unique interventions bundles as moderators
    
    ### Fit NMA model assuming consistency (tau^2_omega=0)
    
      #### NMA with "Other" component included for mirrored contrasts
      tabyl(NMA_Data$intervention_component_bundle_oth_clean)
      tabyl(NMA_Data$comparison_component_bundle_clean)
      res_mod_nma <- rma.mv(effect_size, V_list_nma, 
                              mods = ~ FF  + FF.BFS +  FF.MSS + FF.MSS.BFS +  ME.FF.MSS.BFS + ME.VT.WXA + ME.VT.WXA.O + MSS + MSS.O + NL.R + NL.R.FF.BFS + NL.R.ME.VT.WTS.FF.MSS + NL.R.ME.VT.WTS.MSS +
                                        NL.R.VT.FF.WXA.MSS + NL.R.VT.O + NL.R.VT + NL.R.VT.WTS.FF.MSS + NL.R.VT.WTS.FF.MSS.BFS + NL.R.VT.WTS.FF.MSS.BFS.O + NL.R.VT.WTS.FF.MSS.O + NL.R.VT.WTS.MSS +
                                        R + R.BFS + R.BFS.O + R.FF.BFS + R.FF.BFS.O + R.FF.MSS + R.FF.MSS.BFS + R.ME.VT.MSS + R.MSS + R.VT + R.VT.BFS + R.VT.BFS.O + R.VT.FF.BFS +
                                        R.VT.FF.MSS.BFS + R.VT.FF.MSS.BFS.O + R.VT.FF.WXA.MSS.BFS + R.VT.MSS + R.VT.MSS.BFS + R.VT.MSS.BFS.O + R.VT.WTS.FF.MSS + R.VT.WTS.FF.WXA.MSS.BFS +
                                        R.VT.WTS.MSS + R.VT.WXA.MSS + R.WTS.FF.BFS + R.WTS.FF.MSS.BFS + VT + VT.MSS + VT.MSS.O + WTS.FF
                                     - 1, # BAU is excluded to serve as the reference level for the comparisons.
                              #random = ~ 1 | study_id/es_id,
                              random = ~ 1 | study_id/contrast_id/es_id,
                              rho=0.60, 
                              data=NMA_Data)
      summary(res_mod_nma) 
      
      #### NMA with "Other" component included for mirrored contrasts
      # tabyl(NMA_Data_nooth$intervention_component_bundle_clean)
      # tabyl(NMA_Data_nooth$comparison_component_bundle_clean)
      # res_mod_nma_nooth <- rma.mv(effect_size, V_list_nma_nooth,
      #                                 mods = ~ FF + FF.BFS + FF.MSS + FF.MSS.BFS + ME.FF.MSS.BFS + ME.VT.WXA + MSS + NL.R + NL.R.FF.BFS + NL.R.ME.VT.WTS.FF.MSS + NL.R.ME.VT.WTS.MSS + NL.R.VT + NL.R.VT.FF.WXA.MSS + NL.R.VT.WTS.FF.MSS + NL.R.VT.WTS.FF.MSS.BFS +
      #                                          NL.R.VT.WTS.MSS + R + R.BFS + R.FF.BFS + R.FF.MSS + R.FF.MSS.BFS + R.ME.VT.MSS + R.MSS + R.VT + R.VT.BFS + R.VT.FF.BFS + R.VT.FF.MSS.BFS + R.VT.FF.WXA.MSS.BFS + R.VT.MSS + R.VT.MSS.BFS + R.VT.WTS.FF.MSS +
      #                                          R.VT.WTS.FF.WXA.MSS.BFS + R.VT.WTS.MSS + R.VT.WXA.MSS + R.WTS.FF.BFS + R.WTS.FF.MSS.BFS + VT + VT.MSS + WTS.FF
      #                                         - 1, # BAU is excluded to serve as the reference level for the comparisons.
      #                                 #random = ~ 1 | study_id/es_id,
      #                                 random = ~ 1 | study_id/contrast_id/es_id,
      #                                 rho=0.60,
      #                                 data=NMA_Data_nooth)
      # summary(res_mod_nma_nooth)
    
    ### Estimate all pairwise differences between treatments
    contr <- data.frame(t(combn(names(coef(res_mod_nma)), 2)))
    contr <- contrmat(contr, "X1", "X2")
    rownames(contr) <- paste(contr$X1, "-", contr$X2)
    contr <- as.matrix(contr[-c(1:2)])
    sav <- predict(res_mod_nma, newmods=contr)
    sav[["slab"]] <- rownames(contr)
    sav
    
    ### Create league table (create diagonal matrix from output sav)
    lt_info_df <- as.data.frame(sav, optional = TRUE)
    lt_info_df <- cbind(Comparison = rownames(lt_info_df), lt_info_df)
    lt_info_df2 <- lt_info_df %>% separate_wider_delim(Comparison, delim = ' - ', names = c('comp1', 'comp2'))
    round_digits <- function(x) {
      round(x, digits = 2)
    }
    convert_to_character <- function(x) {
      as.character(x)
    }
    lt_info_df2[c("pred","ci.lb","ci.ub")] <- lapply(lt_info_df2[c("pred","ci.lb","ci.ub")], round_digits)
    lt_info_df2[c("pred","ci.lb","ci.ub")] <- lapply(lt_info_df2[c("pred","ci.lb","ci.ub")], as.character)
    lt_info_df2$ci.lb <- paste("(", lt_info_df2$ci.lb, " ,", sep= "")
    lt_info_df2$ci.ub <- paste(lt_info_df2$ci.ub, ")", sep= "")
    lt_info_df2 <- lt_info_df2 %>% unite(pred_cis, pred, ci.lb, ci.ub, sep= " ", remove = FALSE )
    print(lt_info_df2)
    lt_info_df3 <- lt_info_df2 %>% pivot_wider(id_cols= "comp1", names_from= "comp2", values_from = "pred_cis") #This creates the league table formatted as "left vs top".
    lt_info_df3 <- rename(lt_info_df3, Intervention = comp1)
    print(lt_info_df3)
    write_csv(lt_info_df3, file = "output/nma_league_table.csv")
    
    ### Compute p-values
    contr <- data.frame(t(combn(c(names(coef(res_mod_nma)),"BAU"), 2))) # add "BAU" to contrast matrix / Likely to remove this from output/forest plot
    contr <- contrmat(contr, "X1", "X2", last="BAU", append=FALSE)
    b <- c(coef(res_mod_nma),0) # add 0 for 'BAU' (the "reference treatment" excluded from the mods argument of the rma.mv function executing the NMA above)
    vb <- bldiag(vcov(res_mod_nma),0) # add 0 row/column for 'BAU' (the "reference treatment" excluded from the mods argument of the rma.mv function executing the NMA above)
    pvals <- apply(contr, 1, function(x) pnorm((x%*%b) / sqrt(t(x)%*%vb%*%x)))
    pvals
    
    ### Create table of p-values
    tab <- vec2mat(pvals, corr=FALSE)
    tab[lower.tri(tab)] <- t((1 - tab)[lower.tri(tab)])
    rownames(tab) <- colnames(tab) <- colnames(contr)
    round(tab, 2) # Like Table 2 in the following: https://bmcmedresmethodol.biomedcentral.com/articles/10.1186/s12874-015-0060-8/tables/2
    
    ### Compute the P-scores
    pscores <- cbind(round(sort(apply(tab, 1, mean, na.rm=TRUE), decreasing=TRUE), 3))
    pscores
    
    ### Add P-scores to model output object
    res_mod_nma_df <- tidy(res_mod_nma, conf.int = TRUE)
    pscores_df <- cbind(term = rownames(pscores), as.data.frame(pscores))
    res_mod_nma_pscore <- res_mod_nma_df %>% left_join(pscores_df, by = c("term"))
    res_mod_nma_pscore <- res_mod_nma_pscore %>% rename(intervention = term, se = std.error, zval = statistic, pval = p.value, ci.lb = conf.low, ci.ub = conf.high,  Pscore = V1)
    print(res_mod_nma_pscore, n=Inf)
    res_mod_nma_pscore <- res_mod_nma_pscore %>% arrange(desc(Pscore))
    print(res_mod_nma_pscore, n=Inf)        
    
    ### Create network graph
    
    ### Note: The data are currently in a contrast-based, "wide" format in which each contrast is an observation 
    ###       (i.e., intervention and comparison assignments of each contrast are in separate columns of the same row.)
    ###       Need to reshape the data "long" to an arm-based format in which the two assignment groups (intervention/comparison)
    ###       are in separate rows of the same column grouped by contrast ID across those rows. This facilitates the pairing of intervention/comparison 
    ###       groups for the creation of the (weighted) edges of the network graph.
    
      #### Review data in contrast-based wide format before reshape for comparison with data after reshape (as a desk check)
      NMA_Data_short <- NMA_Data_temp %>% dplyr::select(study_id, contrast_id, intervention_component_bundle_oth, comparison_component_bundle_clean, measure_name, es_id, effect_size)
      print(NMA_Data_short) #Example rows of the contrast-based wide format. Compare to the long format printed below.
      
      #### Each unique contrast within each unique study should only be counted once when weighting the network connections between each unique contrast combination of intervention versus comparison in the network graph.
      #### Because there can be multiple measures within multiple domains within each unique contrast within each unique study, we need to reduce the data set to one observation per unique contrast within each unique study 
      #### so that a contrast with more domains/measures than another contrast is not overweighted in the visualization of the network connections (re the relative thicknesses of the "edges" between the I/C nodes in the network graph).
      NMA_Data_temp %>% count(study_id, contrast_id)
      NMA_data_analysis_subset3 <- NMA_Data_temp %>% distinct(study_id, contrast_id, .keep_all = TRUE)
      NMA_data_analysis_subset3 %>% count(study_id, contrast_id)
      NMA_data_analysis_subset3 %>% count()
      NMA_data_analysis_subset4 <- NMA_data_analysis_subset3 %>% dplyr::select(study_id, contrast_id, intervention_component_bundle_oth, comparison_component_bundle_clean, measure_name, es_id, effect_size)
      NMA_data_analysis_subset4 <- NMA_data_analysis_subset4 %>% unite("int_comp" , c(intervention_component_bundle_oth,comparison_component_bundle_clean), remove = FALSE)
      tabyl(NMA_data_analysis_subset4$int_comp) #The relative number of observations (n) for the intervention_BAU contrasts in this table should match the relative thicknesses of the lines (called "edges") in the network graph.
      
      #### Reshape data to arm-based long format
      NMA_data_analysis_subset_long <- pivot_longer(NMA_data_analysis_subset3, c(intervention_component_bundle_oth_clean, comparison_component_bundle_clean), names_to = "assignment_I_C", values_to = "intervention_comparison")
      
      #### Review data in arm-based long format after reshape for comparison with data before reshape (as a desk check)
      NMA_data_analysis_subset_long2 <- NMA_data_analysis_subset_long %>% dplyr::select(study_id, contrast_id, assignment_I_C, intervention_comparison, measure_name, es_id, effect_size)
      print(NMA_data_analysis_subset_long2) #Example rows of the arm-based long format. Compare to the wide format printed above.
      
      #### Create the table of intervention/comparison pairs for creating the network graph with igraph
      dat_igraph <- NMA_data_analysis_subset_long
      dat_igraph$intervention_comparison <- as.character(dat_igraph$intervention_comparison)
      pairs <- data.frame(do.call(rbind, lapply(split(dat_igraph$intervention_comparison, dat_igraph$contrast_id), function(x) t(combn(x,2)))), stringsAsFactors=FALSE)
      print(pairs)
      pairs$X1 <- factor(pairs$X1, levels=sort(unique(dat_igraph$intervention_comparison)))
      pairs$X2 <- factor(pairs$X2, levels=sort(unique(dat_igraph$intervention_comparison)))
      tab <- table(pairs[,1], pairs[,2])
      tab
      
      #### Creating the network graph with igraph
      set.seed(3524)
      g <- graph_from_adjacency_matrix(tab, mode = "plus", weighted=TRUE, diag=FALSE)
      plot(g, edge.curved=FALSE, 
           layout=layout_in_circle(g), vertex.size=6, vertex.label.font=1, vertex.label.cex = 0.75, vertex.label.dist=.9)
      
      # num_students_icW_long3
      # num_students_icW_long4 <- num_students_icW_long3 %>% mutate(sum_num_students_bundle2= if_else((intervention_comparison=="NL.FF.RS" | intervention_comparison=="VF.RS"),num_students*2,num_students))
      # num_students_icW_long4 <- num_students_icW_long4 %>% mutate(sum_num_students_bundle2= if_else((intervention_comparison=="FF" | intervention_comparison=="VF.FF.RS"),sum_num_students_bundle2*1.5,sum_num_students_bundle2))
      # #num_students_icW_long4 <- num_students_icW_long3 %>% mutate(sum_num_students_bundle2= sum_num_students_bundle)
      # num_students_icW_long4 <- num_students_icW_long4 %>% mutate(dist=c(0,1.75,0,1.5,2.5,0,-2,-2))
      # num_students_icW_long4 <- num_students_icW_long4 %>% mutate(color=c("lightgray","royalblue1","burlywood1","red","green","azure1","yellow","pink"))
      # num_students_icW_long4 <- num_students_icW_long4 %>% mutate(intervention_comparison= ifelse(intervention_comparison == "BAU", "Control", intervention_comparison))
      # num_students_icW_long4
      # 
      # plot(g, edge.curved=FALSE, edge.width=E(g)$weight,
      #      layout=layout_in_circle(g, order=c("BAU","FF","FF+RS","NL+FF+RS","NL+RS","RS","VF+FF+RS","VF+RS")),
      #      vertex.size=(num_students_icW_long4$sum_num_students_bundle2)/50, vertex.color=num_students_icW_long4$color, 
      #      vertex.label.color="black", vertex.label.font=2, vertex.label=num_students_icW_long4$intervention_comparison, vertex.label.dist=num_students_icW_long4$dist)  

    
  #################################### NO MIRRORED CONTRASTS ####################################
      
  # ## Create NMA analysis dataset- no mirrors
  #     #-> Note: Need to remove the contrast-coded component columns becasue some of the interventions are comprised of single components. 
  #     #         If the contrast-coded component columns are not removed, the contrmat function below will create an duplicate column for any component that is itelf its own "component bundle" 
  #     #         that will not be equal to the contrast-coded component column of the same name. We don't want to mix these columns up in the NMA moderators below.
  #     
  #   NMA_Data_nomirrors <- CNMA_Data_nomirrors %>% dplyr::select(-(NL:O))  
  #   
  # ## Add contrast matrix to dataset
  #   NMA_Data_nomirrors <- contrmat(NMA_Data_nomirrors, grp1="intervention_component_bundle_clean", grp2="comparison_component_bundle_clean")
  #   #write_csv(NMA_Data_nomirrors, file = "NMA_Data_nomirrors.csv")
  #   
  # ## Calculate the variance-covariance matrix for multi-treatment studies
  #   V_list_nma_nomirrors <- vcalc(variance, cluster= study_id, obs= es_id, rho=0.6, grp1=intervention_component_bundle_clean, grp2=comparison_component_bundle_clean, w1=intervention_n, w2=comparison_n, data=NMA_Data_nomirrors)
  #   V_list_nma_nomirrors    
  #   V_list_nma_nomirrors <- data.frame(V_list_nma_nomirrors)
  #   #write_csv(V_list_icW_nomirrors, 'V_list_icW_nomirrors.csv')
  #   
  # ##Run standard NMA with the unique interventions bundles as moderators
  #   
  #   ### Fit NMA model assuming consistency (tau^2_omega=0)
  #   tabyl(NMA_Data_nomirrors$intervention_component_bundle_clean)
  #   tabyl(NMA_Data_nomirrors$comparison_component_bundle_clean)
  #   res_mod_nomirrors_nma <- rma.mv(effect_size, V_list_nma_nomirrors, 
  #                              mods = ~ FF + FF.BFS + FF.MSS + FF.MSS.BFS + ME.FF.MSS.BFS + ME.VT.WXA + MSS + NL.R + NL.R.FF.BFS + NL.R.ME.VT.WTS.FF.MSS + NL.R.ME.VT.WTS.MSS + NL.R.VT.FF.WXA.MSS + NL.R.VT.WTS.FF.MSS + NL.R.VT.WTS.FF.MSS.BFS +
  #                              NL.R.VT.WTS.MSS + R + R.BFS + R.FF.BFS + R.FF.MSS + R.FF.MSS.BFS + R.ME.VT.MSS + R.MSS + R.VT + R.VT.BFS + R.VT.FF.BFS + R.VT.FF.MSS.BFS + R.VT.FF.WXA.MSS.BFS + R.VT.MSS + R.VT.MSS.BFS + R.VT.WTS.FF.MSS +
  #                              R.VT.WTS.FF.WXA.MSS.BFS + R.VT.WTS.MSS + R.VT.WXA.MSS + R.WTS.FF.BFS + R.WTS.FF.MSS.BFS + VT + VT.MSS + WTS.FF 
  #                              - 1, # BAU is excluded to serve as the reference level for the comparisons.
  #                              #random = ~ 1 | study_id/es_id,
  #                              random = ~ 1 | study_id/contrast_id/es_id,
  #                              rho=0.60, 
  #                              data=NMA_Data_nomirrors)
  #   summary(res_mod_nomirrors_nma) 
  #   
  #   ### Estimate all pairwise differences between treatments
  #   contr <- data.frame(t(combn(names(coef(res_mod_nomirrors_nma)), 2)))
  #   contr <- contrmat(contr, "X1", "X2")
  #   rownames(contr) <- paste(contr$X1, "-", contr$X2)
  #   contr <- as.matrix(contr[-c(1:2)])
  #   sav <- predict(res_mod_nomirrors_nma, newmods=contr)
  #   sav[["slab"]] <- rownames(contr)
  #   sav
  #   
  #   ### Create league table (create diagonal matrix from output sav)
  #   lt_info_df <- as.data.frame(sav, optional = TRUE)
  #   lt_info_df <- cbind(Comparison = rownames(lt_info_df), lt_info_df)
  #   lt_info_df2 <- lt_info_df %>% separate_wider_delim(Comparison, delim = ' - ', names = c('comp1', 'comp2'))
  #   round_digits <- function(x) {
  #     round(x, digits = 2)
  #   }
  #   convert_to_character <- function(x) {
  #     as.character(x)
  #   }
  #   lt_info_df2[c("pred","ci.lb","ci.ub")] <- lapply(lt_info_df2[c("pred","ci.lb","ci.ub")], round_digits)
  #   lt_info_df2[c("pred","ci.lb","ci.ub")] <- lapply(lt_info_df2[c("pred","ci.lb","ci.ub")], as.character)
  #   lt_info_df2$ci.lb <- paste("(", lt_info_df2$ci.lb, " ,", sep= "")
  #   lt_info_df2$ci.ub <- paste(lt_info_df2$ci.ub, ")", sep= "")
  #   lt_info_df2 <- lt_info_df2 %>% unite(pred_cis, pred, ci.lb, ci.ub, sep= " ", remove = FALSE )
  #   print(lt_info_df2)
  #   lt_info_df3 <- lt_info_df2 %>% pivot_wider(id_cols= "comp1", names_from= "comp2", values_from = "pred_cis") #This creates the league table formatted as "left vs top".
  #   lt_info_df3 <- rename(lt_info_df3, Intervention = comp1)
  #   print(lt_info_df3)
  #   write_csv(lt_info_df3, file = "output/nma_league_table_nomirrors.csv")
  #   
  #   ### Compute p-values
  #   contr <- data.frame(t(combn(c(names(coef(res_mod_nomirrors_nma)),"BAU"), 2))) # add "BAU" to contrast matrix / Likely to remove this from output/forest plot
  #   contr <- contrmat(contr, "X1", "X2", last="BAU", append=FALSE)
  #   b <- c(coef(res_mod_nomirrors_nma),0) # add 0 for 'BAU' (the "reference treatment" excluded from the mods argument of the rma.mv function executing the NMA above)
  #   vb <- bldiag(vcov(res_mod_nomirrors_nma),0) # add 0 row/column for 'BAU' (the "reference treatment" excluded from the mods argument of the rma.mv function executing the NMA above)
  #   pvals <- apply(contr, 1, function(x) pnorm((x%*%b) / sqrt(t(x)%*%vb%*%x)))
  #   pvals
  #   
  #   ### Create table of p-values
  #   tab <- vec2mat(pvals, corr=FALSE)
  #   tab[lower.tri(tab)] <- t((1 - tab)[lower.tri(tab)])
  #   rownames(tab) <- colnames(tab) <- colnames(contr)
  #   round(tab, 2) # Like Table 2 in the following: https://bmcmedresmethodol.biomedcentral.com/articles/10.1186/s12874-015-0060-8/tables/2
  #   
  #   ### Compute the P-scores
  #   pscores <- cbind(round(sort(apply(tab, 1, mean, na.rm=TRUE), decreasing=TRUE), 3))
  #   pscores
  #   
  #   ### Add P-scores to model output object
  #   res_mod_nomirrors_nma_df <- tidy(res_mod_nomirrors_nma, conf.int = TRUE)
  #   pscores_df <- cbind(term = rownames(pscores), as.data.frame(pscores))
  #   res_mod_nomirrors_nma_pscore <- res_mod_nomirrors_nma_df %>% left_join(pscores_df, by = c("term"))
  #   res_mod_nomirrors_nma_pscore <- res_mod_nomirrors_nma_pscore %>% rename(intervention = term, se = std.error, zval = statistic, pval = p.value, ci.lb = conf.low, ci.ub = conf.high,  Pscore = V1)
  #   print(res_mod_nomirrors_nma_pscore, n=Inf)
  #   res_mod_nomirrors_nma_pscore <- res_mod_nomirrors_nma_pscore %>% arrange(desc(Pscore))
  #   print(res_mod_nomirrors_nma_pscore, n=Inf)    