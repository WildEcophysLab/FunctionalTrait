rm(list=ls())
library(tidyverse)
library(here)

# ==============================================================================
# OBJECT DICTIONARY (DATA LEVEL, PURPOSE & PROCESSING STAGE)
# ==============================================================================
# - clean_common_name / match_avonet_species, AVONET matching, and trait fallback.
# - ebird_taxa: [Species/taxa reference, raw-standardized] eBird 2024 taxonomy table.
# - avo: [Individual specimens, raw-selected] AVONET raw measurement records (kept untouched).
# - avo_supply: [Species/taxa traits, raw-trimmed] AVONET supplementary trait & body mass table.
# - smf: [Flock-species observations, cleaned-enriched] 2019-2020 SMF survey records with standardized names and scientific names.
# - fc: [Flock-species observations, cleaned-enriched] 2024-2025 FC survey records with harmonized names and scientific names.
# - ebird_smf / ebird_fc: [Species/taxa subsets, filtered] eBird rows matching SMF or FC common names.
# - manual_sci_smf / manual_sci_fc: [Species/taxa lookup, manual override] Scientific name overrides where field common names diverge from eBird 2024.
# - taxonomic_bridge_smf / taxonomic_bridge_fc: [Species/taxa bridge, lookup] Crosswalks mapping manual/alternate scientific names to eBird scientific names.
# - avonet_smf / avonet_fc: [Individual specimens, matched & rescued] AVONET records matched to SMF/FC species plus rescued Pteruthius flaviscapis rows.
# - avonet_combined: [Individual specimens, cleaned & enriched] Combined SMF+FC AVONET specimen rows with non-empty traits and attached body Mass.
# - mass_lookup: [Species/taxa lookup, deduplicated] Unique Species3-to-Mass lookup derived from supplementary trait data.
# - avonet_mean_combined: [Species summaries, aggregated] Per-species trait means, SDs, sample counts, and mean Mass across combined AVONET records.
# - smf_cols / fc_cols: [Schema vectors, reference] Ordered column lists defining survey variables to retain.
# - combined_flocks: [Flock-species observations, merged] Combined SMF and FC flock records with source tags.
# - dup_flocks: [Flock diagnostics, validation check] Flock IDs spanning more than one distinct elevation.

# ==============================================================================
# 0. HELPER FUNCTIONS ----
# ==============================================================================

# 0.1 Standardize common names to PascalCase while preserving existing CamelCase/PascalCase
clean_common_name <- function(x) {
  x_chr <- as.character(x)
  
  x_chr %>%
    str_replace_all("['’]", "") %>%               # remove apostrophes
    str_replace_all("([a-z])([A-Z])", "\\1 \\2") %>% # split camelCase/PascalCase boundaries
    str_replace_all("[-_\\s]+", " ") %>%           # normalize hyphens, underscores, and spaces
    str_trim() %>%
    str_to_title() %>%                               # capitalize start of each word
    str_replace_all("\\s+", "") %>%                 # collapse into PascalCase
    str_replace_all("Gray", "Grey")                  # harmonize US/UK spelling
}

# 0.2 Priority-based AVONET matching with taxonomic bridge fallback and full traceability
match_avonet_species <- function(avo_df, ebird_subset, bridge_df, target_species) {
  ebird_lookup <- ebird_subset %>%
    filter(!is.na(SCI_NAME), !is.na(PRIMARY_COM_NAME)) %>%
    distinct(SCI_NAME, PRIMARY_COM_NAME)
  
  bridge_lookup <- bridge_df %>%
    filter(!is.na(manual_scientific), !is.na(ebird_scientific)) %>%
    distinct(manual_scientific, ebird_scientific)
  
  avo_df %>%
    # Priority 1: Species2_eBird (direct)
    left_join(ebird_lookup %>% rename(common_p1 = PRIMARY_COM_NAME),
              by = c("Species2_eBird" = "SCI_NAME")) %>%
    # Priority 2: eBird.species.group (direct)
    left_join(ebird_lookup %>% rename(common_p2 = PRIMARY_COM_NAME),
              by = c("eBird.species.group" = "SCI_NAME")) %>%
    # Priority 3: Species1_BirdLife (direct, then bridged)
    left_join(ebird_lookup %>% rename(common_p3_direct = PRIMARY_COM_NAME),
              by = c("Species1_BirdLife" = "SCI_NAME")) %>%
    left_join(bridge_lookup %>% rename(ebird_p3 = ebird_scientific),
              by = c("Species1_BirdLife" = "manual_scientific")) %>%
    left_join(ebird_lookup %>% rename(common_p3_bridge = PRIMARY_COM_NAME),
              by = c("ebird_p3" = "SCI_NAME")) %>%
    # Priority 4: Species3_BirdTree (direct, then bridged)
    left_join(ebird_lookup %>% rename(common_p4_direct = PRIMARY_COM_NAME),
              by = c("Species3_BirdTree" = "SCI_NAME")) %>%
    left_join(bridge_lookup %>% rename(ebird_p4 = ebird_scientific),
              by = c("Species3_BirdTree" = "manual_scientific")) %>%
    left_join(ebird_lookup %>% rename(common_p4_bridge = PRIMARY_COM_NAME),
              by = c("ebird_p4" = "SCI_NAME")) %>%
    mutate(
      common_name = coalesce(
        common_p1, common_p2,
        common_p3_direct, common_p3_bridge,
        common_p4_direct, common_p4_bridge
      ),
      match_source = case_when(
        !is.na(common_p1)        ~ "Species2_eBird (direct)",
        !is.na(common_p2)        ~ "eBird.species.group (direct)",
        !is.na(common_p3_direct) ~ "Species1_BirdLife (direct)",
        !is.na(common_p3_bridge) ~ "Species1_BirdLife (bridged)",
        !is.na(common_p4_direct) ~ "Species3_BirdTree (direct)",
        !is.na(common_p4_bridge) ~ "Species3_BirdTree (bridged)",
        TRUE                     ~ "Unmatched"
      ),
      ebird_sci_resolved = case_when(
        !is.na(common_p1)        ~ Species2_eBird,
        !is.na(common_p2)        ~ eBird.species.group,
        !is.na(common_p3_direct) ~ Species1_BirdLife,
        !is.na(common_p3_bridge) ~ ebird_p3,
        !is.na(common_p4_direct) ~ Species3_BirdTree,
        !is.na(common_p4_bridge) ~ ebird_p4,
        TRUE                     ~ NA_character_
      )
    ) %>%
    select(-matches("^common_p[0-9]"), -matches("^ebird_p[0-9]")) %>%
    filter(common_name %in% target_species)
}

# ==============================================================================
# 1. DATA IMPORT AND CLEANING ----
# ==============================================================================

# 1.1 Import eBird taxonomy reference (species/taxa level)
ebird_taxa<- read.csv(here("..", "..", "raw_field_datasheets", "eBird_taxonomy_v2024.csv")) %>%
  select(any_of(c("PRIMARY_COM_NAME", "SCI_NAME", "ORDER", "FAMILY", "SPECIES_GROUP"))) %>%
  mutate(PRIMARY_COM_NAME = clean_common_name(PRIMARY_COM_NAME))

# 1.2 Import AVONET raw and supplementary trait datasets (individual specimen & species trait levels)
avo_cols <- c(
  "common_name", "Avibase.ID", "Species1_BirdLife", "Species2_eBird",
  "eBird.species.group", "Species3_BirdTree", "Data.type", "Source",
  "Specimen.number", "Sex", "Age", "Locality", "Country_WRI", "Country",
  "Beak.Length_Culmen", "Beak.Length_Nares", "Beak.Width", "Beak.Depth",
  "Tarsus.Length", "Wing.Length", "Kipps.Distance", "Secondary1",
  "Hand.wing.Index", "Tail.Length", "Measurer", "Protocol", "Publication"
)

avo <- read.csv(here("..", "..", "raw_field_datasheets", "AVONET_Raw_Data.csv")) %>%
  select(any_of(avo_cols)) %>%
  mutate(across(c(Species1_BirdLife, Species2_eBird, eBird.species.group, Species3_BirdTree), trimws))

avo_supply <- read.csv(here("..", "..", "raw_field_datasheets", "Supplementary_dataset.Trait_Data.csv")) %>%
  mutate(Species3 = trimws(Species3))

# 1.3 Clean SMF field data (2019-2020 flock-species observations)
smf <- read.csv(here("..", "..", "data_files","Extra", "sarthak_2019_20_mf_data_updated.csv")) %>%
  mutate(species = clean_common_name(species), flock_id_unique = paste0("2019_", flock_id))
smf$scientific_name<-NULL

# 1.4 Clean FC field data (2024-2025 flock-species observations)
fc <- read.csv(here("..", "..", "data_files","Extra", "flock_composition_data_cleaned.csv")) %>%
  mutate(species = clean_common_name(species),
         # Harmonize known common name variants from Code #1 & Code #2
         species = case_when(
           species == "BlackThroatedFulvetta" ~ "BlackFacedFulvetta",
           species == "YellowBelliedFantail"  ~ "YellowBelliedFairyFantail",
           species == "WhitstlersWarbler"     ~ "WhistlersWarbler",
           species == "GreyCheckedWarbler"    ~ "GreyCheekedWarbler",
           TRUE ~ species),
         flock_id_unique = paste0("2024_", flock_id))
fc$scientific_name<-NULL

# --- CHECK 1: Row counts, unique species, flocks, and data levels after import/cleaning ---
message("[Check 1 | Level: taxa reference] ebird_taxa rows: ", nrow(ebird_taxa),
        " | unique SCI_NAME: ", n_distinct(ebird_taxa$SCI_NAME))
message("[Check 1 | Level: individual specimens] avo rows: ", nrow(avo))
message("[Check 1 | Level: species/taxa traits] avo_supply rows: ", nrow(avo_supply),
        " | unique Species3: ", n_distinct(avo_supply$Species3))
message("[Check 1 | Level: flock-species obs] smf rows: ", nrow(smf),
        " | unique flocks: ", n_distinct(smf$flock_id_unique),
        " | unique species: ", n_distinct(smf$species))
message("[Check 1 | Level: flock-species obs] fc rows: ", nrow(fc),
        " | unique flocks: ", n_distinct(fc$flock_id_unique),
        " | unique species: ", n_distinct(fc$species))

# ==============================================================================
# 2. ASSIGN & VERIFY SCIENTIFIC NAMES FOR FIELD SURVEYS ----
# ==============================================================================

# 2.1 Subset eBird taxonomy to common names present in SMF and FC surveys
ebird_smf <- ebird_taxa %>% filter(PRIMARY_COM_NAME %in% smf$species)
ebird_fc  <- ebird_taxa %>% filter(PRIMARY_COM_NAME %in% fc$species)

# 2.2 Define manual scientific name overrides for SMF
manual_sci_smf <- tibble::tribble(
  ~species,                    ~SCI_NAME_manual,
  "RufousHeadedParrotbill",    "Psittiparus bakeri",
  "PaleBilledParrotbill",      "Paradoxornis atrosuperciliaris",
  "GreyHeadedWarbler",         "Basileuterus griseiceps",
  "WhiteBrowedShrikeBabbler",  "Pteruthius aeralatus",
  "StriatedBulbul",            "Alcurus striatus",
  "GreyHeadedParrotbill",      "Paradoxornis gularis"
)

# 2.3 Define manual scientific name overrides for FC
manual_sci_fc <- tibble::tribble(
  ~species,                    ~SCI_NAME_manual,
  "GreyHeadedParrotbill",      "Psittiparus gularis",
  "GreyHeadedCanaryFlycatcher","Culicicapa ceylonensis",
  "GreyHeadedWoodpecker",      "Picus canus",
  "WhistlersWarbler",          "Phylloscopus whistleri",
  "GreyHoodedWarbler",         "Phylloscopus xanthoschistos",
  "YellowBelliedFairyFantail", "Chelidorhynx hypoxanthus",
  "GreyCheekedWarbler",        "Phylloscopus poliogenys",
  "GreyThroatedBabbler",       "Stachyris nigriceps",
  "RufousVentedLaughingthrush","Pterorhinus gularis",
  "WhiteBrowedShrikeBabbler",  "Pteruthius aeralatus",
  "RufousFrontedBabbler",      "Cyanoderma rufifrons",
  "WhiteBreastedParrotbill",   "Paradoxornis ruficeps",
  "GreyChinnedMinivet",        "Pericrocotus solaris",
  "WhiteNapedYuhina",          "Yuhina bakeri",
  "BlackCrownedScimitarBabbler","Pomatorhinus ferruginosus",
  "BeautifulNuthatch",         "Sitta formosa",
  "GreySidedLaughingthrush",   "Pterorhinus caerulatus",
  "BlueWingedLaughingthrush",  "Trochalopteron squamatum",
  "RustyFlankedTreecreeper",   "Certhia nipalensis",
  "GreyBelliedTesia",          "Tesia cyaniventer",
  "CrimsonNapedWoodpecker",    "Dryobates cathpharius",
  "ShortBilledMinivet",        "Pericrocotus brevirostris",
  "StripedThroatedYuhina",     "Yuhina gularis",
  "BrownThroatedFulvetta",     "Fulvetta ludlowi",
  "YellowBelliedFlowerpecker", "Dicaeum melanoxanthum",
  "GreyCrestedTit",            "Lophophanes dichrous",
  "StreakThroatedBarwing",     "Actinodura waldeni",
  "RufousNapedTit",            "Periparus rufonuchalis"
)

# 2.4 Attach scientific names to SMF (manual overrides take precedence over eBird lookup)
smf <- smf %>%
  select(-any_of("scientific_name")) %>%
  left_join(ebird_smf %>% distinct(PRIMARY_COM_NAME, SCI_NAME),
            by = c("species" = "PRIMARY_COM_NAME")) %>%
  left_join(manual_sci_smf, by = "species") %>%
  mutate(scientific_name = coalesce(SCI_NAME_manual, SCI_NAME)) %>%
  select(-SCI_NAME, -SCI_NAME_manual)

# 2.5 Attach scientific names to FC (manual overrides take precedence over eBird lookup)
fc <- fc %>%
  select(-any_of("scientific_name")) %>%
  left_join(ebird_fc %>% distinct(PRIMARY_COM_NAME, SCI_NAME),
            by = c("species" = "PRIMARY_COM_NAME")) %>%
  left_join(manual_sci_fc, by = "species") %>%
  mutate(scientific_name = coalesce(SCI_NAME_manual, SCI_NAME)) %>%
  select(-SCI_NAME, -SCI_NAME_manual)

# 2.6 Diagnostic check for any remaining unmatched species
message("Unmatched SMF species: ", paste(unique(smf$species[is.na(smf$scientific_name)]), collapse = ", "))
message("Unmatched FC species: ",  paste(unique(fc$species[is.na(fc$scientific_name)]), collapse = ", "))

# --- CHECK 2: Row counts, unique scientific names, and unmatched species ---
message("[Check 2 | Level: flock-species obs] smf rows: ", nrow(smf),
        " | unique scientific_name: ", n_distinct(smf$scientific_name, na.rm = TRUE),
        " | NA scientific_name rows: ", sum(is.na(smf$scientific_name)))
message("[Check 2 | Level: flock-species obs] fc rows: ", nrow(fc),
        " | unique scientific_name: ", n_distinct(fc$scientific_name, na.rm = TRUE),
        " | NA scientific_name rows: ", sum(is.na(fc$scientific_name)))

# ==============================================================================
# 3. MATCH AVONET TRAITS TO SMF & FC VIA TAXONOMIC BRIDGES ----
# ==============================================================================

# 3.1 Define SMF taxonomic bridge crosswalks for fallback scientific name resolution
taxonomic_bridge_smf <- tibble::tribble(
  ~manual_scientific,              ~ebird_scientific,           ~common_name,
  "Psittiparus bakeri",            "Paradoxornis bakeri",       "RufousHeadedParrotbill",
  "Paradoxornis atrosuperciliaris","Suthora atrosuperciliaris", "PaleBilledParrotbill",
  "Basileuterus griseiceps",       "Myiothlypis griseiceps",    "GreyHeadedWarbler",
  "Pteruthius aeralatus",          "Pteruthius aeralatus",      "WhiteBrowedShrikeBabbler",
  "Alcurus striatus",              "Alcurus striatus",          "StriatedBulbul",
  "Paradoxornis gularis",          "Paradoxornis gularis",      "GreyHeadedParrotbill"
)

# 3.2 Define FC taxonomic bridge crosswalks for fallback scientific name resolution
taxonomic_bridge_fc <- tibble::tribble(
  ~manual_scientific,       ~ebird_scientific,          ~common_name,
  "Pteruthius aeralatus",   "Pteruthius aeralatus",     "WhiteBrowedShrikeBabbler",
  "Paradoxornis unicolor",  "Paradoxornis unicolor",    "BrownParrotbill",
  "Paradoxornis gularis",   "Paradoxornis gularis",     "GreyHeadedParrotbill",
  "Paradoxornis ruficeps",  "Paradoxornis ruficeps",    "WhiteBreastedParrotbill",
  "Dicaeum melanozanthum",  "Pachyglossa melanozantha", "YellowBelliedFlowerpecker"
)

# 3.3 Match individual AVONET specimen rows to SMF and FC target species
avonet_smf <- match_avonet_species(avo, ebird_smf, taxonomic_bridge_smf, unique(smf$species)) %>%
  mutate(dataset_source = "SMF")

avonet_fc <- match_avonet_species(avo, ebird_fc, taxonomic_bridge_fc, unique(fc$species)) %>%
  mutate(dataset_source = "FC")

# 3.4 Rescue WhiteBrowedShrikeBabbler from supplementary dataset where missing in raw AVONET
rescue_wbsb <- function(df, supply_df, source_label) {
  wbsb <- supply_df %>%
    filter(Species3 == "Pteruthius flaviscapis") %>%
    rename(Hand.wing.Index = any_of("Hand.Wing.Index")) %>%
    mutate(
      common_name        = "WhiteBrowedShrikeBabbler",
      ebird_sci_resolved = "Pteruthius flaviscapis",
      match_source       = "Supplementary_dataset (rescued)",
      dataset_source     = source_label
    )
  
  common_cols <- intersect(colnames(df), colnames(wbsb))
  wbsb_aligned <- wbsb %>% select(all_of(common_cols))
  wbsb_aligned[setdiff(colnames(df), common_cols)] <- NA
  
  bind_rows(df, wbsb_aligned)
}

avonet_smf <- rescue_wbsb(avonet_smf, avo_supply, "SMF")
avonet_fc  <- rescue_wbsb(avonet_fc,  avo_supply, "FC")

# --- CHECK 3: Specimen counts, matched species coverage, and unmatched survey species ---
message("[Check 3 | Level: individual specimens] avonet_smf rows: ", nrow(avonet_smf),
        " | matched common_name: ", n_distinct(avonet_smf$common_name, na.rm = TRUE),
        " / ", n_distinct(smf$species), " SMF species")
message("[Check 3 | Level: individual specimens] avonet_fc rows: ", nrow(avonet_fc),
        " | matched common_name: ", n_distinct(avonet_fc$common_name, na.rm = TRUE),
        " / ", n_distinct(fc$species), " FC species")
message("[Check 3 | Unmatched SMF in avonet_smf]: ",
        paste(setdiff(unique(smf$species), unique(avonet_smf$common_name)), collapse = ", "))
message("[Check 3 | Unmatched FC in avonet_fc]: ",
        paste(setdiff(unique(fc$species), unique(avonet_fc$common_name)), collapse = ", "))

# ==============================================================================
# 4. CLEAN TRAITS, ATTACH BODY MASS & COMPUTE SPECIES SUMMARIES ----
# ==============================================================================

trait_cols <- c(
  "Beak.Length_Culmen", "Beak.Length_Nares", "Beak.Width", "Beak.Depth",
  "Tarsus.Length", "Wing.Length", "Kipps.Distance", "Secondary1",
  "Hand.wing.Index", "Tail.Length")

# 4.1 Combine SMF and FC AVONET records; drop rows only if ALL 10 traits are NA (from Code #1)
avonet_combined <- bind_rows(avonet_smf, avonet_fc) %>%
  filter(!if_all(all_of(trait_cols), is.na))

# 4.2 Attach Mass from supplementary dataset using ordered taxonomic fallback
mass_lookup <- avo_supply %>%
  filter(!is.na(Species3), !is.na(Mass)) %>%
  distinct(Species3, .keep_all = TRUE) %>%
  select(Species3, Mass)

avonet_combined <- avonet_combined %>%
  mutate(Mass = coalesce(
    mass_lookup$Mass[match(ebird_sci_resolved,  mass_lookup$Species3)],
    mass_lookup$Mass[match(Species2_eBird,      mass_lookup$Species3)],
    mass_lookup$Mass[match(eBird.species.group, mass_lookup$Species3)],
    mass_lookup$Mass[match(Species1_BirdLife,   mass_lookup$Species3)],
    mass_lookup$Mass[match(Species3_BirdTree,   mass_lookup$Species3)]))

# 4.3 Compute per-species mean, SD, sample count, and mean Mass
avonet_mean_combined <- avonet_combined %>%
  group_by(common_name, ebird_sci_resolved) %>%
  summarise(
    across(
      all_of(trait_cols),
      list(
        mean = ~mean(.x, na.rm = TRUE),
        sd   = ~sd(.x, na.rm = TRUE)),.names = "{.col}_{.fn}"),
    Mass_mean = mean(Mass, na.rm = TRUE),
    n_samples = n(),.groups   = "drop")

# --- CHECK 4: Specimen-to-species aggregation, Mass coverage, and unmatched species ---
all_survey_species <- union(unique(smf$species), unique(fc$species))
message("[Check 4 | Level: individual specimens] avonet_combined rows: ", nrow(avonet_combined),
        " | non-NA Mass rows: ", sum(!is.na(avonet_combined$Mass)),
        " | unique common_name: ", n_distinct(avonet_combined$common_name, na.rm = TRUE))
message("[Check 4 | Level: species summaries] avonet_mean_combined rows: ", nrow(avonet_mean_combined),
        " | species missing from combined surveys: ",
        paste(setdiff(all_survey_species, unique(avonet_mean_combined$common_name)), collapse = ", "))

# ==============================================================================
# 5. MERGE FIELD SURVEYS & VALIDATE FLOCK IDs ----
# ==============================================================================

smf_cols <- c("date", "time", "flock_id", "flock_id_unique", "plot", "species",
              "scientific_name", "max_ind", "min_ind", "call", "strata",
              "elevation", "Cano_level")

fc_cols  <- c("date", "year", "month", "day", "time", "flock_id", "flock_id_unique",
              "plot", "species", "scientific_name", "max_ind", "min_ind",
              "call", "strata", "elevation", "Cano_level")

combined_flocks <- bind_rows(
  smf %>% select(any_of(smf_cols)) %>% mutate(source = "SMF"),
  fc  %>% select(any_of(fc_cols))  %>% mutate(source = "FC")
)

# Check if any flock_id_unique spans multiple elevations (adapted from Code #1)
dup_flocks <- combined_flocks %>%
  group_by(flock_id_unique) %>%
  summarise(unique_elevations = n_distinct(elevation), .groups = "drop") %>%
  filter(unique_elevations > 1)

if (nrow(dup_flocks) > 0) {
  warning("Flocks spanning multiple elevations detected: ",
          paste(dup_flocks$flock_id_unique, collapse = ", "))
}

# --- CHECK 5: Merged flock-species row counts, flock counts, and elevation validation ---
message("[Check 5 | Level: flock-species obs] combined_flocks rows: ", nrow(combined_flocks),
        " (expected: ", nrow(smf) + nrow(fc), ")",
        " | unique flock_id_unique: ", n_distinct(combined_flocks$flock_id_unique),
        " | unique species: ", n_distinct(combined_flocks$species))
message("[Check 5 | Level: flock diagnostics] multi-elevation flocks count: ", nrow(dup_flocks))

# ==============================================================================
# 6. EXPORT CLEANED OUTPUTS ----
# ==============================================================================

#out_dir <- here("..", "..", "data_files", "ready_data")
#dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

#write.csv(ebird_fc,             file.path(out_dir, "ebird_fc.csv"),                     row.names = FALSE)
#write.csv(avonet_smf,           file.path(out_dir, "avonet_smf.csv"),                   row.names = FALSE)
#write.csv(avonet_fc,            file.path(out_dir, "avonet_fc.csv"),                    row.names = FALSE)
#write.csv(avonet_combined,      file.path(out_dir, "avonet_combined.csv"),              row.names = FALSE)
#write.csv(avonet_mean_combined, file.path(out_dir, "avonet_mean_combined.csv"),         row.names = FALSE)
#write.csv(combined_flocks,      file.path(out_dir, "flockcomposition_19_20_24_25.csv"), row.names = FALSE)