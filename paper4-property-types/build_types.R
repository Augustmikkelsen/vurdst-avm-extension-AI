# ------------------------------------------------------------------------------
# Paper 4: sales of apartments, summer houses and houses in one table
#
#   Rscript paper4-property-types/build_types.R
#
# model_dataset.rds holds houses only, because data-raw/02_build_dataset.Rmd
# removes everything else. The unfiltered files in the same Zenodo record also
# hold apartments and summer houses. This script picks them out with cleaning
# rules that follow 02_build_dataset.Rmd as closely as the types allow, and adds
# the houses of model_dataset.rds.
#
#   Apartment     unit use 140, owned separately, in a residential block
#   Summer house  unit use 510, one house on one lot in a summer house zone
#   House         all house sales of model_dataset.rds
#
# ejendomssalg.rds is 470 MB. Reading it takes more than 16 GB of memory because
# of its nested columns, which are not used here. If output/paper4/data/
# sales_flat.rds exists, that copy without nested columns is read instead.
#
# Writes output/paper4/data/types.rds (sales), summer_lots.rds (sales of empty
# lots in summer house zones) and cleaning_steps.csv. Not tracked.
# ------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(lubridate)
})

source(here::here("R", "paths.R"))
dir_types <- paper_output_dir(file.path("paper4", "data"))
flat_file <- file.path(dir_types, "sales_flat.rds")
drop_nested <- function(x) x[!vapply(x, is.list, logical(1))]

dataset <- load_model_dataset()
source(here::here("R", "preprocess.R"))
houses <- dataset_property_sales
rm(dataset, dataset_properties, dataset_lot_sales)

if (!file.exists(flat_file)) {
  download_zenodo_files("ejendomssalg.rds")
  saveRDS(drop_nested(readRDS(file.path(dir_data, "ejendomssalg.rds"))), flat_file, compress = FALSE)
}
raw <- readRDS(flat_file)

steps <- tibble(type = character(), step = character(), sales = integer())
note <- function(data, type, step) {
  force(data)  # so that earlier steps are recorded first
  steps <<- add_row(steps, type = type, step = step, sales = nrow(data))
  data
}

# Flags for sales that are not ordinary market sales, as in 02_build_dataset.Rmd
excluded_flags <- "120|121|122|123|124|125|127|128|129|130|131|132|150|151|153|154|155|156|202|203|204"

# Rules shared by all types: one property and one unit in the sale, ordinary
# market sale, complete information, a full dwelling
single_sales <- raw %>%
  add_count(vurderingsejendom_id_ice, df_virkningstid, name = "n_property") %>%
  add_count(enhed.enhed_id_ice, df_virkningstid, name = "n_unit") %>%
  filter(n_property == 1, n_unit == 1) %>%
  add_count(salg.koebsdato, salg.anmeldelseidentifikator, salg.ialtkoebesum, vurinfo.kommunenummer, name = "n_bulk") %>%
  filter(n_bulk == 1)
rm(raw)

clean_common <- function(data, type) {
  sale_year <- function(d) as.integer(substr(d, 1, 4))
  data %>%
    note(type, "Single property and unit, no bulk sale") %>%
    filter(!salg.flereejendommeindikator, is.na(salg.bygningsforholdkode), vurinfo.antal_bfer == 1,
           is.na(bygning.ejerforholdskode), !grepl(excluded_flags, salg_flag), between(salg.ialtkoebesum, 1e5, 1.5e7)) %>%
    note(type, "Ordinary market sale") %>%
    filter(enhed.areal_til_erhverv == 0, enhed.antal_vaerelser_til_erhverv == 0,
           enhed.toiletforhold == "T", enhed.badeforhold == "V", enhed.koekkenforhold == "E",
           enhed.antal_vaerelser %in% 1:10, enhed.antal_badevaerelser %in% 1:3,
           bygning.opfoerelsesaar >= 1900, sale_year(salg.koebsdato) >= bygning.opfoerelsesaar,
           sale_year(salg.koebsdato) >= coalesce(bygning.omtilbygningsaar, 0L),
           !is.na(vurinfo.adresse.koordinatoest), !is.na(vurinfo.adresse.koordinatnord),
           !is.na(vurinfo.udsigtslaengde_hav), !is.na(vurinfo.udsigtslaengde_soe), !is.na(vurinfo.areal_samlet_skov)) %>%
    note(type, "Complete dwelling and information")
}

apartments <- single_sales %>%
  filter(enhed.enhedsanvendelse == 140) %>%
  clean_common("Apartment") %>%
  filter(vurinfo.vurbenyttelseskode == "21", salg.ejendomkategori == "EjendomKategoriEnfamiliesejendom",
         bygning.bygningsanvendelse == 140, enhed.boligtype == "1", delgrund.zone %in% 1:2,
         between(enhed.areal_til_beboelse, 20, 300), bygning.antal_etager >= 1) %>%
  note("Apartment", "Separately owned, in a residential block, 20 to 300 m2") %>%
  mutate(type = "Apartment")

summer_houses <- single_sales %>%
  filter(enhed.enhedsanvendelse == 510) %>%
  clean_common("Summer house") %>%
  filter(vurinfo.vurbenyttelseskode == "08", salg.ejendomkategori == "EjendomKategoriFritidsejendom",
         bygning.bygningsanvendelse == 510, delgrund.enheder_per_delgrund == 1, delgrund.jordstykker_per_delgrund == 1,
         vurinfo.antal_sfer == 1, delgrund.zone == 3, bygning.antal_etager %in% 1:2,
         between(vurinfo.registreretareal_fratrukket_vejareal, 100, 5000), between(enhed.areal_til_beboelse, 20, 250)) %>%
  note("Summer house", "One house on one lot in a summer house zone, 20 to 250 m2") %>%
  mutate(type = "Summer house")
rm(single_sales)

municipality_types <- c(Hovedstadskommune = "Capital", Landkommune = "Rural", Oplandskommune = "Commuter",
                        Provinsbykommune = "Provincial", Storbykommune = "Large city")
label <- function(code, labels) coalesce(unname(labels[as.character(code)]), "Other")

new_types <- bind_rows(apartments, summer_houses) %>%
  transmute(type, id = paste0("n", vurinfo.vurderingsejendom_id), sales_date = as.Date(salg.koebsdato), sales_price = salg.ialtkoebesum,
            municipality = kommune_navn, municipality_type = unname(municipality_types[kommunegruppe]),
            living_space = enhed.areal_til_beboelse, number_of_rooms = enhed.antal_vaerelser,
            number_of_bathrooms = enhed.antal_badevaerelser, number_of_floors = bygning.antal_etager,
            lot_size = if_else(type == "Apartment", 0, as.numeric(vurinfo.registreretareal_fratrukket_vejareal)),
            year_built = bygning.opfoerelsesaar,
            year_rebuilt = pmax(coalesce(bygning.omtilbygningsaar, 0L), reference_values[["year_rebuilt"]]),
            roof_type = label(bygning.tagdaekningsmateriale, c(`1` = "Roofing felt", `2` = "Roofing felt", `3` = "Fiber cement",
                                                               `4` = "Roofing tiles", `5` = "Tiles", `6` = "Metal", `7` = "Thatch")),
            wall_type = label(bygning.ydervaeggensmateriale, c(`1` = "Brick", `2` = "Lightweight concrete", `5` = "Wood", `6` = "Concrete panels")),
            heating_type = label(bygning.varmeinstallation, c(`1` = "District heating", `2` = "Central heating", `3` = "Stove",
                                                              `5` = "Heat pump", `7` = "Electric heating")),
            coordinate_east = vurinfo.adresse.koordinatoest, coordinate_north = vurinfo.adresse.koordinatnord,
            coast_distance = vurinfo.afstand_kyst, lake_distance = vurinfo.afstand_stor_soe,
            stream_distance = vurinfo.afstand_stort_vandloeb,
            road_distance = vurinfo.afstand_naermeste_trafikvejgennemfart_trafikfordeling,
            highway_distance = vurinfo.afstand_motorvej_motortrafikvej, train_station_distance = vurinfo.afstand_station_any,
            railway_distance = vurinfo.afstand_jernbane_any, windturbine_distance = vurinfo.afstand_vindmoelle_any,
            ocean_view = vurinfo.udsigtslaengde_hav, lake_view = vurinfo.udsigtslaengde_soe, forest_size = vurinfo.areal_samlet_skov)
for (v in intersect(variables_to_impute, names(new_types))) new_types[[v]] <- replace_na(as.numeric(new_types[[v]]), imputation_values[[v]])

types <- houses %>%
  transmute(type = "House", id = paste0("h", id), across(any_of(setdiff(names(new_types), c("type", "id")))),
            across(any_of(c("municipality", "municipality_type", "roof_type", "wall_type", "heating_type")), as.character)) %>%
  bind_rows(new_types) %>%
  mutate(sales_date_numeric = decimal_date(sales_date), type = factor(type, c("House", "Apartment", "Summer house")),
         across(c(municipality, municipality_type, roof_type, wall_type, heating_type), factor))
stopifnot(!anyNA(select(types, -number_of_rooms, -number_of_floors)))

saveRDS(types, file.path(dir_types, "types.rds"))

# ------------------------------------------------------------------------------
# Empty lots in summer house zones, planned for summer houses (category 6110)
# ------------------------------------------------------------------------------

download_zenodo_files("grundsalg.rds")
plan_category <- function(x) if (is.data.frame(x) && nrow(x) > 0) as.character(x$deljordstykke.specifikanvkategori[1]) else NA_character_
summer_lots <- readRDS(file.path(dir_data, "grundsalg.rds")) %>%
  filter(delgrund.zone == 3) %>%
  add_count(vurderingsejendom_id_ice, df_virkningstid, name = "n_property") %>%
  add_count(delgrund.delgrund_ids, df_virkningstid, name = "n_lot") %>%
  filter(n_property == 1, n_lot == 1) %>%
  add_count(salg.koebsdato, salg.anmeldelseidentifikator, salg.ialtkoebesum, vurinfo.kommunenummer, name = "n_bulk") %>%
  filter(n_bulk == 1) %>%
  note("Summer house lot", "Single lot, no bulk sale") %>%
  # Lots without a use code are left out. Their price level differs from that of
  # comparable lots, so they may be something else.
  filter(!salg.flereejendommeindikator, is.na(salg.bygningsforholdkode), vurinfo.antal_sfer == 1, vurinfo.antal_bfer == 1,
         vurinfo.vurbenyttelseskode == "09", delgrund.enheder_per_delgrund == 0, delgrund.jordstykker_per_delgrund == 1,
         lengths(delgrund.alle_bygninger_paa_delgrunden) == 0,
         salg.ejendomkategori %in% c("EjendomKategoriUbebyggetgrund", "EjendomKategoriFritidsejendom")) %>%
  note("Summer house lot", "One empty lot") %>%
  # The floor for houses, 100,000 kr, would cut off a tenth of these lots
  filter(!grepl(excluded_flags, salg_flag), between(salg.ialtkoebesum, 5e4, 1.5e7)) %>%
  note("Summer house lot", "Ordinary market sale") %>%
  filter(delgrund.beskyttelseslinier_andel == 0, between(vurinfo.registreretareal_fratrukket_vejareal, 300, 5000),
         grepl("6110", vapply(delgrund.deljordstykke, plan_category, "")),
         !is.na(vurinfo.adresse.koordinatoest), !is.na(vurinfo.udsigtslaengde_hav), !is.na(vurinfo.udsigtslaengde_soe)) %>%
  note("Summer house lot", "Unprotected, 300 to 5,000 m2, planned for summer houses") %>%
  transmute(id = paste0("n", vurinfo.vurderingsejendom_id), sales_date = as.Date(salg.koebsdato), sales_date_numeric = decimal_date(sales_date),
            sales_price = salg.ialtkoebesum, municipality = kommune_navn, municipality_type = unname(municipality_types[kommunegruppe]),
            lot_size = as.numeric(vurinfo.registreretareal_fratrukket_vejareal),
            coordinate_east = vurinfo.adresse.koordinatoest, coordinate_north = vurinfo.adresse.koordinatnord,
            coast_distance = vurinfo.afstand_kyst, lake_distance = vurinfo.afstand_stor_soe, stream_distance = vurinfo.afstand_stort_vandloeb,
            road_distance = vurinfo.afstand_naermeste_trafikvejgennemfart_trafikfordeling,
            highway_distance = vurinfo.afstand_motorvej_motortrafikvej, train_station_distance = vurinfo.afstand_station_any,
            railway_distance = vurinfo.afstand_jernbane_any, windturbine_distance = vurinfo.afstand_vindmoelle_any,
            ocean_view = vurinfo.udsigtslaengde_hav, lake_view = vurinfo.udsigtslaengde_soe, forest_size = coalesce(vurinfo.areal_samlet_skov, 0))
for (v in intersect(variables_to_impute, names(summer_lots))) summer_lots[[v]] <- replace_na(as.numeric(summer_lots[[v]]), imputation_values[[v]])
saveRDS(summer_lots, file.path(dir_types, "summer_lots.rds"))

write.csv(steps, file.path(dir_types, "cleaning_steps.csv"), row.names = FALSE)
print(as.data.frame(steps))
print(types %>% group_by(type) %>%
        summarise(sales = n(), properties = n_distinct(id), municipalities = n_distinct(municipality), median_price = median(sales_price),
                  median_size = median(living_space)) %>% as.data.frame())
