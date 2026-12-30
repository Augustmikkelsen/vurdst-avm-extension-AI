# =============================================================================
# Initial data extraction
# =============================================================================
#
# This script performs the initial data extraction for the analysis.
#
# It loads the data deliveries received by Vurderingsstyrelsen. Each delivery
# contains properties at a specific valuation date together with sales observed
# during the preceding six years. The current analysis uses deliveries for
# 1 January 2020 and 1 January 2024, so the combined sales population covers
# the period from 1 January 2014 to 1 January 2024.
#
# The script extracts:
#
#   1. Danish properties as of 1 January 2024
#   2. Danish property sales from 1 January 2014 to 1 January 2024
#   3. Danish lot sales from 1 January 2014 to 1 January 2024
#
# Properties, property sales, and lot sales are extracted using internal
# Vurderingsstyrelsen helper functions. The resulting data sets are restricted
# to the variables needed for the subsequent analysis. Duplicate sales arising
# from overlapping data deliveries are removed.
#
# For sales observations the data is enriched with a list of sales flag, which indicate the type of sale and the view over ocean and lake variables are furthermore updated using the corresponding
# variables from the 2024 property data, which contains more up-to-date
# information. Lastly, all three data sets are enriched with selected
# geographic variables.
#
# The script saves three data sets:
#
#   - vurderingsejendomme.rds: Danish properties as of 1 January 2024.
#
#   - ejendomssalg.rds: Danish property sales from 1 January 2014 to 1 January 2024.
#
#   - grundsalg.rds: Danish lot sales from 1 January 2014 to 1 January 2024.
#
# These files are the inputs of data-raw/02_build_dataset.Rmd. They are published
# on Zenodo (see data/README.md) and are not in this repository.
# =============================================================================

#konstant and core are internal Vurderingsstyrelsen packages
if (!requireNamespace("konstant", quietly = TRUE)) {devtools::install(konstant_path, upgrade = "never")}
if (!requireNamespace("core", quietly = TRUE)) {devtools::install(core_path, upgrade = "never")}
library(konstant)
library(core)
library(dplyr)
library(stringr)
library(future)
library(purrr)
library(furrr)


variable <- c("salg_id_ice",
              "vurderingsejendom_id_ice",
              "delgrund.delgrund_ids",
              "enhed.enhed_id_ice",
              "df_virkningstid",
              "region_nr",
              "region_navn",
              "landsdel_nr",
              "landsdel_navn",
              "kommune_navn",
              "kommunetype",
              "salg.koebsdato",
              "salg.ialtkoebesum",
              "salg.ejendomkategori",
              "salg_flag",
              "salg.anmeldelseidentifikator",
              "salg.flereejendommeindikator",
              "salg.ubebyggetgrund",
              "salg.bygningsforholdkode",
              "delgrund.registeret_areal_uden_vej",
              "delgrund.arealberegnet",
              "delgrund.beskyttelseslinier_andel",
              "delgrund.alle_bygninger_paa_delgrunden",
              "delgrund.alle_deljordstykke_id_ices",
              "delgrund.samlet_landzoneareal",
              "delgrund.samlet_byzoneareal",
              "delgrund.samlet_sommerhuszoneareal",
              "delgrund.samlet_udenzoneareal",
              "delgrund.enheder_per_delgrund",
              "delgrund.jordstykker_per_delgrund",
              "delgrund.deljordstykker_per_delgrund",
              "delgrund.zone",
              "delgrund.unikke_plananvendelser",
              "bygning.bygning_id_ice",
              "bygning.opfoerelsesaar",
              "bygning.omtilbygningsaar",
              "bygning.tagdaekningsmateriale",
              "bygning.supltagdaekningsmateriale",
              "bygning.ydervaeggensmateriale",
              "bygning.suplydervaeggensmateriale",
              "bygning.varmeinstallation",
              "bygning.supplerendevarme",
              "bygning.bygningsanvendelse",
              "bygning.samlet_boligareal",
              "bygning.samletbygningsareal",
              "bygning.samlet_erhvervsareal",
              "bygning.andetareal",
              "bygning.antal_etager",
              "bygning.bebyggetareal",
              "bygning.ejerforholdskode",
              "vurinfo.vurderingsejendom_id",
              "vurinfo.kommunenummer",
              "vurinfo.ejendomsnummer",
              "vurinfo.adresse.koordinatoest",
              "vurinfo.adresse.koordinatnord",
              "vurinfo.registreretareal_fratrukket_vejareal",
              "vurinfo.afstand_kyst",
              "vurinfo.afstand_naermeste_trafikvejgennemfart_trafikfordeling",
              "vurinfo.afstand_motorvej_motortrafikvej",
              "vurinfo.afstand_stor_soe",
              "vurinfo.areal_samlet_skov",
              "vurinfo.afstand_jernbane_any",
              "vurinfo.afstand_stort_vandloeb",
              "vurinfo.afstand_vindmoelle_any",
              "vurinfo.afstand_station_any",
              "vurinfo.udsigtslaengde_hav",
              "vurinfo.udsigtslaengde_soe",
              "vurinfo.oe_beliggenhed",
              "vurinfo.vurbenyttelseskode",
              "vurinfo.antal_delgrunde",
              "vurinfo.antal_enheder",
              "vurinfo.antal_sfer",
              "vurinfo.antal_bfer",
              "enhed.areal_til_beboelse",
              "enhed.areal_til_erhverv",
              "enhed.andetareal",
              "enhed.boligtype",
              "enhed.enhedsanvendelse",
              "enhed.antal_badevaerelser",
              "enhed.antal_vaerelser",
              "enhed.antal_vaerelser_til_erhverv",
              "enhed.antal_vandskylledetoiletter",
              "enhed.badeforhold",
              "enhed.koekkenforhold",
              "enhed.opvarmningsmiddel",
              "enhed.varmeinstallation",
              "enhed.toiletforhold",
              "enhed.supplerendevarme",
              "delgrund.deljordstykke")


process_vurderingsejendomme_chunk <- function(file) {


  data <- indlaes_vurderingsejendomme(file,
                                      trim = TRUE,
                                      salgsdata = FALSE)

  enheder <- udtraek_nestede_elementer(data = data,
                                       list_col = "vurderingsenheder",
                                       subelementer = "enhed")

  delgrunde <- udtraek_nestede_elementer(data = data,
                                         list_col = "vurderingsgrunde",
                                         subelementer = "delgrund")

  vurinfo <- udtraek_element(data = data, col = "vurinfo")

  vurderingsejendomme <- full_join(enheder, delgrunde, by = c("vurderingsejendom_id_ice",
                                                              "delgrund.delgrund_ids",
                                                              "df_virkningstid"))

  vurderingsejendomme <- vurderingsejendomme %>%
                         mutate(delgrund.alle_jordstykke_id_ices = coalesce(delgrund.alle_jordstykke_id_ices.x, delgrund.alle_jordstykke_id_ices.y),
                                delgrund.arealberegnet = coalesce(delgrund.arealberegnet.x, delgrund.arealberegnet.y),
                                delgrund.arealberegnetudenvej = coalesce(delgrund.arealberegnetudenvej.x, delgrund.arealberegnetudenvej.y),
                                delgrund.zone = coalesce(delgrund.zone.x, delgrund.zone.y)) %>%
                         select(-c(delgrund.alle_jordstykke_id_ices.x,
                                   delgrund.alle_jordstykke_id_ices.y,
                                   delgrund.arealberegnet.x,
                                   delgrund.arealberegnet.y,
                                   delgrund.arealberegnetudenvej.x,
                                   delgrund.arealberegnetudenvej.y,
                                   delgrund.zone.x,
                                   delgrund.zone.y,
                                   subelement.x,
                                   subelement.y))

  vurderingsejendomme <- left_join(x = vurderingsejendomme,
                                   y = vurinfo,
                                   by = c("vurderingsejendom_id_ice", "df_virkningstid")) %>%
                         select(any_of(variable))

  rm(dat, enheder, delgrunde, vurinfo)
  gc()

  vurderingsejendomme
}



# -------------------------
# 1. Load property and lot sales
# -------------------------

#2020
chunks <- list.files(path = "/data/data/premodeldataflow/20250613_vuraar2020/",
                     pattern = "salg.ndjson.xz",
                     recursive = TRUE,
                     full.names = TRUE)

markedsdata <- future_map_dfr(chunks,
                              function(x) x %>%
                              indlaes_vurderingsejendomme(trim = TRUE, salgsdata = TRUE))

enheder <- udtraek_nestede_elementer(data = markedsdata,
                                     list_col = "vurderingsenheder",
                                     subelementer = "enhed",
                                     keep_cols = "salg_id_ice")

bygninger <- udtraek_nestede_elementer(data = markedsdata,
                                       list_col = "vurderingsenheder",
                                       subelementer = "bygning",
                                       keep_cols = "salg_id_ice")

tekniske_anlaeg <- udtraek_nestede_elementer(data = markedsdata,
                                             list_col = "vurderingsenheder",
                                             subelementer = "tekniskanlaeg",
                                             keep_cols = "salg_id_ice")

delgrunde <- udtraek_nestede_elementer(data = markedsdata,
                                       list_col = "vurderingsgrunde",
                                       subelementer = "delgrund",
                                       keep_cols ="salg_id_ice")

vurinfo <- udtraek_element(data = markedsdata, col = "vurinfo")

#udtraek salgsflag
vurinfo[["salg_flag"]] <- map_chr(.x = vurinfo[["salg.salg_flag"]], .f = function(x){paste(x[["flag_rule_id"]], collapse = ",")})

#saml salg
salg_2020 <- full_join(enheder, delgrunde, by = c("salg_id_ice",
                                                  "vurderingsejendom_id_ice",
                                                  "delgrund.delgrund_ids",
                                                  "df_virkningstid"))

salg_2020 <- salg_2020 %>%
             mutate(delgrund.alle_jordstykke_id_ices = coalesce(delgrund.alle_jordstykke_id_ices.x, delgrund.alle_jordstykke_id_ices.y),
                    delgrund.arealberegnet = coalesce(delgrund.arealberegnet.x, delgrund.arealberegnet.y),
                    delgrund.arealberegnetudenvej = coalesce(delgrund.arealberegnetudenvej.x, delgrund.arealberegnetudenvej.y),
                    delgrund.zone = coalesce(delgrund.zone.x, delgrund.zone.y)) %>%
             select(-c(delgrund.alle_jordstykke_id_ices.x,
                       delgrund.alle_jordstykke_id_ices.y,
                       delgrund.arealberegnet.x,
                       delgrund.arealberegnet.y,
                       delgrund.arealberegnetudenvej.x,
                       delgrund.arealberegnetudenvej.y,
                       delgrund.zone.x,
                       delgrund.zone.y,
                       subelement.x,
                       subelement.y))

#berig salg med vurinfo
salg_2020 <- left_join(x = salg_2020,
                       y = vurinfo,
                       by = c("salg_id_ice",
                              "vurderingsejendom_id_ice",
                              "df_virkningstid"))

#hent id'er paa alle typer bygninger
bygningsider <- c(enheder[["vurderingsejendom_id_ice"]],
                  bygninger[["vurderingsejendom_id_ice"]],
                  tekniske_anlaeg[["vurderingsejendom_id_ice"]])

#dan ejendomssalg
ejendomssalg_2020 <- salg_2020 %>% filter(vurderingsejendom_id_ice %in% bygningsider)


#dan grundsalg
grundsalg_2020 <- salg_2020 %>% filter(!(vurderingsejendom_id_ice %in% bygningsider))


#2024
chunks <- list.files(path = "/data/data/premodeldataflow/20250601_vuraar2024/",
                     pattern = "salg.ndjson.xz",
                     recursive = TRUE,
                     full.names = TRUE)

markedsdata <- future_map_dfr(chunks,
                              function(x) x %>%
                              indlaes_vurderingsejendomme(trim = TRUE, salgsdata = TRUE))


enheder <- udtraek_nestede_elementer(data = markedsdata,
                                     list_col = "vurderingsenheder",
                                     subelementer = "enhed",
                                     keep_cols = "salg_id_ice")


bygninger <- udtraek_nestede_elementer(data = markedsdata,
                                       list_col = "vurderingsenheder",
                                       subelementer = "bygning",
                                       keep_cols = "salg_id_ice")


tekniske_anlaeg <- udtraek_nestede_elementer(data = markedsdata,
                                             list_col = "vurderingsenheder",
                                             subelementer = "tekniskanlaeg",
                                             keep_cols = "salg_id_ice")

delgrunde <- udtraek_nestede_elementer(data = markedsdata,
                                       list_col = "vurderingsgrunde",
                                       subelementer = "delgrund",
                                       keep_cols ="salg_id_ice")

vurinfo <- udtraek_element(data = markedsdata, col = "vurinfo")

#udtraek salgsflag
vurinfo[["salg_flag"]] <- map_chr(.x = vurinfo[["salg.salg_flag"]], .f = function(x){paste(x[["flag_rule_id"]], collapse = ",")})


#saml salg
salg_2024 <- full_join(enheder, delgrunde, by = c("salg_id_ice",
                                                  "vurderingsejendom_id_ice",
                                                  "delgrund.delgrund_ids",
                                                  "df_virkningstid"))

salg_2024 <- salg_2024 %>%
             mutate(delgrund.alle_jordstykke_id_ices = coalesce(delgrund.alle_jordstykke_id_ices.x, delgrund.alle_jordstykke_id_ices.y),
                    delgrund.arealberegnet = coalesce(delgrund.arealberegnet.x, delgrund.arealberegnet.y),
                    delgrund.arealberegnetudenvej = coalesce(delgrund.arealberegnetudenvej.x, delgrund.arealberegnetudenvej.y),
                    delgrund.zone = coalesce(delgrund.zone.x, delgrund.zone.y)) %>%
             select(-c(delgrund.alle_jordstykke_id_ices.x,
                       delgrund.alle_jordstykke_id_ices.y,
                       delgrund.arealberegnet.x,
                       delgrund.arealberegnet.y,
                       delgrund.arealberegnetudenvej.x,
                       delgrund.arealberegnetudenvej.y,
                       delgrund.zone.x,
                       delgrund.zone.y,
                       subelement.x,
                       subelement.y))

#berig salg med vurinfo
salg_2024 <- left_join(x = salg_2024,
                       y = vurinfo,
                       by = c("salg_id_ice",
                              "vurderingsejendom_id_ice",
                              "df_virkningstid"))

#hent id'er paa alle typer bygninger
bygningsider <- c(enheder[["vurderingsejendom_id_ice"]],
                  bygninger[["vurderingsejendom_id_ice"]],
                  tekniske_anlaeg[["vurderingsejendom_id_ice"]])

#dan ejendomssalg
ejendomssalg_2024 <- salg_2024 %>% filter(vurderingsejendom_id_ice %in% bygningsider)


#dan grundsalg
grundsalg_2024 <- salg_2024 %>% filter(!(vurderingsejendom_id_ice %in% bygningsider))


#saml ejendomssalg og select relevante felter
ejendomssalg <- bind_rows(ejendomssalg_2020, ejendomssalg_2024) %>%
                distinct(vurinfo.vurderingsejendom_id, enhed.enhed_id_ice, delgrund.delgrund_ids, salg.koebsdato, .keep_all = TRUE) %>%
                select(any_of(variable))

#saml grundsalg og select relevante felter
grundsalg <- bind_rows(grundsalg_2020, grundsalg_2024) %>%
             distinct(vurinfo.vurderingsejendom_id, delgrund.delgrund_ids, salg.koebsdato, .keep_all = TRUE) %>%
             select(any_of(variable))

# -------------------------
# 2. Load properties
# -------------------------

chunks <- list.files(path = "/data/data/premodeldataflow/20250601_vuraar2024/",
                     pattern = "vurderingsejendomme.ndjson.xz",
                     recursive = TRUE,
                     full.names = TRUE)

vurderingsejendomme <- future_map_dfr(chunks, process_vurderingsejendomme_chunk)


# -------------------------
# 3. Enrich view variables of sales with information from properties
# -------------------------

antag_historik <- TRUE
antag_historik_felter <- c("vurinfo.udsigtslaengde_hav", "vurinfo.udsigtslaengde_soe")

if (antag_historik){

  ejendomssalg <- ejendomssalg %>%
                  left_join(vurderingsejendomme %>%
                  select(vurderingsejendom_id_ice, enhed.enhed_id_ice, delgrund.delgrund_ids, all_of(antag_historik_felter)) %>%
                  rename_with(~ paste0(.x, "_ny"), all_of(antag_historik_felter)), by = c("vurderingsejendom_id_ice", "enhed.enhed_id_ice", "delgrund.delgrund_ids")) %>%
                  mutate(vurinfo.udsigtslaengde_hav = coalesce(vurinfo.udsigtslaengde_hav_ny, vurinfo.udsigtslaengde_hav),
                         vurinfo.udsigtslaengde_soe = coalesce(vurinfo.udsigtslaengde_soe_ny, vurinfo.udsigtslaengde_soe)) %>%
                  select(-ends_with("_ny"))

  # Known error: slice(1) keeps one row of the whole table instead of one row per
  # property, so the views of lot sales are not updated. It is left as it was run,
  # because the published dataset was made this way. Section 13.5 of
  # paper2-land/analysis.Rmd shows how little it matters for Paper II.
  grundsalg <- grundsalg %>%
               left_join(vurderingsejendomme %>%
               select(vurderingsejendom_id_ice, delgrund.delgrund_ids, all_of(antag_historik_felter)) %>%
               slice(1) %>%
               rename_with(~ paste0(.x, "_ny"), all_of(antag_historik_felter)), by = c("vurderingsejendom_id_ice", "delgrund.delgrund_ids")) %>%
               mutate(vurinfo.udsigtslaengde_hav = coalesce(vurinfo.udsigtslaengde_hav_ny, vurinfo.udsigtslaengde_hav),
                      vurinfo.udsigtslaengde_soe = coalesce(vurinfo.udsigtslaengde_soe_ny, vurinfo.udsigtslaengde_soe)) %>%
               select(-ends_with("_ny"))

}


# -------------------------
# 4. Add some geographic variables
# -------------------------

geographical_subdivisions <- read.csv2(here::here("data", "geographical_subdivisions.csv"))

ejendomssalg <- left_join(ejendomssalg, geographical_subdivisions, by = c("vurinfo.kommunenummer"="kommunenummer"))
grundsalg <- left_join(grundsalg, geographical_subdivisions, by = c("vurinfo.kommunenummer"="kommunenummer"))
vurderingsejendomme <- left_join(vurderingsejendomme, geographical_subdivisions, by = c("vurinfo.kommunenummer"="kommunenummer"))

# -------------------------
# 5. Save data
# -------------------------

saveRDS(ejendomssalg, here::here("data", "ejendomssalg.rds"))
saveRDS(grundsalg, here::here("data", "grundsalg.rds"))
saveRDS(vurderingsejendomme, here::here("data", "vurderingsejendomme.rds"))

