# Downloads every raw input of the site-file pipeline from its public source, and adds the
# hand-curated files in curated/ (not in git; copy them in from the project share first). Output is one folder per data_* task, laid out
# as that task's data/ folder, e.g. data_chirps/data/2020_01.tif.
# Parameters iso3c and year (default "all") cut the run down to one country and one year, for quick tests.

# Orderly set-up ---------------------------------------------------------------
p <- orderly::orderly_parameters(iso3c = "all", year = "all")

orderly::orderly_description(
  display = "Raw inputs",
  long = "Downloads the raw inputs of all data_* tasks from their public sources"
)

orderly::orderly_resource("curated/")

orderly::orderly_dependency(
  name = "extents",
  query = "latest()",
  files = "extents.csv"
)

tasks <- c("data_boundaries", "data_chirps", "data_dhs", "data_interventions_manual",
           "data_map", "data_un", "data_vectors", "data_who", "data_worldpop")
orderly::orderly_artefact(description = "Raw inputs, one folder per data task",
                          files = paste0(tasks, "/"))
# ------------------------------------------------------------------------------

# Versions and years: update these for each refresh ----------------------------
chirps_years <- 2000:2024
map_years <- 2000:2024
map_release <- "202508"
worldpop_years <- 2000:2030
gadm_version <- "4.1"
dhs_years <- 2010:2021
wmr <- c(g = "wmr2025_annex_4g.xlsx?sfvrsn=77f12a71_6",
         h = "wmr2025_annex_4h.xlsx?sfvrsn=723cb792_4")
# countries with sub-national boundaries (the countries with site files)
boundary_isos <- c(
  "AFG", "AGO", "BDI", "BEN", "BFA", "BGD", "BRA", "BWA", "CAF", "CIV", "CMR", "COD",
  "COG", "COL", "COM", "DJI", "ECU", "ERI", "ETH", "GAB", "GHA", "GIN", "GMB", "GNB",
  "GNQ", "GTM", "GUY", "HND", "HTI", "IDN", "IND", "KEN", "KHM", "LAO", "LBR", "MDG",
  "MLI", "MMR", "MOZ", "MRT", "MWI", "NAM", "NER", "NGA", "NIC", "PAK", "PAN", "PER",
  "PHL", "PNG", "RWA", "SDN", "SEN", "SLE", "SOM", "SSD", "SWZ", "TCD", "TGO", "THA",
  "TZA", "UGA", "VEN", "VNM", "YEM", "ZMB", "ZWE"
)
# ------------------------------------------------------------------------------

library(terra)
library(sf)
options(timeout = 3600)

isos <- read.csv("extents.csv")$iso3c
if (p$iso3c != "all") {
  isos <- p$iso3c
  boundary_isos <- p$iso3c
}
if (p$year != "all") {
  chirps_years <- map_years <- worldpop_years <- p$year
}

# Path in the output, creating its folder
out <- function(task, path) {
  f <- file.path(task, path)
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  f
}

# Download with retries, waiting 1, 2, 4, 8, 16 minutes between tries (CHIRPS rate-limits bulk
# downloads); downloads go to a temporary file unless a destination is given
fetch <- function(url, file = tempfile(fileext = paste0(".", tools::file_ext(sub("\\?.*", "", url)))),
                  tries = 6) {
  for (i in seq_len(tries)) {
    ok <- tryCatch(download.file(url, file, mode = "wb", quiet = TRUE) == 0,
                   error = function(e) FALSE)
    if (ok) return(file)
    if (i < tries) Sys.sleep(60 * 2^(i - 1))
  }
  stop("Download failed: ", url)
}

# Curated inputs (no public source) --------------------------------------------
# Hand-compiled tables, personal communications and the MAP SMC surfaces. They are not public, so
# they are kept out of git: copy curated/ in from the project share. Sources as given in
# mrc-ide/site vignettes/data_sources.Rmd and references.bib (date last accessed in brackets):
# data_vectors/
#   vector_bionomics.csv          A review of malaria vector bionomics; personal communication,
#                                 Arran Hamlet (30/08/2023)
#   pyrethroid_resistance.csv     Country level historical and future pyrethroid resistance
#                                 projections; personal communication, Thom Churcher (30/08/2023)
#   new_net_introductions.csv     Alliance for Malaria Prevention mass campaign tracker,
#                                 allianceformalariaprevention.com/itn-dashboards/mass-campaign-tracker/
#                                 (04/01/2024)
# data_dhs/
#   proportion_act.csv            DHS StatCompiler, children who took any ACT (ML_AMLD_C_ACT)
#                                 (19/07/2022)
# data_who/
#   itns_delivered_archival.csv   ITNs delivered and IRS people protected from earlier World
#   irs_people_protected_archival.csv  Malaria Reports, compiled by hand (no entry in site)
# data_interventions_manual/
#   chemoprevention_coverage.csv  SMC implementation areas, Access SMC (access-smc.org) and SMC
#                                 Alliance (smc-alliance.org), grey literature (10/01/2025)
#   rtss_trial.csv                WHO Malaria Vaccine Implementation Programme briefing 2021,
#                                 givewell.org/files/DWDA%202009/PATH/WHO_WHO_Malaria_Vaccine_Implementation_Program_Briefing_2021.pdf
#                                 (01/10/2022)
#   vaccine_doses.csv             UNICEF Supply Division Immunization Market Dashboard, malaria
#                                 vaccine deliveries, unicef.org/supply/immunization-market-dashboard
#                                 (06/01/2026)
# data_map/data/smc/              Monthly SMC coverage surfaces 2012-2022 from MAP, built from the
#                                 SMC implementation areas above (10/01/2025)
needed <- c("data_vectors/data/vector_bionomics/vector_bionomics.csv",
            "data_vectors/data/pyrethroid_resistance/pyrethroid_resistance.csv",
            "data_vectors/data/alliance_malaria_prevention/new_net_introductions.csv",
            "data_dhs/data/dhs/proportion_act.csv",
            "data_who/data/itns_delivered_archival.csv",
            "data_who/data/irs_people_protected_archival.csv",
            "data_interventions_manual/data/chemoprevention_coverage.csv",
            "data_interventions_manual/data/rtss_trial.csv",
            "data_interventions_manual/data/vaccine_doses.csv",
            sprintf("data_map/data/smc/SMC_%d.%02d.tif", rep(2012:2022, each = 12), 1:12))
missing <- needed[!file.exists(file.path("curated", needed))]
if (length(missing) > 0) {
  stop("Copy curated/ in from the project share first. Missing:\n", paste(missing, collapse = "\n"))
}
curated <- list.files("curated", recursive = TRUE)
for (f in curated) {
  file.copy(file.path("curated", f), out(".", f), overwrite = TRUE)
}
# ------------------------------------------------------------------------------

# CHIRPS v3.0 monthly global rainfall ------------------------------------------
for (y in chirps_years) {
  for (m in sprintf("%02d", 1:12)) {
    fetch(paste0("https://data.chc.ucsb.edu/products/CHIRPS/v3.0/monthly/global/tifs/chirps-v3.0.",
                 y, ".", m, ".tif"),
          out("data_chirps", paste0("data/", y, "_", m, ".tif")))
  }
}
# ------------------------------------------------------------------------------

# WorldPop 1 km population, per country and year -------------------------------
# Before 2015: UN-adjusted back series; from 2015: R2025A constrained.
for (iso in isos) {
  for (series in c("wpicuadj1km", "G2_CN_POP_R25A_1km")) {
    years <- worldpop_years[(worldpop_years < 2015) == (series == "wpicuadj1km")]
    if (length(years) == 0) next
    meta <- jsonlite::fromJSON(paste0("https://hub.worldpop.org/rest/data/pop/", series,
                                      "?iso3=", iso))$data
    for (y in years) {
      files <- unlist(meta$files[meta$popyear == as.character(y)])
      r <- rast(fetch(grep("\\.tif$", files, value = TRUE)[1]))
      names(r) <- "pop"
      writeRaster(r, out("data_worldpop", paste0("data/", iso, "/population_", iso, "_", y, ".tif")))
    }
  }
}
# ------------------------------------------------------------------------------

# Malaria Atlas Project rasters ------------------------------------------------
yearly <- c(
  itn = "Interventions__%s_Africa_Insecticide_Treated_Net_Use",
  itn_use_rate = "Interventions__%s_Africa_Insecticide_Treated_Net_Use_Rate",
  tx = "Interventions__%s_Global_Antimalarial_Effective_Treatment",
  irs = "Interventions__%s_Africa_IRS_Coverage",
  pfpr = "Malaria__%s_Global_Pf_Parasite_Rate",
  pvpr = "Malaria__%s_Global_Pv_Parasite_Rate"
)
for (folder in names(yearly)) {
  id <- sprintf(yearly[[folder]], map_release)
  for (y in map_years) {
    r <- malariaAtlas::getRaster(id, year = y)[[1]]
    writeRaster(r, out("data_map", paste0("data/", folder, "/", sub(".*__", "", id), "_", y, ".tif")))
  }
}
# single-year layers, saved under the file names the data_map task expects
static <- c(
  "access/201501_Global_Travel_Time_to_Cities_2015" = "Accessibility__201501_Global_Travel_Time_to_Cities",
  "access/202001_Global_Motorized_Travel_Time_to_Healthcare_2019" = "Accessibility__202001_Global_Motorized_Travel_Time_to_Healthcare",
  "access/202001_Global_Walking_Only_Travel_Time_To_Healthcare_2019" = "Accessibility__202001_Global_Walking_Only_Travel_Time_To_Healthcare",
  "blood_disorders/201201_Africa_HbC_Allele_Frequency_2010" = "Blood_Disorders__201201_Africa_HbC_Allele_Frequency",
  "blood_disorders/201201_Global_Duffy_Negativity_Phenotype_Frequency_2010" = "Blood_Disorders__201201_Global_Duffy_Negativity_Phenotype_Frequency",
  "blood_disorders/201201_Global_G6PDd_Allele_Frequency_2010" = "Blood_Disorders__201201_Global_G6PDd_Allele_Frequency",
  "blood_disorders/201201_Global_Sickle_Haemoglobin_HbS_Allele_Frequency_2010" = "Blood_Disorders__201201_Global_Sickle_Haemoglobin_HbS_Allele_Frequency"
)
for (f in names(static)) {
  writeRaster(malariaAtlas::getRaster(static[[f]])[[1]], out("data_map", paste0("data/", f, ".tif")))
}
# ------------------------------------------------------------------------------

# GADM boundaries, levels 0-3 ----------------------------------------------------
# Countries without a level keep an empty table with that level's columns.
empty_gadm <- function(level) {
  upper <- unlist(lapply(seq_len(level - 1), function(j) paste0(c("GID_", "NAME_", "NL_NAME_"), j)))
  cols <- c("GID_0", "COUNTRY", upper,
            paste0(c("GID_", "NAME_", "VARNAME_", "NL_NAME_", "TYPE_", "ENGTYPE_", "CC_", "HASC_"), level))
  df <- as.data.frame(setNames(rep(list(character()), length(cols)), cols))
  df$geom <- st_sfc(crs = 4326)
  st_sf(df, sf_column_name = "geom")
}
# column order as in the release: each level's GID_k sits just before its NAME_k
gadm_order <- function(nm, level) {
  if (level == 0) return(nm)
  gid <- paste0("GID_", level)
  nm <- setdiff(nm, gid)
  append(nm, gid, after = match(paste0("NAME_", level), nm) - 1)
}
sf_use_s2(TRUE)  # malariaAtlas turns s2 off, which changes how st_make_valid() repairs shapes
v <- sub("\\.", "", gadm_version)
gadm_dir <- paste0("boundaries/GADM_", gadm_version, ".0/")
for (iso in boundary_isos) {
  gpkg <- fetch(sprintf("https://geodata.ucdavis.edu/gadm/gadm%s/gpkg/gadm%s_%s.gpkg",
                        gadm_version, v, iso))
  layers <- st_layers(gpkg)$name
  for (level in 0:3) {
    layer <- paste0("ADM_ADM_", level)
    x <- if (layer %in% layers) st_make_valid(st_read(gpkg, layer = layer, quiet = TRUE)) else empty_gadm(level)
    x <- x[x$GID_0 == iso, gadm_order(names(x), level)]  # drop disputed areas (GID_0 "Z..")
    x <- st_as_sf(tibble::as_tibble(x))
    saveRDS(x, out("data_boundaries", paste0(gadm_dir, iso, "/", iso, "_", level, ".RDS")))
  }
  unlink(gpkg)
}
# ------------------------------------------------------------------------------

# UN: WPP2022, WUP2018 urban proportion, UN IGME 2022 neonatal mortality ----------
write_latin1 <- function(x, file) write.csv(x, file, row.names = FALSE, fileEncoding = "latin1")

wpp <- c(paste0("WPP2022_Life_Table_Complete_Medium_Both_", c("1950-2021", "2022-2100"), ".csv"),
         paste0("WPP2022_Population1JanuaryBySingleAgeSex_Medium_", c("1950-2021", "2022-2100"), ".csv"))
zip <- fetch("https://population.un.org/wpp/assets/Excel%20Files/5_Archive/WPP2022-CSV-data.zip")
unzip(zip, files = paste0("CSV_FILES/", wpp), junkpaths = TRUE, exdir = dirname(out("data_un", "data/x")))
unlink(zip)

wupzip <- fetch("https://population.un.org/wup/assets/Download/Archive/WUP2018-Excel-files.zip")
xls <- unzip(wupzip, "WUP2018-F02-Proportion_Urban.xls", exdir = tempdir())
x <- as.data.frame(readxl::read_excel(xls, sheet = "Data", col_names = FALSE, .name_repair = "minimal"))
h <- which(x[[1]] == "Index")
d <- x[(h + 1):nrow(x), ]
d <- d[!is.na(suppressWarnings(as.numeric(d[[4]]))), ]
wup <- data.frame(d[[2]], as.integer(d[[4]]),
                  lapply(d[5:25], function(v) signif(as.numeric(v), 10)), check.names = FALSE)
names(wup) <- c("Region, subregion, country or area", "Country\ncode", unlist(x[h, 5:25]))
write_latin1(wup, out("data_un", "data/WUP2018-F02-Proportion_Urban.csv"))

igme <- fetch("https://childmortality.org/wp-content/uploads/2023/01/UNIGME-2022-Country-Rates-Deaths-Under-five.xlsx")
x <- as.data.frame(readxl::read_excel(igme, sheet = "Rates and Deaths NMR", skip = 10,
                                      .name_repair = "minimal"))
yrs <- 1951:2021
nmr <- x[, match(c("Country.Name", "Uncertainty.Bounds*", paste0("NMR.", yrs)), names(x))]
nmr[-(1:2)] <- lapply(nmr[-(1:2)], function(v) round(as.numeric(v), 4))
names(nmr) <- c("Country.Name", "Uncertainty.Bounds*", paste0(yrs, ".5"))
write_latin1(nmr, out("data_un", "data/Neonatal_Mortality_Rates_2022.csv"))
# ------------------------------------------------------------------------------

# WHO World Malaria Report annexes 4g and 4h -------------------------------------
base <- "https://cdn.who.int/media/docs/default-source/malaria/world-malaria-reports/"
for (a in wmr) {
  x <- as.data.frame(readxl::read_excel(fetch(paste0(base, a)), sheet = "Long_Format"))
  x$value <- signif(suppressWarnings(as.numeric(gsub(",", "", x$value))), 10)
  # Windows-1252, as Excel writes it: the region "–" is not in latin1
  write.csv(x, out("data_who", paste0("data/", sub("wmr\\d{4}_(.*)\\.xlsx.*", "wmr_\\1", a), ".csv")),
            row.names = FALSE, fileEncoding = "CP1252")
}
# ------------------------------------------------------------------------------

# DHS: share of fever treatment sought in the public sector -----------------------
# Mean of national surveys over dhs_years.
api <- "https://api.dhsprogram.com/rest/dhs/"
countries <- jsonlite::fromJSON(paste0(api, "countries?f=json"))$Data
pub <- jsonlite::fromJSON(paste0(api, "data?indicatorIds=ML_FEVA_C_PUB&breakdown=national",
                                 "&perpage=5000&f=json"))$Data
pub <- pub[pub$IsTotal == 1 & pub$SurveyYear %in% dhs_years, ]
pub$iso3c <- countries$ISO3_CountryCode[match(pub$DHS_CountryCode, countries$DHS_CountryCode)]
prop_public <- aggregate(list(prop_public = pub$Value / 100), list(iso3c = pub$iso3c), mean)
write.csv(prop_public, out("data_dhs", "data/dhs/proportion_public.csv"), row.names = FALSE)
# ------------------------------------------------------------------------------

# Vectors -------------------------------------------------------------------------
# Dominant vector occurrence (Sinka 2010-12), one raster per species
species <- c(
  aconitus = "aconitus", albimanus = "albimanus", albitarsis = "albitarsis",
  annularis = "annularis", aquasalis = "aquasalis", arabiensis = "arabiensis",
  atroparvus = "atroparvus", balabacensis = "balabacensis", culicifacies = "culicifacies",
  darlingi = "darlingi", dirus = "dirus_complex", farauti = "farauti",
  flavirostris = "flavirostris", fluviatilis = "fluviatilis", freeborni = "freeborni",
  funestus = "funestus", gambiae = "gambiae_ss", koliensis = "koliensis",
  labranchiae = "labranchiae", lesteri = "lesteri", leucosphyrus = "leuco_latens",
  maculatus = "maculatus", marajoara = "marajoara", melas = "melas", merus = "merus",
  messeae = "messeae", minimus = "minimus", moucheti = "moucheti", nili = "nili",
  nuneztovari = "nuneztovari", pseudopuncti = "pseudopuncti",  # names shortened by MAP
  punctulatus = "punctulatus", quadrimacul = "quadrimacul", sacharovi = "sacharovi",
  sergentii = "sergentii", sinensis = "sinensis", stephensi = "stephensi",
  subpictus = "subpictus", sundaicus = "sundaicus", superpictus = "superpictus"
)
for (sp in names(species)) {
  r <- malariaAtlas::getRaster(paste0("Explorer__2010_Anopheles_", species[[sp]]))[[1]]
  writeRaster(r, out("data_vectors", paste0("data/vector_occurrence/occurrence_", sp, ".tif")))
}

# Relative abundance of the three main African vectors (Sinka 2016), MAP WCS.
# The arabiensis coverage is served but not listed in the WCS capabilities.
wcs <- paste0("https://data.malariaatlas.org/geoserver/ows?service=WCS&version=2.0.1",
              "&request=GetCoverage&format=image/geotiff&coverageId=")
relative <- c(gambiae = "Explorer__2017_Anopheles_gambiae.Mean_Decompressed",
              funestus = "Explorer__2017_Anophele_funestus.Mean_Decompressed",  # sic
              arabiensis = "Explorer__2017_Anopheles_arabiensis.Mean_Decompressed")
for (sp in names(relative)) {
  r <- classify(rast(fetch(paste0(wcs, relative[[sp]]))), cbind(-9999, NA))
  writeRaster(r, out("data_vectors", paste0("data/vector_relative_abundance/relative_", sp, ".tif")),
              datatype = "FLT4S")
}

# Net and IRS insecticide parameters from the mrc-ide/site package
gh <- "https://raw.githubusercontent.com/mrc-ide/site/main/data-raw/"
net <- read.csv(paste0(gh, "net_efficacy_adjusted.csv"))
write.csv(net, out("data_vectors", "data/insecticide_parameters/net_efficacy_adjusted.csv"),
          row.names = FALSE)
irs <- read.csv(paste0(gh, "irs_insecticide_parameters.csv"))
names(irs)[names(irs) == "insecticide"] <- "irs_insecticide"
irs <- irs[irs$irs_insecticide != "vectron", ]
write.csv(irs, out("data_vectors", "data/insecticide_parameters/irs_insecticide_parameters.csv"),
          row.names = FALSE)
# ------------------------------------------------------------------------------

# Inputs to data_interventions_manual ----------------------------------------------
# All admin-1 units in one table, from the GADM level-1 files above
admin1 <- lapply(boundary_isos, function(iso) {
  x <- readRDS(file.path("data_boundaries", gadm_dir, iso, paste0(iso, "_1.RDS")))
  st_sf(iso3c = x$GID_0, name_1 = x$NAME_1, geom = st_geometry(x))
})
admin1 <- st_as_sf(tibble::as_tibble(do.call(rbind, admin1)))
saveRDS(admin1, out("data_interventions_manual", "admin1_boundary_combined.RDS"))

# Grid that coverage is rasterised onto: the MAP 2024 PfPR grid (values are not used)
template <- malariaAtlas::getRaster("Malaria__202406_Global_Pf_Parasite_Rate", year = 2000)[[1]]
writeRaster(template, out("data_interventions_manual", "pfpr_template_raster.tif"))
# ------------------------------------------------------------------------------
