library(sf)
library(dplyr)

if (!dir.exists("data")) {
  dir.create("data")
}

# Human Population --------------------------------------------------------

prep_census <- function(
  slug,
  base_url = "https://www2.census.gov/programs-surveys/popest/datasets"
) {
  paste0(base_url, slug) |>
    read.csv() |>
    filter(STNAME == "California" & COUNTY != 0) |>
    select(county = CTYNAME, starts_with("POPEST")) |>
    tidyr::pivot_longer(
      cols = !county,
      names_to = "year",
      values_to = "popest"
    ) |>
    mutate(
      county = sub(" County", "", county),
      year = as.numeric(sub("POPESTIMATE", "", year))
    )
}

county_popest <- prep_census(
  "/2010-2019/counties/totals/co-est2019-alldata.csv"
) |>
  bind_rows(
    prep_census("/2020-2025/counties/totals/co-est2025-alldata.csv")
  )
saveRDS(county_popest, file.path("data", "county_popest.rds"))

# Vehicle Population ------------------------------------------------------

# https://www.energy.ca.gov/files/zev-and-infrastructure-stats-data
# file will change annually in April or May and the url will need to be updated
ld_file <- file.path("data", "Vehicle_Population.xlsx")
if (!file.exists(ld_file)) {
  download.file(
    "https://www.energy.ca.gov/filebrowser/download/9606?fid=9606",
    ld_file,
    mode = "wb"
  )
}

ft_lev <- c(
  "Battery Electric (BEV)",
  "Plug-in Hybrid (PHEV)",
  "Fuel Cell (FCEV)",
  "Gasoline Hybrid",
  "Gasoline",
  "Diesel",
  "Other"
)

zip_pop <- readxl::read_xlsx(
  file.path("data", "Vehicle_Population.xlsx"),
  sheet = "ZIP"
) |>
  setNames(c("year", "fuel_type_group", "fuel_type", "zip", "count")) |>
  group_by(zip, year, fuel_type = fuel_type_group) |>
  summarise(count = sum(count, na.rm = TRUE)) |>
  mutate(
    zip = as.character(zip),
    fuel_type = factor(fuel_type, levels = ft_lev)
  )
saveRDS(zip_pop, file.path("data", "zip_pop.rds"))

county_pop <- readxl::read_xlsx(
  file.path("data", "Vehicle_Population.xlsx"),
  sheet = "County"
) |>
  setNames(c(
    "year",
    "county",
    "fuel_type_group",
    "fuel_type",
    "make",
    "model",
    "count"
  )) |>
  mutate(county = ifelse(county == "Out Of State", "Out of State", county)) |>
  group_by(county, year, fuel_type = fuel_type_group) |>
  summarise(count = sum(count, na.rm = TRUE)) |>
  mutate(fuel_type = factor(fuel_type, levels = ft_lev))
saveRDS(county_pop, file.path("data", "county_pop.rds"))

file.remove(ld_file)

# Spatial -----------------------------------------------------------------

# https://gis.data.ca.gov/datasets/California::california-cities-and-identifiers/about
# (CAL FIRE Incorp service now requires a token)
# OFFSHORE IS NULL drops the coastal/bay water polygons
cities <- read_sf(
  "https://services3.arcgis.com/uknczv4rpevve42E/arcgis/rest/services/California_Cities_and_Identifiers_Blue_Version_view/FeatureServer/2/query?outFields=*&where=OFFSHORE%20IS%20NULL&f=geojson"
) |>
  st_make_valid()

city_sf <- cities |>
  select(objectid = OBJECTID, city = CDTFA_CITY, county = CDTFA_COUNTY) |>
  mutate(county = sub(" County", "", county))

# https://gis.data.ca.gov/datasets/California::california-county-boundaries-and-identifiers/about
counties <- read_sf(
  "https://services3.arcgis.com/uknczv4rpevve42E/arcgis/rest/services/California_County_Boundaries_and_Identifiers_Blue_Version_view/FeatureServer/1/query?outFields=*&where=1%3D1&f=geojson"
) |>
  st_make_valid()

county_sf_tmp <- counties |>
  select(objectid = OBJECTID, county = CDT_NAME_SHORT)

# https://gis.data.ca.gov/datasets/f7afe55481244706903fbe6be5e986d3_0/about
# unfortunately, wasn't able to read this from the API without crashing R
# resorted to downloading from the link above and placing in data folder
zip_codes <- read_sf(
  file.path(
    "data",
    "USA_ZIP_Code_Areas_anaylsis_-2038637554534254722.geojson"
  )
) |>
  st_make_valid()

zip_sf_tmp <- zip_codes |>
  select(objectid = OBJECTID, zip = ZIP_CODE)

# # not all zip codes are geographically based (e.g., PO boxes, military installations)
# # zipcodeR package includes a zip_code_db that includes coordinates for some of our missing zip codes
# zip_db_tmp = zipcodeR::zip_code_db |>
#   select(zip = zipcode, major_city, county, state, lat, lon = lng) |>
#   mutate(county = sub(" County", "", county)) |>
#   filter(state %in% c("CA", "NV", "OR") &
#            zip %in% zip_pop$zip & !(zip %in% zip_sf$zip))
#
# zip_db_sf = zip_db_tmp |>
#   filter(!is.na(lat)) |>
#   st_as_sf(coords = c("lon", "lat"), crs = 4326)
# saveRDS(zip_db_sf, file.path("data", "zip_db_sf.rds"))
#
# # when users in the app select zip codes spatially,
# # the zip codes in zip_db_county will be selected based on county
# # these zip codes will not be included in the incorporated/unincorporated distinction
# zip_db_county = zip_db_tmp |>
#   filter(is.na(lat) & !is.na(county)) |>
#   select(-lat, -lon)
# saveRDS(zip_db_county, file.path("data", "zip_db_county.rds"))

# library(leaflet)
#
# leaflet(options = leafletOptions(attributionControl = FALSE)) |>
#   setView(lng = -120, lat = 37.5, zoom = 6) |>
#   addProviderTiles(providers$Esri.WorldTopoMap, group = "Topo") |>
#   addProviderTiles(providers$Esri.WorldImagery, group = "Satellite") |>
#   addLayersControl(baseGroups = c("Topo", "Satellite"),
#                    options = layersControlOptions(collapsed = FALSE)) |>
#   addPolygons(data = county_sf,
#               label = ~county,
#               color = "black",
#               weight = 2,
#               fillOpacity = 0) |>
#   # addPolygons(data = zip_sf,
#   #             label = ~zip,
#   #             weight = 2,
#   #             fillOpacity = 0) |>
#   addPolygons(data = city_sf,
#               label = ~city,
#               popup = ~county,
#               color = "black",
#               weight = 2,
#               fillOpacity = 0)

## Intersection ------------------------------------------------------------

to_sqmi <- function(x) {
  units::drop_units(units::set_units(x, mi^2))
}

intersects <- function(x, y, x_col, y_col) {
  # project to CA Albers (equal area) so GEOS is used instead of s2,
  # which errors on degenerate edges in the source polygons
  x <- st_make_valid(st_transform(x, 3310))
  y <- st_make_valid(st_transform(y, 3310))
  # st_intersection for finding overlap is slow so using st_intersects first
  inter <- st_intersects(x, y)
  out <- list()
  cli::cli_progress_bar("Finding intersections...", total = nrow(x))
  for (i in 1:nrow(x)) {
    cli::cli_progress_update()
    x_sub <- x[i, ]
    y_sub <- y[inter[[i]], ]
    # st_intersects includes polygons that only touch x; st_intersection
    # drops some of those, so take y values from st_int to keep lengths aligned
    st_int <- if (nrow(y_sub) > 0) st_intersection(x_sub, y_sub) else y_sub
    if (nrow(st_int) > 0) {
      y_val <- st_int[[y_col]]
      area_inter <- to_sqmi(st_area(st_int))
    } else {
      y_val <- NA
      area_inter <- 0
    }
    out[[i]] <- data.frame(
      c1 = x_sub[[x_col]],
      c2 = y_val,
      area_sqmi = to_sqmi(st_area(x_sub)),
      area_inter = area_inter
    ) |>
      setNames(c(x_col, y_col, "area_sqmi", "area_inter"))
  }
  out
}

county_city <- bind_rows(intersects(county_sf_tmp, city_sf, "county", "city"))

county_inc <- county_city |>
  group_by(county, area_sqmi) |>
  # areas not rounded here; tiny zip codes round to 0 (Inf per sq. mi.)
  summarise(area_inter = sum(area_inter, na.rm = TRUE))

county_sf <- left_join(county_sf_tmp, county_inc) |>
  rmapshaper::ms_simplify()
saveRDS(county_sf, file.path("data", "county_sf.rds"))

zip_city <- bind_rows(intersects(zip_sf_tmp, city_sf, "zip", "city")) |>
  arrange(zip, area_inter)

zip_inc <- zip_city |>
  group_by(zip, area_sqmi) |>
  # areas not rounded here; tiny zip codes round to 0 (Inf per sq. mi.)
  summarise(area_inter = sum(area_inter, na.rm = TRUE))

zip_sf <- left_join(zip_sf_tmp, zip_inc) |>
  rmapshaper::ms_simplify()
saveRDS(zip_sf, file.path("data", "zip_sf.rds"))

# zip_county = bind_rows(intersects(zip_sf_tmp, county_sf, "zip", "county")) |>
#   arrange(zip, desc(area_inter))
# writexl::write_xlsx(list("City" = rename(zip_city, area_city = area_inter),
#                          "County" = rename(zip_county, area_county = area_inter)),
#                     "CA-Zip-Area.xlsx")

# zip_inc_point = zip_db_sf |>
#   st_join(select(city_sf, city), join = st_within) |>
#   st_drop_geometry() |>
#   mutate(zip_inc = ifelse(!is.na(city), 1, 0)) |>
#   select(zip, zip_inc)

# # initially, I explored scaling up the zip code incorporated to the county level
# # but the problems with linking zip codes to geography and with zip codes potentially
# # spanning more than one county meant that I decided to simplify things for now
# county_zip = bind_rows(intersects(county_sf, zip_sf, "county", "zip"))
# county_zip_inc = county_zip |>
#   left_join(zip_inc_poly) |>
#   mutate(prop_inc = zip_overlap * zip_inc)
