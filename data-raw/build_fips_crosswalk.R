# Build data/input/fips2county/fips_crosswalk.csv: county codes in data from any
# year since 1970 -> 2023 codes. Run from the package root.
#
# Use with harmonize_fips(year = <data year>, target_year = 2023). Each row
# says: in data from `year_from` onward (until a later row for the same code),
# send `weight` of `fips_from` to `fips_to`. A county that lost territory
# therefore has a split row for earlier data and a 1:1 row afterwards.
#
# Unlike the decadal crosswalks (build_crosswalk()), this handles data between
# censuses and Connecticut's planning regions. It covers code changes, mergers
# and new counties, not small boundary changes (except York, VA). Alaska is
# covered from 1993, because some of its codes were reused or lost territory
# before then; use the decadal crosswalks for earlier Alaska data.
#
# A change applies from the first January 1 after it took effect.
#
# Weights are people moved / population at the preceding census, from the
# Census Bureau's "Substantial Changes to Counties and County Equivalent
# Entities" and the NHGIS county populations in data/input/nhgis.
# Connecticut: 2020 population by town, summed by county and region.
library(dplyr)
library(readr)

dir <- "data/input"
pop <- read_csv(file.path(dir, "nhgis/nhgis0001_ts_nominal_county.csv"), show_col_types = FALSE) %>%
  mutate(fips = paste0(substr(GISJOIN, 2, 3), substr(GISJOIN, 5, 7)))
n_people <- function(fips, year) {
  mapply(function(f, y) pop[[paste0("A00AA", y)]][match(f, pop$fips)], fips, year, USE.NAMES = FALSE)
}

# Whole unit moves to another code
recodes <- tribble(
  ~fips_from, ~fips_to, ~change_type, ~notes,
  "12025", "12086", "rename", "Dade -> Miami-Dade, FL (1997)",
  "29193", "29186", "rename", "Ste. Genevieve, MO (1979)",
  "46113", "46102", "rename", "Shannon -> Oglala Lakota, SD (2015)",
  "02270", "02158", "rename", "Wade Hampton -> Kusilvak, AK (2015)",
  "46131", "46071", "merger", "Washabaugh -> Jackson, SD (1979)",
  "51123", "51800", "merger", "Nansemond -> Suffolk city, VA (1972)",
  "51780", "51083", "merger", "South Boston city -> Halifax, VA (1995)",
  "51560", "51005", "merger", "Clifton Forge city -> Alleghany, VA (2001)",
  "51515", "51019", "merger", "Bedford city -> Bedford, VA (2013)",
  "30113", "30067", "merger", "Yellowstone National Park -> Park, MT (1997)"
) %>%
  mutate(year_from = if_else(substr(fips_from, 1, 2) == "02", 1993, 1970), weight = 1)

# Part of a unit moves: `people` moved from `fips_from`, which had its
# population counted in `census`. Applies to data from `start` until `year`.
splits <- tribble(
  ~fips_from, ~fips_to, ~people, ~census, ~start, ~year, ~notes,
  "35061", "35006", 30347, 1980, 1970, 1982, "Valencia -> Cibola, NM",
  "04027", "04012", 12557, 1980, 1970, 1983, "Yuma -> La Paz, AZ",
  "08001", "08014", 15870, 2000, 1970, 2002, "Adams -> Broomfield, CO",
  "08013", "08014", 21512, 2000, 1970, 2002, "Boulder -> Broomfield, CO",
  "08059", "08014",  1726, 2000, 1970, 2002, "Jefferson -> Broomfield, CO",
  "08123", "08014",    69, 2000, 1970, 2002, "Weld -> Broomfield, CO",
  "51153", "51683",  9164, 1970, 1970, 1976, "Prince William -> Manassas city, VA",
  "51153", "51685",  6844, 1970, 1970, 1976, "Prince William -> Manassas Park city, VA",
  "51199", "51735",  5441, 1970, 1970, 1976, "York -> Poquoson city, VA",
  "51199", "51700",   293, 2000, 1970, 1976, "York -> Newport News city, VA",
  "51199", "51700",   293, 2000, 1976, 2008, "York -> Newport News city, VA",
  "02195", "02198",   613, 2010, 2008, 2013, "Petersburg -> Prince of Wales-Hyder, AK",
  "02105", "02195",     1, 2010, 2007, 2013, "Hoonah-Angoon -> Petersburg, AK"
) %>%
  mutate(weight = people / n_people(fips_from, census))

# These Alaska units ended, so nothing stays under the old code. Shares are
# carried through to 2023 codes (Petersburg lost 613 of 3,815 people in 2013).
to_pow <- 613 / n_people("02195", 2010)
alaska <- tribble(
  ~fips_from, ~fips_to, ~people, ~notes,
  "02232", "02230",  862, "Skagway-Hoonah-Angoon -> Skagway (2007)",
  "02232", "02105", 2574, "Skagway-Hoonah-Angoon -> Hoonah-Angoon (2007)",
  "02280", "02275", 6684 - 4260, "Wrangell-Petersburg -> Wrangell (2008)",
  "02280", "02195", 4260 * (1 - to_pow), "Wrangell-Petersburg -> Petersburg (2008, 2013)",
  "02280", "02198", 4260 * to_pow, "Wrangell-Petersburg -> Prince of Wales-Hyder (2008, 2013)",
  "02201", "02198", 6115, "Prince of Wales-Outer Ketchikan -> Prince of Wales-Hyder (2008)",
  "02201", "02130",    7, "Prince of Wales-Outer Ketchikan -> Ketchikan Gateway (2008)",
  "02201", "02275",   24, "Prince of Wales-Outer Ketchikan -> Wrangell (2008)",
  "02261", "02063", n_people("02063", 2020), "Valdez-Cordova -> Chugach (2019)",
  "02261", "02066", n_people("02066", 2020), "Valdez-Cordova -> Copper River (2019)"
) %>%
  group_by(fips_from) %>%
  mutate(weight = people / sum(people)) %>%
  ungroup() %>%
  mutate(year_from = 1993, change_type = "split")

ct <- read_csv(file.path(dir, "fips2county/ct_region_county_pop2020.csv"), show_col_types = FALSE) %>%
  group_by(county_fips) %>%
  mutate(weight = pop_2020 / sum(pop_2020)) %>%
  ungroup() %>%
  transmute(fips_from = sprintf("%05d", as.integer(county_fips)),
            fips_to = sprintf("%05d", as.integer(pr_fips)),
            year_from = 1970, weight, change_type = "ct_region",
            notes = "Connecticut county -> planning region (2022)")

split_rows <- bind_rows(
  splits %>% transmute(fips_from, fips_to, year_from = start, weight, change_type = "split", notes),
  # Share that stays
  splits %>%
    group_by(fips_from, year_from = start) %>%
    summarise(weight = 1 - sum(weight), .groups = "drop") %>%
    mutate(fips_to = fips_from, change_type = "remainder", notes = "Remainder of a split county"),
  # After the last split
  splits %>%
    group_by(fips_from) %>%
    summarise(year_from = max(year)) %>%
    mutate(fips_to = fips_from, weight = 1, change_type = "stable", notes = "After the split")
)

# Everything else keeps its code. Counties are those in the 2020 census, with
# Connecticut's counties replaced by its planning regions.
current <- c(setdiff(pop$fips[!is.na(pop$A00AA2020)], unique(ct$fips_from)), unique(ct$fips_to))
stable <- tibble(fips_from = setdiff(current, split_rows$fips_from)) %>%
  mutate(fips_to = fips_from, year_from = if_else(substr(fips_from, 1, 2) == "02", 1993, 1970),
         weight = 1, change_type = "stable", notes = "No change")

crosswalk <- bind_rows(recodes, split_rows, alaska, ct, stable) %>%
  mutate(year_to = 2023) %>%
  select(fips_from, fips_to, year_from, year_to, weight, change_type, notes) %>%
  arrange(fips_from, year_from, fips_to)

# Checks
sums <- crosswalk %>% group_by(fips_from, year_from) %>% summarise(w = sum(weight), .groups = "drop")
stopifnot(
  !anyNA(crosswalk),
  all(nchar(c(crosswalk$fips_from, crosswalk$fips_to)) == 5),
  all(abs(sums$w - 1) < 1e-9),
  all(crosswalk$weight > 0),
  !anyDuplicated(crosswalk[c("fips_from", "fips_to", "year_from")]),
  setequal(crosswalk$fips_to, current)
)

write_csv(crosswalk, file.path(dir, "fips2county/fips_crosswalk.csv"))
message("Wrote ", nrow(crosswalk), " rows; ", length(current), " target counties")
