# synthetic_population.R
# Synthetic population and activity chains for the KIPDA region.
#   Part 1  Survey preparation: person attributes and activity chains from the 2001 KIPDA
#           Regional Household Travel Survey (ICPSR 34720, https://doi.org/10.3886/ICPSR34720.v1)
#   Part 2  IPU (ipfr) with the survey as seed and ACS 2019 5-year county marginals as controls
#           (1% relative gap), followed by household and person expansion
#   Part 3  Attach survey activity chains and resample persons to match the 2017 NHTS (KY + IN)
#           distribution of activity-chain lengths, by employment status, age and sex
#
# Inputs : ICPSR_34720/DS0001/34720-0001-Data.rda (from ICPSR)
#          trippub.csv (2017 NHTS trip file, https://nhts.ornl.gov)
#          a Census API key, set once with tidycensus::census_api_key("YOUR_KEY", install = TRUE)
# Output : synthetic_resampled.rds (input to ala_heuristic.py)

library(dplyr)
library(tidyr)
library(stringr)
library(ipfr)
library(tidycensus)

# ══════════════════════════════════════════════════════════════════════════════
# PART 1: SURVEY PREPARATION
# ══════════════════════════════════════════════════════════════════════════════

load("ICPSR_34720/DS0001/34720-0001-Data.rda")

activity_chain_table <- da34720.0001 %>%
  arrange(HOUSEHOLDNUMBER, PERSONNUMBER, TRIPNUMBER) %>%
  group_by(HOUSEHOLDNUMBER, PERSONNUMBER) %>%
  summarise(
    activity_chain = paste(
      c(first(STARTPLACETYPE), ENDINGPLACETYPE),
      collapse = "-"
    ),
    .groups = "drop"
  )

cat("Activity chain table rows:", nrow(activity_chain_table), "\n")
head(activity_chain_table)

socio_table <- da34720.0001 %>%
  arrange(HOUSEHOLDNUMBER, PERSONNUMBER, TRIPNUMBER) %>%
  mutate(HOUSEHOLDCOUNTY = trimws(as.character(HOUSEHOLDCOUNTY))) %>%
  group_by(HOUSEHOLDNUMBER, PERSONNUMBER) %>%
  summarise(
    HOUSEHOLDCOUNTY  = first(HOUSEHOLDCOUNTY),
    AGE              = if(all(is.na(AGE))) NA_real_ 
    else first(na.omit(AGE)),
    SEX              = if(all(is.na(SEX))) NA_character_ 
    else first(na.omit(SEX)),
    EMPLOYMENTSTATUS = if(all(is.na(EMPLOYMENTSTATUS))) NA_character_ 
    else first(na.omit(EMPLOYMENTSTATUS)),
    LICENSEDDRIVER   = if(all(is.na(LICENSEDDRIVER))) NA_character_ 
    else first(na.omit(LICENSEDDRIVER)),
    INCOME           = if(all(is.na(INCOME))) NA_character_ 
    else first(na.omit(INCOME)),
    PERSONS          = if(all(is.na(PERSONS))) NA_real_ 
    else first(na.omit(PERSONS)),
    VEHICLES         = if(all(is.na(VEHICLES))) NA_character_ 
    else first(na.omit(VEHICLES)),
    HOME             = if(all(is.na(HOME))) NA_character_ 
    else first(na.omit(HOME)),
    .groups = "drop"
  )

socio_table <- socio_table %>%
  mutate(HOUSEHOLDCOUNTY = trimws(as.character(HOUSEHOLDCOUNTY)))

# Now filter
kipda_counties <- c("JEFFERSON (KY)", "CLARK (IN)", "FLOYD (IN)", 
                    "OLDHAM (KY)", "BU")

socio_table <- socio_table %>%
  filter(HOUSEHOLDCOUNTY %in% kipda_counties) %>%
  na.omit()

# ══════════════════════════════════════════════════════════════════════════════
# PART 2: POPULATION SYNTHESIS (IPU)
# ══════════════════════════════════════════════════════════════════════════════

# ══════════════════════════════════════════════════════════════════════════════
# STEP 1: BUILD SEEDS FROM SURVEY
# ══════════════════════════════════════════════════════════════════════════════

# ── 1b. Filter to KIPDA and add categories ────────────────────────────────────
kipda_counties <- c("JEFFERSON (KY)", "CLARK (IN)", "FLOYD (IN)",
                    "OLDHAM (KY)", "BU")

county_lookup <- data.frame(
  HOUSEHOLDCOUNTY = c("JEFFERSON (KY)", "CLARK (IN)", "FLOYD (IN)",
                      "OLDHAM (KY)", "BU"),
  GEOID           = c("21111", "18019", "18043", "21185", "21029"),
  stringsAsFactors = FALSE
)

socio_table_clean <- socio_table %>%
  filter(HOUSEHOLDCOUNTY %in% kipda_counties) %>%
  left_join(county_lookup, by = "HOUSEHOLDCOUNTY") %>%
  mutate(
    INCOME_cat = case_when(
      INCOME == "(1) Under $20,000"      ~ "Under_20k",
      INCOME == "(2) $20,000 - $39,999" ~ "20k_40k",
      INCOME == "(3) $40,000 - $59,999" ~ "40k_60k",
      INCOME == "(4) $60,000 - $79,999" ~ "60k_80k",
      INCOME == "(5) $80,000 - $99,999" ~ "80k_100k",
      INCOME == "(6) $100,000 or more"  ~ "Over_100k",
      TRUE                               ~ NA_character_
    ),
    PERSONS_cat = case_when(
      PERSONS == 1 ~ "1",
      PERSONS == 2 ~ "2",
      PERSONS == 3 ~ "3",
      PERSONS == 4 ~ "4",
      PERSONS >= 5 ~ "5plus",
      TRUE         ~ NA_character_
    ),
    VEHICLES_cat = case_when(
      VEHICLES == "(0) Zero"           ~ "0",
      VEHICLES == "(1) One"            ~ "1",
      VEHICLES == "(2) Two"            ~ "2",
      VEHICLES == "(3) Three or more"  ~ "3plus",
      TRUE                             ~ NA_character_
    ),
    HOME_cat = case_when(
      HOME == "(1) Single-family house"           ~ "Single_family",
      HOME == "(2) Duplex, triplex, or townhouse" ~ "Small_multi",
      HOME == "(3) Multi-family housing unit"     ~ "Large_multi",
      HOME == "(4) Mobile home or trailer"        ~ "Mobile",
      HOME == "(5) Other"                         ~ "Other",
      TRUE                                        ~ NA_character_
    ),
    EMPSTATUS_cat = case_when(
      EMPLOYMENTSTATUS == "(1) Full Time"    ~ "Employed",
      EMPLOYMENTSTATUS == "(2) Part Time"    ~ "Employed",
      EMPLOYMENTSTATUS %in% c(
        "(0) Not Employed",
        "(3) Not Employed")                 ~ "Not_employed",
      TRUE                                  ~ NA_character_
    ),
    AGE_cat = case_when(
      AGE < 18               ~ "Under_18",
      AGE >= 18 & AGE <= 24  ~ "18_24",
      AGE >= 25 & AGE <= 34  ~ "25_34",
      AGE >= 35 & AGE <= 44  ~ "35_44",
      AGE >= 45 & AGE <= 54  ~ "45_54",
      AGE >= 55 & AGE <= 64  ~ "55_64",
      AGE >= 65              ~ "65plus",
      TRUE                   ~ NA_character_
    ),
    SEX_cat = case_when(
      trimws(SEX) == "Male"   ~ "Male",
      trimws(SEX) == "Female" ~ "Female",
      TRUE                    ~ NA_character_
    )
  ) %>%
  na.omit()

cat("Clean socio table rows:", nrow(socio_table_clean), "\n")

# ── 1c. Build household seed ──────────────────────────────────────────────────
hh_seed <- socio_table_clean %>%
  group_by(GEOID, HOUSEHOLDNUMBER) %>%
  slice(1) %>%
  ungroup() %>%
  select(GEOID, HOUSEHOLDNUMBER,
         INCOME_cat, PERSONS_cat, VEHICLES_cat, HOME_cat) %>%
  rename(geo_GEOID = GEOID,
         id        = HOUSEHOLDNUMBER) %>%
  mutate(geo_GEOID = as.integer(geo_GEOID)) %>%
  na.omit()

cat("HH seed rows:", nrow(hh_seed), "\n")

# ── 1d. Build person seed ─────────────────────────────────────────────────────
per_seed <- socio_table_clean %>%
  select(HOUSEHOLDNUMBER, PERSONNUMBER,
         AGE_cat, SEX_cat, EMPSTATUS_cat) %>%
  rename(id = HOUSEHOLDNUMBER) %>%
  filter(id %in% hh_seed$id) %>%
  na.omit()

cat("Person seed rows:", nrow(per_seed), "\n")

# ══════════════════════════════════════════════════════════════════════════════
# STEP 2: PULL ACS 2019 MARGINALS
# ══════════════════════════════════════════════════════════════════════════════


pull_acs <- function(table) {
  ky <- get_acs(geography = "county", table = table,
                state = "KY", county = c("111", "185", "029"),
                year = 2019, survey = "acs5")
  in_ <- get_acs(geography = "county", table = table,
                 state = "IN", county = c("019", "043"),
                 year = 2019, survey = "acs5")
  rbind(ky, in_)
}

age_sex_acs  <- pull_acs("B01001")
income_acs   <- pull_acs("B19001")
size_acs     <- pull_acs("B11016")
vehicles_acs <- pull_acs("B25044")
home_acs     <- pull_acs("B25024")
emp_acs      <- pull_acs("B23025")

# ── 2a. Process marginals ─────────────────────────────────────────────────────

# Age x Sex
age_sex_marginals <- age_sex_acs %>%
  filter(!variable %in% c("B01001_001","B01001_002","B01001_026")) %>%
  mutate(
    sex = ifelse(as.numeric(substr(variable, 8, 10)) <= 25, "Male", "Female"),
    age_cat = case_when(
      variable %in% c("B01001_003","B01001_004","B01001_005","B01001_006",
                      "B01001_027","B01001_028","B01001_029","B01001_030") ~ "Under_18",
      variable %in% c("B01001_007","B01001_008","B01001_009","B01001_010",
                      "B01001_031","B01001_032","B01001_033","B01001_034") ~ "18_24",
      variable %in% c("B01001_011","B01001_012",
                      "B01001_035","B01001_036") ~ "25_34",
      variable %in% c("B01001_013","B01001_014",
                      "B01001_037","B01001_038") ~ "35_44",
      variable %in% c("B01001_015","B01001_016",
                      "B01001_039","B01001_040") ~ "45_54",
      variable %in% c("B01001_017","B01001_018","B01001_019",
                      "B01001_041","B01001_042","B01001_043") ~ "55_64",
      variable %in% c("B01001_020","B01001_021","B01001_022","B01001_023",
                      "B01001_024","B01001_025","B01001_044","B01001_045",
                      "B01001_046","B01001_047","B01001_048","B01001_049") ~ "65plus",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(age_cat)) %>%
  group_by(GEOID, NAME, sex, age_cat) %>%
  summarise(estimate = sum(estimate), .groups = "drop")

age_marginals <- age_sex_marginals %>%
  group_by(GEOID, age_cat) %>%
  summarise(estimate = sum(estimate), .groups = "drop")

sex_marginals <- age_sex_marginals %>%
  group_by(GEOID, sex) %>%
  summarise(estimate = sum(estimate), .groups = "drop")

# Income
income_marginals <- income_acs %>%
  filter(variable != "B19001_001") %>%
  mutate(income_cat = case_when(
    variable %in% c("B19001_002","B19001_003","B19001_004") ~ "Under_20k",
    variable %in% c("B19001_005","B19001_006",
                    "B19001_007","B19001_008")              ~ "20k_40k",
    variable %in% c("B19001_009","B19001_010","B19001_011") ~ "40k_60k",
    variable == "B19001_012"                                ~ "60k_80k",
    variable == "B19001_013"                                ~ "80k_100k",
    variable %in% c("B19001_014","B19001_015",
                    "B19001_016","B19001_017")              ~ "Over_100k",
    TRUE ~ NA_character_
  )) %>%
  filter(!is.na(income_cat)) %>%
  group_by(GEOID, NAME, income_cat) %>%
  summarise(estimate = sum(estimate), .groups = "drop")

# Household size
size_marginals <- size_acs %>%
  filter(variable != "B11016_001") %>%
  mutate(size_cat = case_when(
    variable == "B11016_010"                                 ~ "1",
    variable %in% c("B11016_003","B11016_011")              ~ "2",
    variable %in% c("B11016_004","B11016_012")              ~ "3",
    variable %in% c("B11016_005","B11016_013")              ~ "4",
    variable %in% c("B11016_006","B11016_007","B11016_008",
                    "B11016_014","B11016_015","B11016_016") ~ "5plus",
    TRUE ~ NA_character_
  )) %>%
  filter(!is.na(size_cat)) %>%
  group_by(GEOID, NAME, size_cat) %>%
  summarise(estimate = sum(estimate), .groups = "drop")

# Vehicles
vehicles_marginals <- vehicles_acs %>%
  filter(variable != "B25044_001") %>%
  mutate(vehicles_cat = case_when(
    variable %in% c("B25044_003","B25044_010") ~ "0",
    variable %in% c("B25044_004","B25044_011") ~ "1",
    variable %in% c("B25044_005","B25044_012") ~ "2",
    variable %in% c("B25044_006","B25044_007","B25044_008",
                    "B25044_013","B25044_014","B25044_015") ~ "3plus",
    TRUE ~ NA_character_
  )) %>%
  filter(!is.na(vehicles_cat)) %>%
  group_by(GEOID, NAME, vehicles_cat) %>%
  summarise(estimate = sum(estimate), .groups = "drop")

# Home type
home_marginals <- home_acs %>%
  filter(variable != "B25024_001") %>%
  mutate(home_cat = case_when(
    variable == "B25024_002"                                 ~ "Single_family",
    variable %in% c("B25024_003","B25024_004","B25024_005") ~ "Small_multi",
    variable %in% c("B25024_006","B25024_007",
                    "B25024_008","B25024_009")              ~ "Large_multi",
    variable == "B25024_010"                                 ~ "Mobile",
    variable == "B25024_011"                                 ~ "Other",
    TRUE ~ NA_character_
  )) %>%
  filter(!is.na(home_cat)) %>%
  group_by(GEOID, NAME, home_cat) %>%
  summarise(estimate = sum(estimate), .groups = "drop")

pop_acs <- pull_acs("B01003")
# Get total pop and pop 16+ 
pop_total <- pop_acs %>%
  filter(variable == "B01003_001") %>%
  select(GEOID, NAME, total_pop = estimate)

pop_16plus <- emp_acs %>%
  filter(variable == "B23025_001") %>%
  select(GEOID, NAME, pop_16plus = estimate)

# Under-16 count
under_16 <- pop_total %>%
  left_join(pop_16plus, by = c("GEOID", "NAME")) %>%
  mutate(estimate = total_pop - pop_16plus,
         emp_cat  = "Not_employed") %>%
  select(GEOID, NAME, emp_cat, estimate)

# Original marginals (16+)
emp_marginals <- emp_acs %>%
  filter(variable != "B23025_001") %>%
  mutate(emp_cat = case_when(
    variable == "B23025_004"                                   ~ "Employed",
    variable %in% c("B23025_005", "B23025_006", "B23025_007") ~ "Not_employed",
    TRUE ~ NA_character_
  )) %>%
  filter(!is.na(emp_cat)) %>%
  group_by(GEOID, NAME, emp_cat) %>%
  summarise(estimate = sum(estimate), .groups = "drop")

# Add under-16 into Not_employed
emp_marginals <- bind_rows(emp_marginals, under_16) %>%
  group_by(GEOID, NAME, emp_cat) %>%
  summarise(estimate = sum(estimate), .groups = "drop")

# ══════════════════════════════════════════════════════════════════════════════
# STEP 3: BUILD TARGET DATA FRAMES FOR IPFR
# ══════════════════════════════════════════════════════════════════════════════

make_target <- function(df, cat_col) {
  df %>%
    select(GEOID, !!sym(cat_col), estimate) %>%
    pivot_wider(names_from = !!sym(cat_col), values_from = estimate) %>%
    rename(geo_GEOID = GEOID) %>%
    mutate(geo_GEOID = as.integer(geo_GEOID))
}

hh_target_income   <- make_target(income_marginals,   "income_cat")
hh_target_size     <- make_target(size_marginals,     "size_cat")
hh_target_vehicles <- make_target(vehicles_marginals, "vehicles_cat")
hh_target_home     <- make_target(home_marginals,     "home_cat")
per_target_emp     <- make_target(emp_marginals,      "emp_cat")

per_target_age <- age_marginals %>%
  select(GEOID, age_cat, estimate) %>%
  pivot_wider(names_from = age_cat, values_from = estimate) %>%
  rename(geo_GEOID = GEOID) %>%
  mutate(geo_GEOID = as.integer(geo_GEOID))

per_target_sex <- sex_marginals %>%
  select(GEOID, sex, estimate) %>%
  pivot_wider(names_from = sex, values_from = estimate) %>%
  rename(geo_GEOID = GEOID) %>%
  mutate(geo_GEOID = as.integer(geo_GEOID))

hh_targets <- list(
  INCOME_cat   = hh_target_income,
  PERSONS_cat  = hh_target_size,
  VEHICLES_cat = hh_target_vehicles,
  HOME_cat     = hh_target_home
)

per_targets <- list(
  EMPSTATUS_cat = per_target_emp,
  AGE_cat       = per_target_age,
  SEX_cat       = per_target_sex
)

# ══════════════════════════════════════════════════════════════════════════════
# STEP 4: RUN IPU
# ══════════════════════════════════════════════════════════════════════════════

result <- ipu(
  primary_seed         = hh_seed,
  primary_targets      = hh_targets,
  secondary_seed       = per_seed,
  secondary_targets    = per_targets,
  primary_id           = "id",
  secondary_importance = 1,
  max_iterations       = 3000,
  relative_gap         = 0.01,
  absolute_diff        = 99999,
  verbose              = TRUE
)

cat("IPU complete\n")
cat("Convergence stats:\n")
print(result$primary_comp %>% arrange(desc(abs(pct_diff))) %>% head(20))

# ══════════════════════════════════════════════════════════════════════════════
# STEP 5: GENERATE SYNTHETIC POPULATION
# ══════════════════════════════════════════════════════════════════════════════

# ── 5a. Deterministic expansion of households ─────────────────────────────────
synthetic_hh <- result$weight_tbl %>%
  mutate(n_copies = pmax(1, round(weight))) %>%
  uncount(n_copies) %>%             # ← no filter needed
  mutate(synthetic_id = row_number())

cat("Synthetic households:", nrow(synthetic_hh), "\n")
cat("\nHouseholds per county:\n")
table(synthetic_hh$geo_GEOID)

# ── 5b. Expand to persons ─────────────────────────────────────────────────────
synthetic_persons <- synthetic_hh %>%
  select(synthetic_id, geo_GEOID, id,
         INCOME_cat, PERSONS_cat, VEHICLES_cat, HOME_cat) %>%
  left_join(
    per_seed %>% select(id, EMPSTATUS_cat, AGE_cat, SEX_cat),
    by = "id",
    relationship = "many-to-many"
  ) %>%
  mutate(person_id = row_number())

cat("\nSynthetic persons:", nrow(synthetic_persons), "\n")
cat("\nPersons per county:\n")
table(synthetic_persons$geo_GEOID)

# ── 5c. Validate distributions ────────────────────────────────────────────────
validate_dist <- function(df, col, marginals, marg_col) {
  df %>%
    count(!!sym(col)) %>%
    mutate(synthetic_pct = round(n/sum(n)*100, 1)) %>%
    left_join(
      marginals %>%
        group_by(!!sym(marg_col)) %>%
        summarise(ACS_pct = round(sum(estimate)/sum(marginals$estimate)*100, 1),
                  .groups = "drop"),
      by = setNames(marg_col, col)
    ) %>%
    mutate(diff = synthetic_pct - ACS_pct)
}

cat("\nHousehold size:\n")
print(validate_dist(synthetic_hh, "PERSONS_cat", size_marginals, "size_cat"))

cat("\nIncome:\n")
print(validate_dist(synthetic_hh, "INCOME_cat", income_marginals, "income_cat"))

cat("\nVehicles:\n")
print(validate_dist(synthetic_hh, "VEHICLES_cat", vehicles_marginals, "vehicles_cat"))

cat("\nHome type:\n")
print(validate_dist(synthetic_hh, "HOME_cat", home_marginals, "home_cat"))

cat("\nAge:\n")
print(validate_dist(synthetic_persons, "AGE_cat", age_marginals, "age_cat"))

cat("\nSex:\n")
print(validate_dist(synthetic_persons, "SEX_cat", sex_marginals, "sex"))

cat("\nEmployment:\n")
print(validate_dist(synthetic_persons, "EMPSTATUS_cat", emp_marginals, "emp_cat"))


# ── Validation by county ──────────────────────────────────────────────────────

validate_county <- function(df, col, marginals, marg_col, geoid_col = "GEOID") {
  df %>%
    count(geo_GEOID, !!sym(col)) %>%
    group_by(geo_GEOID) %>%
    mutate(synthetic_pct = round(n/sum(n)*100, 1)) %>%
    ungroup() %>%
    left_join(
      marginals %>%
        group_by(!!sym(geoid_col), !!sym(marg_col)) %>%
        summarise(estimate = sum(estimate), .groups = "drop") %>%
        group_by(!!sym(geoid_col)) %>%
        mutate(ACS_pct = round(estimate/sum(estimate)*100, 1)) %>%
        ungroup() %>%
        mutate(geo_GEOID = as.integer(!!sym(geoid_col))) %>%
        select(geo_GEOID, !!sym(marg_col), ACS_pct),
      by = setNames(c("geo_GEOID", marg_col), c("geo_GEOID", col))
    ) %>%
    mutate(diff = synthetic_pct - ACS_pct) %>%
    select(geo_GEOID, !!sym(col), synthetic_pct, ACS_pct, diff) %>%
    arrange(geo_GEOID, !!sym(col))
}

cat("Household size by county:\n")
print(validate_county(synthetic_hh, "PERSONS_cat", 
                      size_marginals, "size_cat"), n = 30)

cat("\nIncome by county:\n")
print(validate_county(synthetic_hh, "INCOME_cat", 
                      income_marginals, "income_cat"), n = 30)

cat("\nVehicles by county:\n")
print(validate_county(synthetic_hh, "VEHICLES_cat", 
                      vehicles_marginals, "vehicles_cat"), n = 30)

cat("\nHome type by county:\n")
print(validate_county(synthetic_hh, "HOME_cat", 
                      home_marginals, "home_cat"), n = 30)

cat("\nAge by county:\n")
print(validate_county(synthetic_persons, "AGE_cat", 
                      age_marginals, "age_cat"), n = 40)

cat("\nSex by county:\n")
print(validate_county(synthetic_persons, "SEX_cat", 
                      sex_marginals, "sex"), n = 15)

cat("\nEmployment by county:\n")
print(validate_county(synthetic_persons, "EMPSTATUS_cat", 
                      emp_marginals, "emp_cat"), n = 15)


synthetic_persons <- synthetic_hh %>%
  select(synthetic_id, geo_GEOID, id,
         INCOME_cat, PERSONS_cat, VEHICLES_cat, HOME_cat) %>%
  left_join(
    per_seed %>% select(id, PERSONNUMBER, EMPSTATUS_cat, AGE_cat, SEX_cat),
    by = "id",
    relationship = "many-to-many"
  ) %>%
  rename(
    HOUSEHOLDNUMBER = id,
    synthetic_hh_id = synthetic_id
  ) %>%
  mutate(
    synthetic_person_id = row_number()
  ) %>%
  select(
    synthetic_hh_id,
    synthetic_person_id,
    geo_GEOID,
    HOUSEHOLDNUMBER,
    PERSONNUMBER,
    INCOME_cat,
    PERSONS_cat,
    VEHICLES_cat,
    HOME_cat,
    AGE_cat,
    SEX_cat,
    EMPSTATUS_cat
  )

cat("Synthetic persons:", nrow(synthetic_persons), "\n")
head(synthetic_persons)

# Total population from ACS age/sex marginals
acs_population <- age_sex_marginals %>%
  group_by(GEOID) %>%
  summarise(ACS_population = sum(estimate), .groups = "drop") %>%
  mutate(county = case_when(
    GEOID == "18019" ~ "Clark IN",
    GEOID == "18043" ~ "Floyd IN",
    GEOID == "21029" ~ "Bullitt KY",
    GEOID == "21111" ~ "Jefferson KY",
    GEOID == "21185" ~ "Oldham KY"
  ))

cat("ACS 2019 Population by county:\n")
print(acs_population)
cat("\nTotal KIPDA population:", sum(acs_population$ACS_population), "\n")

# Compare to synthetic population
synthetic_persons %>%
  count(geo_GEOID) %>%
  rename(synthetic = n) %>%
  left_join(
    acs_population %>% mutate(geo_GEOID = as.integer(GEOID)),
    by = "geo_GEOID"
  ) %>%
  mutate(pct_diff = round((synthetic - ACS_population) / ACS_population * 100, 1)) %>%
  select(county, ACS_population, synthetic, pct_diff)

# ══════════════════════════════════════════════════════════════════════════════
# PART 3: ACTIVITY CHAINS AND NHTS RESAMPLING
# ══════════════════════════════════════════════════════════════════════════════
synthetic_persons_with_chains <- synthetic_persons %>%
  left_join(
    activity_chain_table,
    by = c("HOUSEHOLDNUMBER", "PERSONNUMBER")
  )

trippub <- read.csv("trippub.csv")   # 2017 NHTS trip file


# ── NHTS chain length per person ──────────────────────────────────────────────
nhts_chain_length <- trippub %>%
  filter(HHSTATE %in% c("KY", "IN")) %>%
  filter(TRPMILES > 0) %>%
  group_by(HOUSEID, PERSONID) %>%
  summarise(
    n_trips      = max(TDTRPNUM),
    chain_length = max(TDTRPNUM) + 1,  # trips + 1 = activities
    weight       = first(WTTRDFIN),
    .groups      = "drop"
  )

cat("NHTS persons KY+IN:", nrow(nhts_chain_length), "\n")

# Weighted distribution
nhts_dist <- nhts_chain_length %>%
  count(chain_length, wt = weight) %>%
  mutate(nhts_pct = round(n / sum(n) * 100, 1)) %>%
  select(chain_length, nhts_pct)

cat("\nNHTS chain length distribution:\n")
print(nhts_dist)

# ── Synthetic chain length ─────────────────────────────────────────────────────
synthetic_dist <- synthetic_persons_with_chains %>%
  mutate(chain_length = str_count(activity_chain, "-") + 1) %>%
  count(chain_length) %>%
  mutate(synthetic_pct = round(n / sum(n) * 100, 1)) %>%
  select(chain_length, synthetic_pct)

cat("\nSynthetic chain length distribution:\n")
print(synthetic_dist)

# ── Compare ────────────────────────────────────────────────────────────────────
cat("\nComparison:\n")
nhts_dist %>%
  full_join(synthetic_dist, by = "chain_length") %>%
  mutate(diff = synthetic_pct - nhts_pct) %>%
  arrange(chain_length) %>%
  print(n = 20)

###############################Sample trip Length#################################
set.seed(123)

synthetic_with_length <- synthetic_persons_with_chains %>%
  mutate(chain_length = str_count(activity_chain, "-") + 1)

total_synthetic <- nrow(synthetic_with_length)

nhts_targets <- nhts_dist %>%
  mutate(target_n = round(nhts_pct / 100 * total_synthetic)) %>%
  filter(!is.na(nhts_pct))

# Target distribution from current synthetic (matches ACS)
target_dist <- synthetic_with_length %>%
  count(EMPSTATUS_cat, AGE_cat, SEX_cat) %>%
  mutate(pct = n / sum(n)) %>%
  select(EMPSTATUS_cat, AGE_cat, SEX_cat, pct)

cat("Number of strata:", nrow(target_dist), "\n")
print(target_dist, n = 20)

resampled_list <- list()

for (i in 1:nrow(nhts_targets)) {
  cl       <- nhts_targets$chain_length[i]
  n_target <- nhts_targets$target_n[i]
  
  pool <- synthetic_with_length %>%
    filter(chain_length == cl)
  
  cat("Chain length:", cl, "| Pool:", nrow(pool),
      "| Target:", n_target, "\n")
  
  if (nrow(pool) == 0) {
    cat("  No records — skipping\n")
    next
  }
  
  sampled_strata_list <- list()
  
  for (j in 1:nrow(target_dist)) {
    emp  <- target_dist$EMPSTATUS_cat[j]
    age  <- target_dist$AGE_cat[j]
    sex  <- target_dist$SEX_cat[j]
    pct  <- target_dist$pct[j]
    n_s  <- round(pct * n_target)
    
    if (n_s == 0) next
    
    # Try exact match first
    pool_s <- pool %>%
      filter(EMPSTATUS_cat == emp,
             AGE_cat       == age,
             SEX_cat       == sex)
    
    # Fall back to employment + age if no exact match
    if (nrow(pool_s) == 0) {
      pool_s <- pool %>%
        filter(EMPSTATUS_cat == emp,
               AGE_cat       == age)
    }
    
    # Fall back to employment only
    if (nrow(pool_s) == 0) {
      pool_s <- pool %>%
        filter(EMPSTATUS_cat == emp)
    }
    
    # Fall back to full pool
    if (nrow(pool_s) == 0) {
      pool_s <- pool
    }
    
    # sampled_strata_list[[j]] <- pool_s %>%
    #   sample_n(size = n_s, replace = TRUE)
    # Ensure all pool_s members appear at least once
    if (n_s >= nrow(pool_s)) {
      # Sample with replacement, but first include all pool_s once
      extra_n <- n_s - nrow(pool_s)
      sampled_strata_list[[j]] <- bind_rows(
        pool_s,  # all persons included once
        pool_s %>% sample_n(size = extra_n, replace = TRUE)  # fill rest randomly
      )
    } else {
      # Target smaller than pool — just sample n_s
      sampled_strata_list[[j]] <- pool_s %>%
        sample_n(size = n_s, replace = FALSE)
    }
    
  }
  
  resampled_list[[i]] <- bind_rows(sampled_strata_list)
}

synthetic_resampled <- bind_rows(resampled_list) %>%
  mutate(person_id = row_number())

cat("\nTotal resampled:", nrow(synthetic_resampled), "\n")

# ── Verify all distributions ──────────────────────────────────────────────────
cat("\nChain length vs NHTS:\n")
synthetic_resampled %>%
  count(chain_length) %>%
  mutate(synthetic_pct = round(n/sum(n)*100, 1)) %>%
  left_join(nhts_dist, by = "chain_length") %>%
  mutate(diff = synthetic_pct - nhts_pct) %>%
  arrange(chain_length) %>%
  print()

cat("\nEmployment vs ACS:\n")
synthetic_resampled %>%
  count(EMPSTATUS_cat) %>%
  mutate(synthetic_pct = round(n/sum(n)*100, 1)) %>%
  left_join(
    emp_marginals %>%
      group_by(emp_cat) %>%
      summarise(ACS_pct = round(sum(estimate)/sum(emp_marginals$estimate)*100, 1)),
    by = c("EMPSTATUS_cat" = "emp_cat")
  ) %>%
  mutate(diff = synthetic_pct - ACS_pct) %>%
  print()

cat("\nAge vs ACS:\n")
synthetic_resampled %>%
  count(AGE_cat) %>%
  mutate(synthetic_pct = round(n/sum(n)*100, 1)) %>%
  left_join(
    age_marginals %>%
      group_by(age_cat) %>%
      summarise(ACS_pct = round(sum(estimate)/sum(age_marginals$estimate)*100, 1)),
    by = c("AGE_cat" = "age_cat")
  ) %>%
  mutate(diff = synthetic_pct - ACS_pct) %>%
  print()

cat("\nSex vs ACS:\n")
synthetic_resampled %>%
  count(SEX_cat) %>%
  mutate(synthetic_pct = round(n/sum(n)*100, 1)) %>%
  left_join(
    sex_marginals %>%
      group_by(sex) %>%
      summarise(ACS_pct = round(sum(estimate)/sum(sex_marginals$estimate)*100, 1)),
    by = c("SEX_cat" = "sex")
  ) %>%
  mutate(diff = synthetic_pct - ACS_pct) %>%
  print()

saveRDS(synthetic_resampled, "synthetic_resampled.rds")
