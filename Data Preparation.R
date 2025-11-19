
povertydata = readxl::read_xlsx("Poverty2023.xlsx", skip = 3)

colnames(povertydata) <- povertydata[1,] 
povertydata <- povertydata[-1,]

povertydata <- povertydata|>
  dplyr::select(
    FIPS_Code, 
    State = Stabr,
    County = Area_Name, 
    All_Poverty = POVALL_2023,
    Poverty_Percent = PCTPOVALL_2023
  )

bordercounties = readxl::read_xlsx("Border Counties.xlsx")

povertydata <- povertydata |> 
  dplyr::left_join(bordercounties, by = "FIPS_Code")

povertydata <- povertydata|>
  dplyr::select(
    FIPS_Code, 
    State,
    County = County.x, 
    All_Poverty,
    Poverty_Percent,
    Border
  )

foodaccess = readxl::read_xlsx("FoodAccessData.xlsx")

foodaccess <- foodaccess |>
  dplyr::select(
    State,
    County,
    Population2010 = Pop2010,
    HousingUnits2010 = OHU2010,
    LAPop.5Mile = lapophalf,
    LAPercent.5Mile = lapophalfshare,
    LAPop1Mile = lapop1,
    LAPercent1Mile = lapop1share,
    LAPop10Mile = lapop10,
    LAPercent10Mile  = lapop10share,
    LAPop20Mile = lapop20,
    LAPercent20Mile = lapop20share,
    HousingUnitsNoVehicle = TractHUNV,
    HousingUnitsSNAP = TractSNAP
  )

povertydata <- povertydata |>
  mutate(Border = replace_na(Border, "No"))

state_lookup <- data.frame(
  State_Abbr = c("AL", "AK", "AZ", "AR", "CA", "CO", "CT", "DE", "FL", "GA", 
                 "HI", "ID", "IL", "IN", "IA", "KS", "KY", "LA", "ME", "MD", 
                 "MA", "MI", "MN", "MS", "MO", "MT", "NE", "NV", "NH", "NJ", 
                 "NM", "NY", "NC", "ND", "OH", "OK", "OR", "PA", "RI", "SC", 
                 "SD", "TN", "TX", "UT", "VT", "VA", "WA", "WV", "WI", "WY"),
  State_Full = c("ALABAMA", "ALASKA", "ARIZONA", "ARKANSAS", "CALIFORNIA", 
                 "COLORADO", "CONNECTICUT", "DELAWARE", "FLORIDA", "GEORGIA", 
                 "HAWAII", "IDAHO", "ILLINOIS", "INDIANA", "IOWA", "KANSAS", 
                 "KENTUCKY", "LOUISIANA", "MAINE", "MARYLAND", "MASSACHUSETTS", 
                 "MICHIGAN", "MINNESOTA", "MISSISSIPPI", "MISSOURI", "MONTANA", 
                 "NEBRASKA", "NEVADA", "NEW HAMPSHIRE", "NEW JERSEY", "NEW MEXICO", 
                 "NEW YORK", "NORTH CAROLINA", "NORTH DAKOTA", "OHIO", "OKLAHOMA", 
                 "OREGON", "PENNSYLVANIA", "RHODE ISLAND", "SOUTH CAROLINA", 
                 "SOUTH DAKOTA", "TENNESSEE", "TEXAS", "UTAH", "VERMONT", 
                 "VIRGINIA", "WASHINGTON", "WEST VIRGINIA", "WISCONSIN", "WYOMING")
)

foodaccess <- foodaccess |>
  mutate(across(-c(State, County), as.numeric))

foodaccess <- foodaccess |>
  mutate(across(where(is.numeric), ~replace_na(.x, 0)))


foodaccess_county <- foodaccess |>
  group_by(State, County) |>
  summarise(
    Population2010 = sum(Population2010, na.rm = TRUE),
    HousingUnits2010 = sum(HousingUnits2010, na.rm = TRUE),
    LAPop.5Mile = sum(LAPop.5Mile, na.rm = TRUE),
    LAPercent.5Mile = sum(LAPop.5Mile, na.rm = TRUE) / sum(Population2010, na.rm = TRUE) * 100,
    LAPop1Mile = sum(LAPop1Mile, na.rm = TRUE),
    LAPercent1Mile = sum(LAPop1Mile, na.rm = TRUE) / sum(Population2010, na.rm = TRUE) * 100,
    LAPop10Mile = sum(LAPop10Mile, na.rm = TRUE),
    LAPercent10Mile = sum(LAPop10Mile, na.rm = TRUE) / sum(Population2010, na.rm = TRUE) * 100,
    LAPop20Mile = sum(LAPop20Mile, na.rm = TRUE),
    LAPercent20Mile = sum(LAPop20Mile, na.rm = TRUE) / sum(Population2010, na.rm = TRUE) * 100,
    HousingUnitsNoVehicle = sum(HousingUnitsNoVehicle, na.rm = TRUE),
    HousingUnitsSNAP = sum(HousingUnitsSNAP, na.rm = TRUE),
    .groups = "drop"
  )

foodaccess_county <- foodaccess_county |>
  mutate(
    State = str_trim(State),
    County = str_trim(County),
    State = toupper(State),
    County = toupper(County),
    County = str_remove(County, " COUNTY$")
  )

foodaccess_county <- foodaccess_county |>
  left_join(state_lookup, by = c("State" = "State_Full")) |>
  mutate(State = State_Abbr) |>
  select(-State_Abbr)

povertydata <- povertydata |>
  mutate(
    State = str_trim(State),
    County = str_trim(County),
    State = toupper(State),
    County = toupper(County),
    County = str_remove(County, " COUNTY$")
  )

combined_data <- povertydata |>
  left_join(foodaccess_county, by = c("State", "County"))

combined_data <- povertydata |>
  left_join(foodaccess_county, by = c("State", "County")) |>
  filter(!is.na(Population2010))

healthdata = readxl::read_xlsx("HealthData.xlsx", skip = 84)

healthdata <- healthdata |>
  dplyr::select(
    statefips, 
    countyfips,
    Uninsured = NUI,
    Insured = NIC
  ) |>
  mutate(
    statefips = as.character(statefips),
    countyfips = as.character(countyfips),
    Uninsured = as.numeric(Uninsured),
    Insured = as.numeric(Insured)
  ) |>
  mutate(
    statefips = str_pad(statefips, 2, pad = "0"),
    countyfips = str_pad(countyfips, 3, pad = "0"),
    FIPS_Code = paste0(statefips, countyfips)
  ) |>
  group_by(FIPS_Code) |>
  summarise(
    Uninsured = sum(Uninsured, na.rm = TRUE),
    Insured = sum(Insured, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    Total = Uninsured + Insured,
    Uninsured_Percent = (Uninsured / Total) * 100,
    Insured_Percent = (Insured / Total) * 100
  )

combined_data <- combined_data |>
  left_join(healthdata, by = "FIPS_Code")

combined_data <- na.omit(combined_data)
combined_data <- combined_data |>
  mutate(
    Poverty_Percent = as.numeric(Poverty_Percent),
    All_Poverty = as.numeric(All_Poverty)
  )

combined_data <- combined_data |>
  mutate(across(where(is.numeric), ~round(.x, 4)))

readr::write_csv(combined_data, "Cleaned_Data.csv")


