## CODE FOR CREATING DISTRICT INPUT-OUTPUT MASTER EXCEL FILE ##

## PART 1: INPUT DATA ##
# 1.1: Start with USAspending - read in cleaned contracts and grants data #
contracts <- read.csv(file.path(input_path, paste0(f_year, c_file))) |>
  filter(awarding_agency_name != DOE)

grants <- read.csv(file.path(input_path, paste0(f_year, g_file))) |>
  filter(awarding_agency_name != DOE)

# Aggregate dataframes by district, rename columns, and merge contracts and grants together into usaspending
contracts <- agg_district(contracts) |>
  rename(contract_spending = spending)
grants <- agg_district(grants)|>
  rename(grant_spending = spending)

usaspending <- full_join(contracts, grants, by = "recipient_congressional_district") |>
  mutate(across(where(is.numeric), ~ replace_na(.x, 0)),
         event_value_spending = contract_spending + grant_spending) |>
  rename(district = recipient_congressional_district) |>
  select(district, event_value_spending)

# 1.2: Read in SmartPay data by district, and modify to keep the necessary rows/columns #
smartpay <- read.xlsx(file.path(input_path, paste0(spay_file, f_year, xlsx_pat)), sheet = 2)

smartpay <- smartpay |>
  select(7, 11) |>
  rename(district = District, smartpay_spending = Total) |>
  slice_head(n = 52) |>
  mutate(district = as.integer(district))

# 1.3: Read in, and aggregate by district, the VA direct payments data #
va_benefits <- read.csv(file.path(input_path, paste0(f_year, va_file)))
va_benefits <- va_benefits |>
  group_by(congressional_district) |>
  summarize(household_spending = sum(spending, na.rm = T)) |>
  rename(district = congressional_district)

# 1.4: Combine all three spending data sources by district to get total input spending per district #
input_spend <- Reduce(function(x,y) merge(x = x, y = y, by = "district", all = T),
                      list(usaspending, va_benefits, smartpay))
input_spend <- input_spend |>
  mutate(across(where(is.numeric), ~ replace_na(., 0)),
         input_spending = event_value_spending + household_spending + smartpay_spending)

# 1.5: Read in direct employment data that is already aggregated by district, and modify to keep the necessary rows/columns#
input_emp <- read_xlsx(file.path(input_path, paste0(f_year, emp_file)), sheet = 2)

input_emp <- input_emp |>
  rename(input_emp = total_emp) |>
  select(district, mili_emp, civil_emp, input_emp)

# 1.6: Combine employment and spending data together to get all input spending and employment for districts. remove previous variables from environment #
DistrictInputs <- merge(input_spend, input_emp, by = "district", all = T)
rm(contracts, grants, usaspending, smartpay, va_benefits, input_spend, input_emp)


## PART 2: OUTPUT DATA ##

# Read in the District Economic Indicators Excel sheet for direct output and employment 
district_econ_indicators <- read.xlsx(file.path(temp_path, paste0(year, econ_d_file)))

# 2.1: Direct Output AND Employment - use "district_econ_indicators" and select the district, direct impact, output, and employment columns #
DirectDistrict <- district_econ_indicators |>
  select ("district", "impact", "output", "employment") |>
  mutate(district = as.integer(str_remove(district, "ca-"))) |>
  filter(impact == "1 - Direct") |>
  rename(direct_district_output = output, direct_district_fte = employment) |>
  select("district", "direct_district_output", "direct_district_fte")

# Now read in the needed files for calculating the districts' indirect and induced output and employment
county_econ_indicators <- read.xlsx(file.path(temp_path, paste0(year, econ_c_file)))
cd_proportion <- read.csv(file.path(input_path, cd_pop_file)) |>
  rename(county = geography)

# 2.2: Induced Output and Employment - grab the induced data from the County Econ Indicators file #
InducedCounty <- county_econ_indicators |> 
  select ("county", "impact", "total_output", "total_employment") |>
  filter(impact == "3 - Induced") |>
  rename(induced_county_output = total_output, induced_county_fte = total_employment) |>
  select("county", "induced_county_output", "induced_county_fte") |>
  mutate(county = toupper(county))

# Use the cd_proportion to distribute induced county output and employment to the districts, and aggregate the results to the respective districts
InducedDistrict <- InducedCounty |>
  right_join(cd_proportion, by = "county") |>
  mutate(induced_district_fte = induced_county_fte * percentage,
         induced_district_output = induced_county_output * percentage) |>
  select("district", "induced_district_output", "induced_district_fte") |>
  group_by(district) |>
  summarize(across(where(is.numeric), \(x) sum(x, na.rm = T)))

# 2.3: Indirect Output and Employment - grab the indirect data from the County Econ Indicators file and merge them #
IndirectCounty <- county_econ_indicators |> 
  select ("county", "impact", "total_output", "total_employment") |>
  filter(impact == "2 - Indirect") |>
  rename(indirect_county_output = total_output, indirect_county_fte = total_employment) |>
  select("county", "indirect_county_output", "indirect_county_fte") |>
  mutate(county = toupper(county))

# Merge in districts' direct output and employment data with counties' indirect results to calculate districts' indirect results
IndirectCountyProp <- merge(IndirectCounty, cd_proportion, by = "county")

DistrictD_CountyI <- left_join(DirectDistrict, IndirectCountyProp, by = "district") |>
  rename(countypop2020 = population) |>
  select(county, district, percentage, countypop2020, everything())

# Calculate the districts' 2020 population, which is used to apportion the district's share in each county, and multiply this share by the districts' direct output and employment
DistrictPop2020 <- DistrictD_CountyI |>
  group_by(district) |>
  summarize(districtpop2020 = sum(countypop2020, na.rm = T))

DistrictD_CountyI <- DistrictD_CountyI |>
  right_join(DistrictPop2020, by = "district") |>
  select(1:4, districtpop2020, everything()) |>
  mutate(CountyDistrictShare = countypop2020 / districtpop2020,
         CountyDistrictDirectOutput = direct_district_output * CountyDistrictShare,
         CountyDistrictDirectEmployment = direct_district_fte * CountyDistrictShare)

# Create two columns that aggregate the CountyDistrict output and employment, and merge back into the original data frame DistrictD_CountyI
CountyDistrictDirectSum <- DistrictD_CountyI |>
  group_by(county) |>
  summarize(CountyDistrictDirectOutputSum = sum(CountyDistrictDirectOutput, na.rm = T),
            CountyDistrictDirectEmploymentSum = sum(CountyDistrictDirectEmployment, na.rm = T))

DistrictD_CountyI <- DistrictD_CountyI |>
  full_join(CountyDistrictDirectSum, by = "county") |>
  relocate(CountyDistrictDirectOutputSum, .after= CountyDistrictDirectOutput)

# Calculate the countydistricts' direct output and employment share, and then multiply the share by the counties' indirect output and employment to determine the counties' share of indirect output and employment
DistrictD_CountyI <- DistrictD_CountyI |>
  mutate(CountyDistrictDirectOutputShare = CountyDistrictDirectOutput / CountyDistrictDirectOutputSum,
         CountyDistrictDirectEmploymentShare = CountyDistrictDirectEmployment / CountyDistrictDirectEmploymentSum,
         CountyShareOutput = CountyDistrictDirectOutputShare * indirect_county_output,
         CountyShareEmployment = CountyDistrictDirectEmploymentShare * indirect_county_fte)

# Aggregate the county's shared output and employment by district to get each district's indirect output and employment
IndirectDistrict <- DistrictD_CountyI |>
  group_by(district) |>
  summarize(indirect_district_output = sum(CountyShareOutput, na.rm = T),
            indirect_district_fte = sum(CountyShareEmployment, na.rm = T))

# 2.4: Combine all data frames into one, reorder columns, and calculate totals #
DistrictOutputs <- Reduce(function(x,y) merge(x = x, y = y, by = "district"),
                          list(DirectDistrict, IndirectDistrict, InducedDistrict)) |>
  select(district, ends_with("output"), ends_with("fte")) |>
  mutate(total_district_output = rowSums(across(ends_with("output")), na.rm = T),
         total_district_fte = rowSums(across(ends_with("fte")), na.rm = T)) |>
  relocate(total_district_output, .before = direct_district_fte)

# Combine the county input and output data into one dataframe, rename columns, and remove prior variables from environment
DistrictIOData <- merge(DistrictInputs, DistrictOutputs, by = "district", all = T)
colnames(DistrictIOData)[9:16] <- c("direct_output", "indirect_output", "induced_output", "total_output",
                                     "direct_fte", "indirect_fte", "induced_fte", "total_fte")

rm(district_econ_indicators, DirectDistrict, county_econ_indicators, cd_proportion, InducedCounty, InducedDistrict,
   IndirectCounty, IndirectCountyProp, DistrictD_CountyI, DistrictPop2020)


## UTILIZE CENSUS DATA TO GET EACH DISTRICT'S EMPLOYMENT AND POPULATION NUMBERS ##

# Read in variables needed to do census API call
Sys.setenv(CENSUS_KEY = c_key)

# Reload .Renviron
readRenviron("~/.Renviron")

# Check to see that the expected key is output in your R console
Sys.getenv("CENSUS_KEY")

state_call = paste0("state:", state_fips) 
regionin_call = paste0(state_call, "+congressional district:", dist_list)

# Run API calls to get population and employment data from Census ACS. Clean up data as needed
# DISTRICTS' POPULATION #
districts_pop <- getCensus(
  name = "acs/acs5",
  vintage = c_year, 
  vars = c("NAME", "B01003_001E"), 
  region = "county (or part):*", 
  regionin = regionin_call)

districts_pop <- districts_pop |>
  group_by(congressional_district) |>
  summarize(pop = sum(B01003_001E, na.rm = T)) |>
  mutate_if(is.character, as.integer)

# DISTRICTS' EMPLOYMENT #
districts_emp <- getCensus(
  name = "acs/acs5",
  vintage = c_year, 
  vars = c("NAME", "B23025_004E", "B23025_006E"), 
  region = "county (or part):*", 
  regionin = regionin_call)

districts_emp <- districts_emp |>
  mutate(emp = B23025_004E + B23025_006E) |>
  group_by(congressional_district) |>
  summarize(emp = sum(emp, na.rm = T)) |>
  mutate_if(is.character, as.integer)

# Merge the population and employment dataframes, and then merge those to the final IO data to have it all in one
dist_pop_emp <- left_join(districts_pop, districts_emp, by = "congressional_district") |>
  rename(district = congressional_district, population = pop)

# Calculate per 100k figures and % of district employment, and reorder columns
DistrictIOData <- full_join(DistrictIOData, dist_pop_emp) |>
  mutate(input_spending_per_100k = (input_spending / population) * 100e3,
         input_emp_per_100k = (input_emp / population) * 100e3,
         econ_output_per_100k = (total_output / population) * 100e3,
         fte_per_100k = (total_fte / population) * 100e3,
         percent_district_emp = total_fte / emp) |>
  select(district, population, contains("spending"), contains("emp"), contains("output"), contains("fte")) |>
  relocate(emp, percent_district_emp, .after = last_col())


## FINAL STEP: write data into file. All done! ##
write.xlsx(DistrictIOData, file.path(output_path, paste0(year, "_district_input_output_data.xlsx")))