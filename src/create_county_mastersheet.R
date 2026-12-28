## CODE FOR CREATING COUNTY INPUT-OUTPUT MULTI-SHEET MASTER EXCEL FILE ##

## PART 1: INPUT DATA ##
# 1.1: Start with USAspending - read in cleaned contracts and grants data #
contracts <- read.csv(file.path(input_path, paste0(f_year, c_file))) |>
  filter(awarding_agency_name != DOE)

grants <- read.csv(file.path(input_path, paste0(f_year, g_file))) |>
  filter(awarding_agency_name != DOE)

# Aggregate dataframes by county, rename columns, and merge contracts and grants together into usaspending
contracts <- agg_county(contracts) |>
  rename(contract_spending = spending)
grants <- agg_county(grants)|>
  rename(grant_spending = spending)

usaspending <- full_join(contracts, grants, by = "recipient_county_name") |>
  mutate(across(where(is.numeric), ~ replace_na(.x, 0)),
         event_value_spending = contract_spending + grant_spending) |>
  rename(county = recipient_county_name) |>
  select(county, event_value_spending)

# 1.2: Read in SmartPay data by county, and modify to keep the necessary rows/columns #
smartpay <- read.xlsx(file.path(input_path, paste0(spay_file, f_year, xlsx_pat)), sheet = 1)

smartpay <- smartpay |>
  select(1, 5) |>
  slice_head(n = 58) |>
  rename(county = County, smartpay_spending = Total) |>
  mutate(county = toupper(county))

# 1.3: Read in, and aggregate by county, the VA direct payments data #
va_benefits <- read.csv(file.path(input_path, paste0(f_year, va_file)))
va_benefits <- agg_county(va_benefits)|>
  rename(county = recipient_county_name, household_spending = spending)

# 1.4: Combine all three spending data sources by county to get total input spending per county #
input_spend <- Reduce(function(x,y) merge(x = x, y = y, by = "county", all = T),
                         list(usaspending, va_benefits, smartpay))
input_spend <- input_spend |>
  mutate(across(where(is.numeric), ~ replace_na(., 0)),
         input_spending = event_value_spending + household_spending + smartpay_spending)

# 1.5: Read in direct employment data that is already aggregated by county, and modify to keep the necessary rows/columns#
input_emp <- read.xlsx(file.path(input_path, paste0(f_year, emp_file)), sheet = 1)

input_emp <- input_emp |>
  rename(input_emp = total_emp) |>
  select(county, mili_emp, civil_emp, input_emp)

# 1.6: Combine employment and spending data together to get all input spending and employment for counties. remove previous variables from environment #
CountyInputs <- merge(input_spend, input_emp, by = "county", all = T)
rm(contracts, grants, usaspending, smartpay, va_benefits, input_spend, input_emp)


## PART 2: OUTPUT DATA ##

# Read in the county Economic Indicators and county Tax Results Excel files
county_econ_indicators <- read.xlsx(file.path(temp_path, paste0(year, econ_c_file)))
county_tax_results <- read.xlsx(file.path(temp_path, paste0(year, tax_c_file)))

# 2.1: county Output AND Employment - use "county_econ_indicators" to select and/or rename needed columns #
EconOutput <- county_econ_indicators |> 
  select(county, impact, total_output) |>
  rename(total_econ_output = total_output)

OutputEmployment <- county_econ_indicators |> 
  select(county, impact, total_employment) |>
  rename(total_fte = total_employment)

# 2.2: county Tax Results - use "county_tax_results," add a column for total local tax revenue, and select and/or rename needed columns #
county_tax_results <- county_tax_results |>
  mutate(local_tax = total_sub_county_general + total_sub_county_special_district + total_county_rev) |>
  select(county, impact, local_tax, total_state, total_federal, total) |>
  rename(state_tax = total_state, federal_tax = total_federal, total_tax = total)

# 2.3: Combine all of the county output dataframes into one #
CountyOutputs <- Reduce(function(x,y,z) merge(x = x, y = y, z = z, c("county", "impact")), 
                        list(EconOutput, OutputEmployment, county_tax_results))

# Modify impact column to remove unnecessary text
CountyOutputs <- CountyOutputs |>
  mutate(impact = case_when(impact == "1 - Direct" ~ "direct",
                            impact == "2 - Indirect" ~ "indirect",
                            impact == "3 - Induced" ~ "induced",
                            T ~ "total"))

# Rearrange data so that each row corresponds to a county, uppercase county names, and rename and reorder columns
CountyOutputs <- CountyOutputs |>
  gather(variable, value, -(county:impact)) |>
  unite(temp, impact, variable) |>
  spread(temp, value) |>
  mutate(county = toupper(county)) |>
  rename_with(~ str_remove(.x, "total_econ_"), .cols = ends_with("output")) |>
  rename_with(~ str_remove(.x, "total_"), .cols = ends_with("fte")) |>
  select(county, ends_with("output"), ends_with("fte"), ends_with("local_tax"),
         ends_with("state_tax"), ends_with("federal_tax"), ends_with("total_tax"))

# Combine the county input and output data into one dataframe, and remove prior variables from environment
CountyIOData <- merge(CountyInputs, CountyOutputs, by = "county", all = T)
rm(county_econ_indicators, county_tax_results, EconOutput, OutputEmployment, CountyInputs, CountyOutputs)


## REGIONALIZE DATA - read in regions crosswalk ##
regions_cw <- read.csv(file.path(input_path, reg_file), fileEncoding = "UTF-8-BOM")

# Merge crosswalk to get regions for every county, and relocate the regions column next to the county column
CountyIOData <- merge(CountyIOData, regions_cw, by = ("county"), all = T)
CountyIOData <- CountyIOData |>
  relocate(region, .after = county)

# Create new dataframe that provides regional aggregates
Regionsag <- CountyIOData |> 
  select(-(county)) |> #get rid of County column (it breaks the code below)
  group_by(region) |> #group by region
  summarize(across(where(is.numeric), \(x) sum(x, na.rm = T))) |> #sum all numeric columns and ignore NAs
  mutate(county = "REGION") |> #make a county column with all values as "region"
  relocate(county, .before = region) #move the county column to the front

# Vertically merge aggregated regional data with CountyIOData
CountyIOData <- rbind(CountyIOData, Regionsag)


## ADD % OF EMPLOYMENT PER COUNTY ## - this is percentage of total jobs in a county/region that are supported by national security activity
lf_county <- read.xlsx(file.path(input_path, paste0(f_year, edd_file)))

lf_county <- lf_county |>
  slice(3:60) |>
  select(1,5) |>
  rename(county = `State.of.California.December.12,.2025.March.2024.Benchmark`,
         employment = X5) |>
  mutate(employment = as.numeric(employment))

# Merge regions crosswalk with labor force data, and calculate regional totals
lf_county <- merge(lf_county, regions_cw, by = ("county"), all = T) 

regions_lf_data <- lf_county |>
  select(-(county)) |> #get rid of County column (it breaks the code below)
  group_by(region) |> #group by region
  summarize(across(where(is.numeric), \(x) sum(x, na.rm = T))) |> #sum all numeric columns and ignore NAs
  mutate(county = "REGION") |> #make a county column with all values as "region"
  relocate(county, .before = region) #move the county column to the front

# Vertically merge regionalized data with labor force data, and then merge with CountyIOData
lf_county <- rbind(lf_county, regions_lf_data)

CountyIOData <- merge(CountyIOData, lf_county, by = (c("county", "region")), all = T)

# Calculate percentage of total county/region employment supported by national security activity
CountyIOData <- CountyIOData |>
  mutate(percent_total_emp = total_fte/employment) |>
  select(-(employment)) |>
  relocate(percent_total_emp, .after = total_fte)


## ADD COUNTY/REGION POPULATION COLUMN ##
county_pop <- read.xlsx(file.path(input_path, paste0(f_year, dof_file)), sheet = 1)

county_pop <- county_pop |>
  slice(5:62) |>
  select(1,3) |>
  rename(county = `E-2..California.County.Population.Estimates.and.Components.of.Change`,
         population = X3) |>
  mutate(county = toupper(county),
         population = as.numeric(population))

# Merge regions crosswalk with population data, and calculate regional totals
county_pop <- merge(county_pop, regions_cw, by = ("county"))

regions_pop_data <- county_pop |>
  select(-(county)) |> #get rid of County column (it breaks the code below)
  group_by(region) |> #group by region
  summarize(across(where(is.numeric), \(x) sum(x, na.rm = T))) |> #sum all numeric columns and ignore NAs
  mutate(county = "REGION") |> #make a county column with all values as "region"
  relocate(county, .before = region) #move the county column to the front

# Vertically merge regionalized data with county population data, and then merge with CountyIOData
county_pop <- rbind(county_pop, regions_pop_data)

CountyIOData <- merge(CountyIOData, county_pop, by = (c("county", "region")), all = T)

# Add a column that converts county names to title case, and reorder columns
CountyIOData <- CountyIOData |>
  mutate(county_title = str_to_title(county)) |>
  select(county, county_title, region, population, everything())


## Add data per 100,000 residents and remove unneeded variables ##
CountyIOData <- CountyIOData |>
  mutate(input_spending_per_100k = ((input_spending/population) * 100e3), 
         input_emp_per_100k = ((input_emp/population) * 100e3),
         econ_output_per_100k = ((total_output/population) * 100e3),
         fte_per_100k = ((total_fte/population) * 100e3)) |>
  relocate(input_spending_per_100k, .after = input_spending) |>
  relocate(input_emp_per_100k, .after = input_emp) |>
  relocate(econ_output_per_100k, .after = total_output) |>
  relocate(fte_per_100k, .after = total_fte)


## SHEET 2: Industries' Output ##

# Import industry output spreadsheet and crosswalk, format as needed, and merge together. Aggregate the data by county and industry rollup
industry_output <- read_xlsx(file.path(temp_path, paste0(year, out_c_file)))
industry_output <- industry_output |>
  separate(impact, c("industry_display", "description"), sep = "( - )", extra = "merge", fill = "right")

industry_cw <- read.csv(file.path(input_path, ind_imp_file))
industry_cw <- industry_cw |>
  select(industry_display, rollup)

industry_output <- merge(industry_cw, industry_output, by = ("industry_display"))
industry_output <- industry_output |> 
  select(-(c(industry_display, description))) |>
  group_by(county, rollup) |>
  summarize(across(where(is.numeric), \(x) sum(x, na.rm = T))) |>
  mutate(county = toupper(county))

# Merge regions crosswalk with industry output data
industry_output <- merge(industry_output, regions_cw, by = ("county"), all = T)
industry_output <- industry_output |>
  relocate(region, .after = county)

# Create a separate dataframe with industry output data aggregated by region
ind_out_Regionsag <- industry_output |>
  select(-(county)) |> #get rid of County column (it breaks the code below)
  group_by(region, rollup) |> #group by region
  summarize(across(where(is.numeric), \(x) sum(x, na.rm = T))) |> #sum all numeric columns and ignore NAs
  mutate(county = "REGION") |> #make a county column with all values as "region"
  relocate(county, .before = region) #move the county column to the front

# Vertically merge regionalized industry output data with industry_output, and remove unneeded variables
industry_output <- rbind(industry_output, ind_out_Regionsag)
rm(ind_out_Regionsag)


## SHEET 3: Industries' Employment ##

<<<<<<< HEAD
# Import industry employment spreadsheet, and run same process as done above for industry output
industry_employment <- read_xlsx(file.path(temp_path, paste0(year, emp_c_file)))
industry_employment <- industry_employment |>
  separate(impact, c("industry_display","description"), sep = "( - )", extra = "merge", fill = "right")

industry_employment <- merge(industry_cw, industry_employment, by = ("industry_display"))

industry_employment  <- industry_employment |>
  select(-(c(industry_display, description))) |>
  group_by(county, rollup) |>
  summarize(across(where(is.numeric), \(x) sum(x, na.rm = T))) |>
  mutate(county = toupper(county))

# Merge regions crosswalk with industry employment data
industry_employment  <- merge(industry_employment, regions_cw, by = ("county"), all = T)
industry_employment <- industry_employment |>
  relocate(region, .after = county)

# Create a separate dataframe with industry employment data aggregated by region
ind_emp_Regionsag <- industry_employment |>
  select(-(county)) |> #get rid of County column (it breaks the code below)
  group_by(region, rollup) |> #group by region
  summarize(across(where(is.numeric), \(x) sum(x, na.rm = T))) |> #sum all numeric columns and ignore NAs
  mutate(county = "REGION") |> #make a county column with all values as "region"
  relocate(county, .before = region) #move the county column to the front

# Vertically merge regionalized industry employment data with industry_employment, and remove unneeded variables
industry_employment <- rbind(industry_employment, ind_emp_Regionsag)
rm(regions_cw, industry_cw, ind_emp_Regionsag)


## FINAL STEPS: create list with needed dataframes, and write list into file. All done! ##
multisheetlist <- list(InputOutput = CountyIOData, IndustryOutput = industry_output, IndustryEmployment = industry_employment)
write.xlsx(multisheetlist, file.path(output_path, paste0(year, "_county", final_file)))