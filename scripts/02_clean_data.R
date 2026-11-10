### Tables used ###
spec <- fb_tbl("species")
mat <- fb_tbl("maturity")
fec <- fb_tbl("fecundity")


## filter data sets to only include the columns we want, keep species code as the
## common identifier
spec_filtered <- spec |> 
  select(SpecCode, Species, Vulnerability, AnaCat, Length)
spec_filtered

mat_filtered <- mat |>
  select(SpecCode = Speccode, AgeMatMin)
mat_filtered

fec_filtered <- fec |> 
  select(SpecCode, FecundityMax)
fec_filtered


### filter species dataset to only include species that are "anadromous"
ana_spec_filtered <- spec |> 
  select(SpecCode, Species, Vulnerability, AnaCat, Length, LongevityWild) |> 
  filter(AnaCat == "anadromous")
ana_spec_filtered

### Join the 3 datasets together ###

combined_data <- ana_spec_filtered |> 
  left_join(mat_filtered, by = "SpecCode") |> 
  left_join(fec_filtered, by = "SpecCode")
combined_data

### get rid of rows with NA values
comb_data_clean <- na.omit(combined_data)
comb_data_clean

## filter to only include 1 of each species, no duplicates
comb_data_clean |>
  count(Species, sort = TRUE) |>
  filter(n > 1)

comb_data_filter_spec <- comb_data_clean |>
  distinct(Species, .keep_all = TRUE)
comb_data_filter_spec