# Companies registered in India: exploratory analysis

Exploratory analysis (August 2021) of the Ministry of Corporate Affairs register of companies, covering registrations up to about March 2020. It counts new companies by year, month, weekday, state and principal business activity, with a closer look at Uttar Pradesh.

**Author:** Dr Preet Deep Singh.

## Files
| File | What it is |
|---|---|
| `20210810IndianCosEDA.R` | Loads the register, derives registration dates and runs the counts and SmartEDA charts |
| `CompaniesInIndia.Rproj` | RStudio project file |

## Data
The MCA company master data (`registered_companies.csv`), available from data.gov.in. It is not in the repository. The script sets a OneDrive working directory with `setwd()`; change it to the folder holding the CSV.

## Reproduce
Install `dplyr`, `readr`, `ggplot2`, `stringr` and `SmartEDA`, download the register, update the path and run the script.
