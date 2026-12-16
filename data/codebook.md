# Codebook

Unit of observation: state-year. 50 U.S. states (Washington, D.C. excluded), 2010 to 2024, 750 rows, no missing values.

| # | Variable | Description | Type / unit | Source |
|---|---|---|---|---|
| 1 | State | Name of the state | Text | Identifier |
| 2 | State Abbreviation | Two-letter postal code | Text | Identifier |
| 3 | Year | Calendar year; also used for year fixed effects | Integer, 2010 to 2024 | Identifier |
| 4 | Recreational Marijuana Legalization (1 = in effect by July 1) | **Treatment.** 1 if adult possession was legally in effect by July 1 of the year, and in every later year | Binary (0/1) | Effective dates from Wikipedia (2026) |
| 5 | Traffic Fatalities | Deaths in motor vehicle crashes; used to compute the outcome | Count (deaths) | NHTSA State Traffic Data (FARS), 2010 to 2023; IIHS, 2024 |
| 6 | Vehicle Miles Traveled (millions) | Total miles driven in the state; used to compute the outcome | Millions of miles | FHWA, via the same reports |
| 7 | Traffic Fatality Rate (per billion VMT) | **Outcome.** Fatalities / VMT (millions) x 1,000. Recomputed in the code to avoid rounding | Deaths per billion VMT | Calculated |
| 8 | State Legislature Control | Party with majorities in both chambers | Dem / Rep / Divided | NCSL yearly tables |
| 9 | Governor Party | Party of the governor | Dem / Rep / Ind | NCSL yearly tables |
| 10 | State Political Environment (Dem / Rep / Divided) | **Confounder.** Party control of state government (legislature and governor) | Dem / Rep / Divided | NCSL; Nebraska coded by senators' party affiliation |
| 11 | Baseline Marijuana Use Prevalence, age 12+ (%, 2010-2011) | **Confounder.** Past-month marijuana use before any state legalized; same value every year | Percent | SAMHSA, 2010 to 2011 NSDUH, Table 3 |
| 12 | Baseline Marijuana Use, age 18-25 (%, 2010-2011) | Age-group version, robustness only | Percent | SAMHSA, 2010 to 2011 NSDUH, Table 3 |
| 13 | Baseline Marijuana Use, age 26+ (%, 2010-2011) | Age-group version, robustness only | Percent | SAMHSA, 2010 to 2011 NSDUH, Table 3 |
| 14 | Fatality Data Source | Report number used for each row | Text | Recorded during collection |
| 15 | Nebraska Affiliation-Coded (1 = yes) | Flags Nebraska rows, whose nonpartisan legislature was coded by affiliation | Binary (0/1) | Set during collection |
| 16 | State Unemployment Rate (%) | **Confounder.** Annual average unemployment rate, proxy for state economic conditions | Percent | BLS, Regional and State Unemployment releases |
| 17 | First Treated Year (0 = never treated) | **DiD cohort.** First year the treatment equals 1; 0 for the 26 never-treated states | Year | Calculated from column 4 |
| 18 | Ever Legalized (1 = yes) | 1 in every year for the 24 states that legalized by 2024 | Binary (0/1) | Calculated from column 4 |
| 19 | Years Since Legalization (blank = never treated) | **Event time.** Year minus First Treated Year | Integer (negative = before) | Calculated |

## Adoption cohorts

| First treated year | States |
|---|---|
| 2013 | Colorado, Washington |
| 2015 | Alaska, Oregon |
| 2017 | California, Maine, Massachusetts, Nevada |
| 2018 | Vermont |
| 2019 | Michigan |
| 2020 | Illinois |
| 2021 | Arizona, Connecticut, Montana, New Jersey, New Mexico, New York, Virginia |
| 2022 | Rhode Island |
| 2023 | Delaware, Maryland, Missouri |
| 2024 | Minnesota, Ohio |
| Never treated (0) | The other 26 states |
