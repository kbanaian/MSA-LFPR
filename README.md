# MSA-LFPR
Recreating Jason Furman's Econvitals' labor force participation analysis but with local data. Defaults to St. Cloud MSA (Benton and Stearns counties.)

The page lives in `docs/` and is served by GitHub Pages. A scheduled GitHub Action pulls new data, reruns the decomposition and commits the updated files. National original: <https://econvitals.org/labor/demographicdetail/>.

## What it shows

1. **Actual vs. age/sex-adjusted LFPR and EPOP.** Each year's change is split over 16 sex × age cells into a *behavior* part (rates within cells) and a *composition* part (population shares), using midpoint (Shapley) weights so the two parts add exactly to the change. The adjusted series accumulates only behavior and is anchored to the latest actual rate.
2. **Aging-only counterfactual.** Each cell's rate is held at a base year (the first ACS year or a business-cycle peak) while the population mix evolves. Bar charts split the change since the base into the aging mix plus each age × sex group's behavior.
3. **Labor market by group.** Levels and changes in UR, LFPR and EPOP by sex, age, race/ethnicity and education, with the sex × age cross-cut. Cells are flagged when the published margin of error is 4 pp or more.
4. **Beyond age and sex (ACS PUMS).** Adds nativity (native-born, East Africa–born, other foreign-born), school enrollment (ages 16–24) and educational attainment (ages 25+: less than high school, high school, some college/associate, bachelor's+) to the cells, then splits the change between 5-year windows into age/sex, nativity, enrollment and education mix plus within-cell behavior. Because the split depends on the order the dimensions are added in, the page also reports the education term with education added right after age/sex. A second, coarser breakdown (sex × age × enrollment × education, no nativity) shows which groups the within-group behavior change comes from, with prime-age rates by sex and education. Nativity is left out there because it creates cells with only a handful of cases, whose rates swing on sampling noise; switching the main decomposition from a three-way to a two-way nativity split moves its terms by 0.15 pp or less. Standard errors come from the 80 replicate weights (successive difference replication: SE = √(4/80 · Σ(θᵣ − θ)²)) and are shown as 90% MOEs.
5. **The demographic drag ahead.** Holds each sex × age group's participation at its pooled rate for the last three ACS years and applies the Minnesota State Demographic Center's 2024 county projections (Benton + Stearns, `data/raw/sdc_projections.csv`) to get the aging-only path, anchored to the latest actual rate. The projections are used only for the *change* in the age/sex mix from the base year. Age-group contributions are measured relative to the average rate, so a growing low-participation group shows up as a drag.
6. **A monthly read** from BLS LAUS (NSA) divided by ACS population 16+, for timeliness between ACS releases.

## How the national page maps onto one MSA

| National page | Here | Cost |
|---|---|---|
| CPS monthly rates | ACS 1-year B23001 (annual), plus LAUS monthly | Monthly frequency; LAUS level differs from ACS |
| CPS microdata cells | B23001 collapsed to 8 ages × 2 sexes | The 2020 step spans two years (no standard 2020 release) |
| Peaks 2000–01, 2007, 2019–20 | 2007 and 2019 (ACS 1-year starts 2005; 2005 excluded group quarters, so the series starts in 2006) | The 2000–01 peak |
| Race/ethnicity from CPS | ACS 5-year S2301 (the 1-year file suppresses St. Cloud's smaller groups) | Timeliness, overlapping windows |
| Education, 25+ | ACS 1-year S2301, 25–64 | Comparability |
| Arbitrary cross-cuts (IPUMS) | Sex × age only | Race/education cross-cuts need ACS PUMS on PUMAs approximating the MSA |

## Layout

```
R/config.R        geography, peaks, age groups, S2301 rows  <- edit this to change MSA
R/acs.R           api.census.gov pulls; B23001 label parser; S2301 row matcher
R/laus.R          BLS API pull (LAUS employment and labor force)
R/decompose.R     shift-share, counterfactual, monthly rates
R/pums.R          PUMS download/extract, nativity and enrollment cells, replicate-weight SEs
R/projections.R   aging-only path from the State Demographic Center county projections
R/build_site.R    assembles docs/data/site.json
run.R             fetch what's new -> cache in data/raw -> rebuild site.json
tests/run_tests.R offline checks (parser and decomposition identities)
tests/test_pums.R offline checks of the PUMS module on synthetic microdata
data/raw/*.csv    cached inputs (committed, so the page rebuilds without a key)
data/pums/*.csv.gz  area extracts of each 5-year PUMS person file (downloaded once)
docs/index.html   the page; reads docs/data/site.json
.github/workflows/update.yml   scheduled update
```

## Setup

1. **Secrets** (Settings → Secrets and variables → Actions → New repository secret):
   - `CENSUS_API_KEY` (required for ACS pulls). Free from <https://api.census.gov/data/key_signup.html>.
   - `BLS_API_KEY` (optional; raises the BLS limit from 25 to 500 queries/day). Free from <https://data.bls.gov/registrationEngine/>.
2. **Pages** (Settings → Pages): Source "Deploy from a branch", branch `main`, folder `/docs`.
3. **Run it once by hand:** Actions → "Update data and page" → Run workflow. The first keyed run adds the 2006–2009 ACS years (and with them the 2007 peak) to the cache.

## Running locally

Put keys in `~/.Renviron` (never in the repo):

```
CENSUS_API_KEY=your_key
BLS_API_KEY=your_key
```

Then, from the project root in RStudio:

```r
install.packages(c("httr2", "jsonlite", "data.table", "R.utils"))
source("run.R")                  # or: Rscript run.R --offline  (no downloads)
source("tests/run_tests.R")
```

To preview the page, serve `docs/` over http (opening the file directly blocks the data fetch). For example, `servr::httd("docs")` in R, or `python -m http.server -d docs` in a terminal.

## Changing the metro

Edit the geography block in `R/config.R` (CBSA code, state FIPS, names), delete `data/raw/*.csv`, and run `run.R` with a key. The page picks up names, years and peaks from `site.json`.

## PUMS windows and geography

The PUMA boundaries change with each decade, so each 5-year file covers a slightly different area:

| Window | PUMAs | Area |
|---|---|---|
| 2006–10 | 2000 PUMA 00800 | Benton + Stearns (exactly the MSA) |
| 2015–19 | 2010 PUMA 00900 | Stearns County only (2010 PUMA 01000 lumped Benton with all of Sherburne) |
| 2020–24 | 2020 PUMAs 00901, 01001 | Benton + Stearns + northwest Sherburne |

The 2006–10 vs. 2020–24 comparison is the cleanest. The extracts are pulled from the Census Bureau's PUMS CSV files (www2.census.gov, no key needed) by the Action and saved under `data/pums/`. Edit `PUMS_WINDOWS` in `R/config.R` to add windows. A 5-year file whose records carry two PUMA vintages (for example, 2012–16) would need the vintage-specific codes handled per record.

Things the PUMS step does differently from the B23001 series:
- It excludes the institutionalized population (`PUMS_EXCLUDE_INSTITUTIONAL`), which matches BLS's universe and removes the St. Cloud prison from the male rates.
- "East Africa–born" uses the birthplace codes for Ethiopia, Eritrea, Kenya, Somalia and Sudan, which are the same in the 2010 and 2024 dictionaries. Children born in Minnesota to East African parents count as native-born.
- Cells for small groups at older ages are tiny. They carry little weight in the decomposition, but the replicate-weight SEs reflect them.

## Refreshing the projections

The State Demographic Center updates its county projections every few years. To refresh them, download the workbook from mn.gov/demography ("Our Projections"), take the Benton and Stearns rows of the "county age sex" sheet, and save them as `data/raw/sdc_projections.csv` in the same layout: County, EDR, Sex, Age, then one column per year.

## Caveats

- One-year ACS estimates for a metro of about 200,000 people move by 1–2 points a year from sampling alone (MOE on LFPR is about ±1.5 pp), so year-to-year wiggles in the adjusted series are mostly noise. The cumulative 10-plus-year comparison is the robust part.
- The B23001 denominator is the civilian population 16+, including the institutionalized population. BLS rates use the civilian *noninstitutional* population.
- The LAUS monthly denominator is ACS population interpolated between July points and extrapolated past the last ACS year. Census PEP county estimates by age would be a better denominator (planned).
