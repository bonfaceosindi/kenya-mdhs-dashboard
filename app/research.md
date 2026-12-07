### What this dashboard can and cannot support

The numbers here are **published estimates**: one value per county (or per group) from the report tables
and the DHS Program API. They are well suited to describing, mapping and ranking counties, and to
county-level (ecological) analysis with 47 data points. They cannot support conclusions about
individual women, children or households. A strong correlation between two county indicators can
disappear, or reverse, inside the counties. Use the relationship plot above to **find questions**, then
answer them with the microdata.

### Getting the microdata

- Register free with the [DHS Program](https://dhsprogram.com/data/new-user-registration.cfm), describe
  your project, and request the Kenya datasets. The 2014 and 2022 Kenya DHS are available; check the
  site for the release date of the 2025–26 Mini DHS files.
- The recode files you will use most: women (IR), births (BR), children under 5 (KR), households (HR),
  household members (PR) and men (MR).
- The R package [`rdhs`](https://docs.ropensci.org/rdhs/) downloads datasets and queries the API from code.

### Analysing survey data correctly

- **Use the design.** DHS samples are clustered and stratified. Weight with `v005 / 1e6`, cluster on
  `v021`, and set strata from the survey's sample-strata variable (see the recode manual). In R:
  `survey::svydesign(ids = ~v021, strata = ~v022, weights = ~wt, data = ir, nest = TRUE)`; in Stata:
  `svyset v021 [pw = wt], strata(v022)`. Ignoring the design gives standard errors that are too small.
- **Respect small samples.** County estimates rest on a few hundred women. The report brackets values
  based on 25–49 cases and suppresses those under 25; this dashboard keeps both flags. Appendix B gives
  standard errors for 48 key indicators, which you can use for inverse-variance weighting or as the
  input to a small-area model.
- **Pooling surveys.** County estimates start with the 2014 DHS. Earlier surveys report the eight
  former provinces. When pooling surveys, rescale the weights within each survey and include a survey
  term in your models.
- **The 2025–26 survey is a Mini DHS.** Its questionnaire is shorter: it did not measure child height
  and weight or vaccination, so stunting and vaccination series end in 2022. It adds new topics,
  including SHA registration, HPV vaccination and technology-facilitated gender-based violence.
- **Maps and spatial models.** Cluster GPS points are available on request. They are displaced for
  confidentiality (up to 2 km in urban areas, up to 5 km in rural areas and up to 10 km for 1% of rural
  clusters). Keep this in mind when linking to facility or climate data.

### More topics worth a look

- **HPV vaccination** (Tables 9.21–9.22): 59.1% of girls age 15–19 have had at least one dose. Does
  coverage differ between school-based and facility-based delivery, and by county?
- **Birth registration** (Table 2.9C): 77.4% nationally, from 44.2% in Mandera to 95.8% in Embu. What
  links registration to facility birth and to distance from civil registration offices?
- **Clean cooking fuels and health** (Table 2.4C): which counties are moving off solid fuels, and is
  clean fuel use associated with child respiratory symptoms in the microdata?
- **Drinking water** (Table 13.2C): basic service ranges from 26.1% in Narok to 97.3% in Nairobi City,
  with some of the widest confidence intervals in the survey.
- **Unmet need for family planning** (Table 7.14.1C): spacing or limiting? Where demand is satisfied
  least, what are the reasons for non-use?
- **Internet use and health information** (Table 3.5C): 60.6% of women used the internet in the past
  year. Who is still offline, and what does that mean for digital health services?

### Citing

Cite the data source: KNBS and ICF. 2026. *2025–26 Kenya Mini Demographic and Health Survey.* Nairobi,
Kenya, and Rockville, Maryland, USA. If this dashboard helped, please also cite it by name and link.
Check every number you use against the report table and page shown next to it.
