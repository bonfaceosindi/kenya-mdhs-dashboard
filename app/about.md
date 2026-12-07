## About this dashboard

### Why we built it

The 2025–26 Kenya Mini Demographic and Health Survey (KMDHS) is Kenya's most recent
nationally representative source on fertility, family planning, maternal and newborn
health, child health, malaria, water and sanitation, health insurance under the Social
Health Authority (SHA), and technology-facilitated gender-based violence. It gives
estimates for all 47 counties.

The final report is thorough, but it runs to more than 600 pages. A county health
officer, a journalist or a student who needs one number, or wants to see how their
county compares, has to search through hundreds of tables. This dashboard turns
those tables into an interactive tool. You can:

- see the national picture at a glance,
- map any county-level indicator and rank all 47 counties,
- see the gaps between rich and poor, more and less educated, and urban and rural households,
  and how they have changed since 1989,
- follow 31 indicators across every Kenya DHS since 1989, and map how counties changed
  between 2014, 2022 and 2025–26,
- read a one-page profile of a single county against the national figure,
- compare two to four counties side by side on any topic,
- follow the maternal care cascade, see related indicators as small maps, group similar counties,
  check how certain each county's ranking is, and print a topic heatmap or a one-page county summary,
- plot any two county indicators against each other, and find study ideas for theses and research,
- open any extracted table, search it and download it as CSV.

Every number shows the report table and page it came from, so you can check it
against the original.

The dashboard was built as a portfolio project in health data science and the design
of health information systems. Read the story behind it:
[I turned Kenya's 644-page health survey into a dashboard anyone can use](https://www.linkedin.com/pulse/i-turned-kenyas-644-page-health-survey-dashboard-anyone-osindi-vbk9f).

### How it was made

1. **Extraction.** An R script reads the text layer of the report PDF, finds each
   table by its title and parses the rows. Column names come from a hand-checked
   registry, one entry per table.
2. **Validation.** The build stops if any check fails. Each county table must list
   all 47 counties, percentage distributions must add up to 100, and county totals
   must match the national tables. A random sample of values was also checked by
   hand against the PDF.
3. **Trends.** Earlier surveys come from the DHS Program API, which uses the same indicator
   definitions in every survey. As an independent check, the API's 2025–26 values were compared
   with the values extracted from the PDF: all 720 overlapping values (47 counties and Kenya,
   15 indicators) match exactly.
4. **Confidence intervals.** The report's sampling-error tables (Appendix B) give a 95%
   confidence interval for 48 key indicators in every county. Each table variable was matched to
   its indicator from the data, only where the estimates agree for at least 45 of the 47 counties.
5. **Dashboard.** The app is written in R Shiny with bslib, leaflet and plotly. It runs
   in the browser through Shinylive, so it can be hosted for free on GitHub Pages.

County boundaries come from geoBoundaries (gbOpen, KEN ADM1, CC BY 4.0). Trends use
[The DHS Program API](https://api.dhsprogram.com) (ICF).

### Reading the numbers

- **Values in brackets or faded marks** are based on 25–49 unweighted cases. Treat
  them with caution.
- **Suppressed values** (shown as \* in the report) are based on fewer than 25 cases
  and are not shown.
- County estimates rest on small samples, and the differences between neighbouring
  counties are often within sampling error.
- Where the report gives confidence intervals, the county ranking shows them as lines on the
  bars. A county is called clearly above or below Kenya only when its whole interval lies above
  or below the national value.
- A higher rank is not always better. Rank 1 is simply the highest value.
- Trends compare a full DHS (2014, 2022) with a Mini DHS (2025–26). The indicators shown use the
  same definitions in each survey, but small changes, especially for single counties, can be
  within sampling error.
- A few source issues are documented in the extraction registry. For example, the
  Wajir row is missing from Table 3.8C, and the Mombasa row in Table 7.14.2C is blank
  in the PDF.

### Source and licence

KNBS and ICF. 2026. *2025–26 Kenya Mini Demographic and Health Survey.* Nairobi, Kenya,
and Rockville, Maryland, USA: KNBS and ICF. ISBN 978-9914-9428-7-3. The full report is
available from [The DHS Program](https://dhsprogram.com) and the
[Kenya National Bureau of Statistics](https://www.knbs.or.ke).

The report is published under the Creative Commons Attribution-NonCommercial 4.0
licence (CC BY-NC 4.0). This dashboard is a non-commercial derivative and is not an
official product of KNBS, the Ministry of Health or ICF. Values come from the
published tables, not the survey microdata.
