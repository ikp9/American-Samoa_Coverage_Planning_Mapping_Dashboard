# Validation record

## December 17, 2026: Census map shoreline correction

Replaced full TIGER/Line place display geometry with the official 2020 Census
1:500,000 cartographic place layer. The full polygons include 1,159.86 km² of
water in addition to 197.68 km² of land. The replacement follows a generalized
shoreline and retains all 77 village GEOIDs with valid, nonempty geometry.
The Census values CSV has an identical SHA-256 hash before and after preparation.
Published land area, population values, and vaccination data are unchanged.

The VPD suite passed, including a new area check to catch reintroduction of
offshore polygons, all age/island/vaccine combinations, map downloads, and
isolated Shiny startup. Browser inspection verified the territory and Tutuila
maps, with Census shading confined to the islands and the exported assessment
date still shown. Maritime outlines in the optional street tiles are separate
from Census shading.

## December 17, 2026: village coverage geography correction

The November ALLVAX residence file (`RR_ALL_0-7_ALLVAX_112526.xlsx`) was omitted
by the previous filename matcher, which only accepted `_ALLVAX.xlsx` at the end.
All 2,327 children with known villages were consequently routine-reminder
children. This made village coverage selectively low even though territory
coverage and individual vaccine flags were correct.

The importer now accepts role labels before or after the date. The synthetic
end-to-end test exercises both naming formats, verifies ALLVAX-only children
gain residence without gaining routine membership, and compares vaccination
flags across the two runs.

The real-data rebuild retained the exported November 25, 2026 assessment date.
Before/after comparison by source patient ID verified unchanged cohort, age,
vaccine counts, UTD flags, required doses, invalid-dose counts, due flags,
routine membership, and individual risk scores for all 5,793 children.
Known-village records increased from 2,327 to 5,739; mapped records increased
from 2,350 to 5,742. There are 51 remaining unmapped records. Routine reminder
membership remains 2,360. Territory DTaP/MMR coverage remains 67.7%/79.3%.

For example, Tafuna's 2–83 month denominator increased from 383 to 929 children.
DTaP coverage changed from 24.5% to 68.2%, and MMR from 45.4% to 77.9%, because
children previously lacking village assignments now enter the correct village.
Generated tables, dashboard CSVs, private/full and deidentified workbooks, and
priority summaries were refreshed together. Previous outputs are retained in
the ignored `data/Analytic Code Output/before_ALLVAX_geography_fix_20261217/`.

## Original synthetic validation

Validated September 30, 2026, using R 4.3.3 and synthetic patient records.

- 60 focused checks passed for age boundaries, valid dose intervals, grace
  periods, Hib/PCV catch-up, rotavirus formulation/maximum ages, CVX exclusions,
  geography precedence, clinic fallback, and combination-product selection.
- The three-report synthetic workflow completed. Cohort, county, and community
  counts reconciled without duplicating children. The eight requested table
  layouts passed column checks, including seven columns within each vaccine
  section of Dose Coverage.
- Patient/dashboard export checks passed for identifier allowlists, excluded
  vaccine indicators, unknown CVX codes, duplicate administrations, and future
  administration dates.
- Shiny server checks serialized 13 map, plot, and table outputs. Island,
  district, county, and village filter changes produced the expected child
  counts. These were server checks; an interactive browser session was not
  available for visual dashboard inspection.
- The formatted synthetic workbook was rendered to PDF for layout inspection.
  Source R files passed parsing. The Quarto report uses the tested R pipeline;
  a complete Quarto HTML render was not run in this environment.
- The processing update preserves completed ages for 26,000 date pairs,
  including month-end, leap-day, and negative intervals. All assessment fields
  and attributes matched the previous version on a 200-child Date-based fixture.
  Assessment time was 25.176 seconds before and 3.634 seconds after (about 7x
  faster on this machine; actual report runtimes depend on size and hardware).
- Cached geography matched the previous implementation for 1,000 mixed rows.
  CVX classification caching left all histories/audits unchanged. An additional
  cohort test confirms that children outside ages 2-83 months are excluded from
  assessment while their administrations remain in the full-report product audit.
- The progress log records child counts and a final COMPLETE marker. Console
  progress was also checked through knitr with hidden messages.
- The included GIS and CVX workbooks are unchanged copies of the supplied files.

The American Samoa Patient Roster, Patient Details with Services, and
Reminder/Recall reports were not provided. Actual coverage estimates,
combination-vaccine frequencies, and local clinic aliases therefore remain to
be reviewed on the first real-data run. Synthetic records and their generated
outputs are not included in this delivery.
