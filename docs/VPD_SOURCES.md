# VPD Preparedness: American Samoa sources

Sources checked December 17, 2026. The page follows the CNMI DTaP/MMR coverage
and routine reminder/recall design, using the existing 2–83 month IIS extract.
The shared page header and exported map use the extract's `analysis_date`.
Historical VPD case data have not been supplied. No case counts, incidence,
case trends, or outbreak-risk scores are inferred from vaccination coverage.

## Included Census indicators

[2020 Census of American Samoa](https://www.census.gov/data/tables/2020/dec/2020-american-samoa.html)
provides village-level demographic, social, economic, and housing tables.
The page uses the **American Samoa Island Areas DHC**, not the mainland DHC or ACS.

| Indicator | Table and calculation | Planning use and limitation |
|---|---|---|
| Total population | P1, `P0010001` | Community size in 2020; not an IIS coverage denominator. |
| Population per land km² | P1 / Census `AREALAND` in km² | Residential concentration; not a measured contact rate. |
| Children under 5 in households, count and percent | PCT2: `PCT0020003 + PCT0020027`; divide by `PCT0020001` for percent | Young-child population context; excludes group quarters and differs from ages 2–83 months. |
| Households with 5+ people (%) | HBG1: cells 6+7+8 / cell 1 | Household size; not itself a crowding measure. |
| Households with >1 person per room (%) | HBG7: cells 5+6+7+11+12+13 / cell 1 | Household crowding context; not a transmission estimate. |
| Households without a vehicle (%) | HBG26: cells 3+10 / cell 1 | Potential transport barrier; not travel time or distance to services. |
| Household population below poverty level (%) | PBG73: cell 2 / cell 1 | Poverty status refers to **2019 income** and people in households for whom poverty status is determined. |
| Households without internet access (%) | HBG42: cell 13 / cell 1 | Planning for outreach beyond online channels; does not measure phone access. |

Raw numerators and table-specific denominators are retained in
`data/vpd/census_villages_2020.csv`. The exported variable dictionary records
the published labels and exact source segment/column. Percentages use 0–100;
missing/suppressed values and zero denominators remain unavailable.

The [Census guidance](https://www2.census.gov/programs-surveys/decennial/2020/technical-documentation/island-areas-tech-docs/dhc/2020-iac-dhc-guidance.pdf)
explains why American Samoa social/economic tables exclude group quarters.
Do not interpret their denominators as the total resident population.

## Geography and completeness

The map uses [2020 Census cartographic place boundaries, 1:500,000](https://www2.census.gov/geo/tiger/GENZ2020/shp/cb_2020_60_place_500k.zip),
which clip the 77 villages to a generalized shoreline. The full
[2020 TIGER/Line places](https://www2.census.gov/geo/tiger/TIGER2020/PLACE/tl_2020_60_place.zip)
include about 1,160 km² of coastal water alongside 198 km² of land; drawing
those offshore areas obscured the islands. Cartographic geometry is used only
for display: every village GEOID, published value, and Census land-area
denominator is retained. The generalized layer is not for precise shoreline
measurement. Detailed DHC rows are available for 63 villages; the other
14 are displayed with unavailable values. The available village population
rows sum to 47,300; this is **not** the territory total of 49,710. The separately
cached district/territory totals verify that distinction.

The Census geographic header supplies district/county relationships. Villages
crossing those boundaries are retained once with combined labels. Island labels
support map navigation: Manu'a counties identify Ofu, Olosega and Ta'u;
Aunu'u is separate from Tutuila; Swains is retained. The territory map initially
frames Tutuila and Manu'a; the island selector provides access to Swains.

IIS markers remain independent of Census polygons. Existing combined localities
are not split or duplicated, and no spatial join reassigns a child's residence.
Popups distinguish village/combined reference points from county centroids.
Unresolved residence and invalid/missing coordinates remain in the IIS totals.
The unmapped card uses eligible children in coverage mode and vaccine-specific
reminder children in reminder mode.

The December 17, 2026 import correction recognizes Routine/ALLVAX labels both
before and after the filename date. Previously, the November ALLVAX residence
file was skipped, leaving village denominators concentrated among routine
reminder children and producing artificially low village coverage. Residence
now incorporates ALLVAX independently of routine reminder membership. The
source-file regression test exercises both filename formats.

## PopGIS and SPC search

Searches for American Samoa PopGIS, SPC's
[PopGIS directory](https://sdd.spc.int/mapping-popgis), and Pacific Data Hub did
not verify an American Samoa-specific PopGIS application. The directory could
not be retrieved during this search. Samoa and American Samoa are separate
jurisdictions; a Samoa PopGIS layer must not be substituted.

An available related product is the
[SPC American Samoa Population Grid 2020](https://pacificdata.org/data/dataset/asm_population_grid_2020).
It is included as an optional, initially disabled overlay. Its README describes
Facebook settlement footprints, **2011** enumeration-area counts, 0.23% annual
growth to 2020, and nominal 100 m cells. Preserve that source description; the
2011 reference is not independently reconciled to the U.S. 2010 Census.
This modeled surface is not a 2020 Census enumeration, a PopGIS census table,
or a current population estimate. It must not supply vaccination denominators.
Positive cell values are rendered as modeled people per cell; zero/no-data
cells are transparent. Source attribution: SPC Statistics for Development,
Creative Commons Attribution as stated on the retrieved dataset page.

## Reproduction and validation

From the project root:

```powershell
./scripts/fetch_vpd_sources.ps1
Rscript scripts/prepare_vpd_sources.R
Rscript tests/test_vpd_preparedness.R
```

The fetch script caches original files under ignored `data/vpd/raw/` and
records source URLs, retrieval timestamps, and SHA-256 hashes. Preparation
checks segment widths, occupied-household totals across four independent
tables, valid percentage ranges, territory totals, unique GEOIDs, and polygon
validity. The American Samoa table matrix has different segment assignments
from CNMI and is read independently.

Prepared public layers are stored locally so the app does not fetch them at
startup. Only optional street tiles need internet. The CSV download contains
aggregate vaccination counts, age selection, and analysis date. The map ZIP
contains a dated HTML map, its local dependencies, aggregate counts, Census
context, and source/limitation notes. No patient identifiers are exported.

Possible later additions include language/English proficiency, disability,
education, and residential mobility, after reviewing their specific table
universes and geographic availability. The 2024 detailed cross-tabulations
are district/island products and should not be presented as village values.
