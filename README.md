# gcamabatement

[![R-CMD-check](https://github.com/puneetkmbj/gcamabatement/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/puneetkmbj/gcamabatement/actions/workflows/R-CMD-check.yaml)
[![License: MIT](https://img.shields.io/badge/License-MIT-blue.svg)](LICENSE.md)

Turns a GCAM project file (`.dat`, written by `rgcam`) into charts of greenhouse
gas abatement between two scenarios. Three chart types are available:

- **Waterfall**, for one target year. It starts from the reference's emissions in
  a base year, adds the reference's growth to the target year, removes each
  sector's abatement, and ends at the comparison scenario's emissions.
- **Wedge**, for the full time series. It shows the reference and scenario
  emissions as lines, with the wedges that explain the gap hanging down from the
  reference line to the scenario line in every year. Increases in emissions are
  drawn above the reference line.
- **Cumulative waterfall**, for a period such as 2025–2050. It adds up each
  wedge, and the reference and scenario emissions, over every year of the period.

All charts use the same wedges, so their numbers agree.

Only GCAM query outputs are used. No other model or input is needed.

## Install

```r
# install.packages("devtools")
devtools::install_github("JGCRI/rgcam")   # if rgcam is not installed yet
devtools::install_github("puneetkmbj/gcamabatement")
library(gcamabatement)
```

From a local copy, use `devtools::install("path/to/gcamabatement")`.

## Try it with example data

`example_project()` builds a small project with invented numbers, for a fictional
"Example Region" with three scenarios: "Reference", "Moderate Policy" and "Deep
Mitigation". **The numbers are illustrative only**: they represent no real country,
model run or study.

```r
library(gcamabatement)

wedges <- compute_wedges(example_project(), "Reference", "Deep Mitigation")
plot_waterfall(wedges, year = 2050)
plot_wedges(wedges)
plot_waterfall(cumulative_wedges(wedges, 2025, 2050))
```

![Illustrative waterfall chart](examples/example_waterfall_2050.png)

![Illustrative wedge chart](examples/example_wedges.png)

![Illustrative cumulative waterfall](examples/example_cumulative_2025_2050.png)

## Use

```r
library(gcamabatement)

# One call: a waterfall for one year, or wedges for the full time series
abatement_chart("my_project.dat", reference = "Baseline", scenario = "NetZero",
                type = "waterfall", year = 2050, file = "waterfall.png")
abatement_chart("my_project.dat", reference = "Baseline", scenario = "NetZero",
                type = "wedge", file = "wedges.png")
abatement_chart("my_project.dat", reference = "Baseline", scenario = "NetZero",
                type = "cumulative", period = c(2025, 2050), file = "cumulative.png")

# Step by step
project <- read_gcam_project("my_project.dat")
list_scenarios(project)
list_regions(project)

wedges <- compute_wedges(project, "Baseline", "NetZero", region = "Region A")
wedges                # gap check and any notes
wedge_table(wedges)   # MtCO2e by wedge and year
plot_waterfall(wedges, year = 2050, base_year = 2015)
plot_wedges(wedges, base_year = 2015)

cumulative <- cumulative_wedges(wedges, from = 2025, to = 2050)
plot_waterfall(cumulative)   # cumulative MtCO2e over 2025-2050
wedge_table(cumulative)

# Point-and-click app: upload a .dat, then choose the chart, scenarios, region and years
run_app()
```

## Colours, titles and export

Both plot functions, and `abatement_chart()`, take the same appearance options:

```r
plot_waterfall(wedges, year = 2050,
               colours = "colour-blind",            # or a palette from chart_palettes()
               labels = c("Renewables & Turbine Efficiency" = "Renewables",
                          "CDR" = "Carbon removal"), # rename wedges or sectors
               title = "Abatement in 2050",
               subtitle = FALSE,                    # leave the subtitle out
               text_size = 1.2)                     # larger text, for slides

# Change some sector colours and keep the rest
plot_wedges(wedges, colours = c(Power = "#E69F00", Transport = "#CC79A7"))

# Reuse the same colours across charts and reports
save_palette(c(Power = "#E69F00"), "my_colours.csv")
plot_wedges(wedges, colours = read_palette("my_colours.csv"))

# Save as PNG, PDF or SVG, chosen by the extension
save_chart(plot_wedges(wedges), "wedges.pdf", width = 12, height = 7)
```

Palettes: `default`, `colour-blind` (Okabe-Ito colours), `greyscale` and `muted`.
Wedges within a sector are drawn as shades of the sector's colour. Saving SVG needs
the `svglite` package.

The app has the same options under **Colours** (palettes, a colour picker for each
sector, and saving or loading colours), **Titles and labels** (title, subtitle, text
size, which wedges are labelled, and renaming) and **Export** (PNG, PDF or SVG, size
and resolution). The chart on screen is drawn at the export size, so it looks the
same as the downloaded file.

## How the wedges are calculated

The full method, with a worked example and limitations, is in [METHODOLOGY.md](METHODOLOGY.md).

Positive numbers are reductions relative to the reference. Every sector ends with
a remainder wedge, so a sector's wedges add up to its full change in emissions,
and all wedges add up to the difference between the two scenarios.

| Sector | Wedge | Method |
|---|---|---|
| Power | Nuclear, Power CCS | Change in generation × reference grid emissions factor (fossil CCS only) |
| Power | Renewables & Turbine Efficiency | **Remainder** of the power reduction |
| Buildings | Cooling Technical EE | Change in cooling electricity per m² × reference floorspace × grid factor |
| Buildings | Energy Conservation | Other electricity saved × grid factor |
| Buildings | Electrification | Change in direct building CO2 |
| Industry | Desalination | Change in `desalinated water` CO2 |
| Industry | Industry CCS | Change in sequestered CO2, fossil and process CCS technologies only |
| Industry | Electrification, Hydrogen | Added energy × reference fossil emissions factor |
| Industry | Industrial Activity Optimization | Relative change in sector output × reference sector CO2 |
| Industry | Energy Conservation | **Remainder** of the industry reduction |
| Transport | Electric Vehicles, Fuel Cell Vehicles | Change in road service × reference liquid-fuel intensity |
| Transport | ICE Hybrid Vehicles | Change in hybrid service × (conventional − hybrid intensity) |
| Transport | Public Transport | Private travel replaced × its intensity, less the emissions of the added bus and rail service |
| Transport | Avoided Travel | All other changes in travel: private travel that fell without being replaced, less any growth |
| Transport | Fuel Efficiency Standards (ICE) | **Remainder** of the domestic transport reduction |
| Transport | International | Change in international aviation and shipping CO2 |
| Other GHGs | CH4, N2O, F-Gases | Change in CO2e by gas family |
| LUC | Land Use Change | Change in LUC CO2, interpolated to model years |
| Resource Production | Resource Production | Change in CO2 from resource production |
| CDR | Direct Air Capture (DAC) | Change in `airCO2`, `CO2 removal` and `process heat dac` CO2, less ocean capture |
| CDR | Direct Ocean Capture | Change in CO2 stored by direct ocean capture |
| CDR | BECCS | Change in biogenic CO2 stored by biomass CCS technologies, in any sector |
| CDR | Biochar | Change in CO2 stored by biochar, net of the biochar sector's own emissions |

Bus and rail growth replaces falling car, 2W and domestic aviation travel, and
freight rail growth replaces falling truck and domestic shipping freight, up to the
amount that fell. Added public transport is not credited as a reduction in its own
right, since it also produces emissions.

BECCS and biochar removals are reported by GCAM as negative emissions of the sectors
that store them (power plants, refineries, hydrogen production). They are moved out of
those sectors and shown in CDR, so they don't hide in the remainder wedges; totals don't
change. Removals by land, such as afforestation, stay in Land Use Change. Use the "no
bio" CO2 by sector query: with a query that includes biomass carbon the totals are
right but the split between sectors is not, and a note says so.

Electricity saved in buildings counts towards Buildings rather than Power. Set
`credit_building_electricity = FALSE` to leave it in Power.

GCAM sectors go to chart sectors by name, and anything unrecognised goes to
Industry (including refining and hydrogen production). `list_sectors(project)`
shows where each GCAM sector goes. To move a sector:

```r
compute_wedges(project, "Baseline", "NetZero",
               sector_overrides = c("desalinated water" = "Power"))
```

Sectors can be moved to Power, Buildings, Industry, Transport or CDR
(`chart_sectors()`); in the app, use **Sector grouping**. Totals don't change, only
which bar the emissions are shown in. A moved sector's change falls into the
remainder wedge of its new sector. Moving a sector into Power also raises the grid
emissions factor, since that factor is Power CO2 divided by generation.

GWPs come from `default_gwp()` (for example CH4 = 28, N2O = 265). Pass an edited
copy through `gwp =` to change them.

## Queries

`required_queries()` lists them all. Three are required: CO2 emissions by sector,
`nonCO2 emissions by region` and `LUC emissions by region`. If any other query is
missing, the chart still draws, the affected detail is folded into its sector,
and a note says what was left out.

The package has been run on GCAM 7 and 8.2 project files. Where query names or
labels differ, it uses whichever the file has.

Which queries and industries a file has depends on how the database was set up and
queried, so nothing assumes a fixed list of sectors. Only the sectors in the file
are used. For example, a database without paper or food processing simply has no
wedge contribution from them.

If a file was queried without `industry primary output by sector`, the Industrial
Activity wedge uses the cement, fertilizer, iron and steel, and aluminum production
queries instead, and a note says so. Adding that query to the file gives the full
wedge.

## Checks

`wedges$checks` compares the sum of the wedges with the difference between the
scenario totals. Notes also flag any year where sector and resource CO2 differs by
more than 1% from GCAM's own `CO2 emissions by region`.

## Tests

```r
devtools::test()
```

The tests use made-up data, including `example_project()`. To also test real project
files, list them in an environment variable before running the tests:

```r
Sys.setenv(GCAMABATEMENT_TEST_FILES = "path/to/a.dat;path/to/b.dat")
devtools::test()
```

Each file's scenarios are then compared with its first scenario.
