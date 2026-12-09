---
title: 'gcamabatement: attributing greenhouse gas abatement between GCAM scenarios to sectors and measures'
tags:
  - R
  - GCAM
  - integrated assessment model
  - climate change mitigation
  - emissions decomposition
  - energy systems
authors:
  - name: Puneet Kamboj
    orcid: 0000-0003-0754-5188
    affiliation: 1
  - name: Raphael Apeaning
    orcid: 0000-0002-9318-1546
    affiliation: 1
  - name: Mohamad Hejazi
    orcid: 0000-0003-4194-2208
    affiliation: 1
affiliations:
  - name: King Abdullah Petroleum Studies and Research Center (KAPSARC), Riyadh, Saudi Arabia
    index: 1
    ror: 00qd31w11
date: 4 December 2026
bibliography: paper.bib
---

# Summary

Integrated assessment models such as the Global Change Analysis Model (GCAM)
[@Calvin2019] are widely used to explore how countries and regions could reduce
greenhouse gas (GHG) emissions. A typical study compares a mitigation scenario with
a reference scenario, and the first question asked of the results is *where the
difference comes from*: how much is due to cleaner electricity, efficiency in
buildings, industrial carbon capture, electric vehicles, land use, non-CO~2~ gases
or carbon dioxide removal (CDR). GCAM reports emissions, energy use and activity in
detail, but it does not report this attribution.

`gcamabatement` is an R package and Shiny application that answers this question
directly from GCAM output. It reads a GCAM project file written by `rgcam`
[@rgcam], splits the GHG difference between any two scenarios into sector and
measure "wedges" [@Pacala2004], and draws them as a waterfall chart for one year, a
wedge chart over the full time series, or a cumulative waterfall over a period.
By construction, every sector's wedges add up to that sector's change in emissions,
and all wedges add up to the difference between the two scenarios, in every year.

# Statement of need

Abatement waterfalls and wedge charts are a standard way to communicate mitigation
scenarios to policymakers, but for GCAM they are usually assembled by hand in
spreadsheets from exported query results. That process is slow, hard to reproduce,
tied to one model version and one set of scenarios, and prone to double counting or
gaps, so the wedges often do not add up to the modelled difference. It also hides
methodological choices, such as which grid emissions factor is used to credit
electricity savings, inside spreadsheet formulas.

`gcamabatement` replaces this with a documented, tested and reproducible
calculation that works on GCAM project files without any other model or input. It
is aimed at modellers and analysts who run GCAM and need to explain their results,
and at reviewers who need to check how an attribution was made. Its main features
are:

- **Closure by construction.** Each sector has calculated wedges (for example
  Nuclear and Power CCS in Power, valued with the reference grid emissions factor)
  and a remainder wedge, so the sector total always matches GCAM's own change in
  emissions. The package reports the largest closure gap as a check.
- **Consistent accounting across GCAM versions.** It has been run on project files
  from GCAM 7 and GCAM 8.2, recognises alternative query names, uses whichever
  queries a file contains, and adds a note when a missing query means some detail is
  folded into a remainder. It cross-checks sector CO~2~ against GCAM's regional
  total.
- **Carbon dioxide removal.** Direct air capture, direct ocean capture, BECCS and
  biochar are shown as separate CDR wedges. Biogenic carbon stored by BECCS and
  biochar, which GCAM reports as negative emissions of the power plants, refineries
  or hydrogen plants that store it, is moved to CDR so that it does not hide in those
  sectors' remainders, without changing any total.
- **Transparent choices.** Sector mapping, GWP values and the treatment of
  electricity saved in buildings can be changed through function arguments or the
  app, and a full methodology with a worked example is included.
- **Three chart types** sharing the same wedges, with colour palettes (including a
  colour-blind-safe one), renaming, and export to PNG, PDF or SVG.

Index decomposition methods such as the logarithmic mean Divisia index
[@Ang2004] are the established alternative for splitting emissions changes into
drivers. They answer a different question, decomposing a change into activity,
structure and intensity effects, and they need consistent activity indicators for
every sector. `gcamabatement` instead attributes the difference between two
scenarios to the sectors and technologies that policymakers recognise, using only
outputs that GCAM already reports.

# Method in brief

For each year, total GHG emissions are sector CO~2~ (from GCAM's "no bio" query),
resource production CO~2~, land use change CO~2~, and non-CO~2~ gases converted with
100-year GWPs from the IPCC Fifth Assessment Report [@Myhre2013]. The difference
between the reference and the scenario is split into Power, Buildings, Industry,
Transport, Land Use Change, Other GHGs, Resource Production and CDR. Within each
sector, measures are valued with first-order factors from the reference scenario
(for example the change in nuclear generation times the reference grid emissions
factor, or the change in electric vehicle service times the reference liquid-fuel
intensity), and the sector's remainder wedge closes the balance. Cumulative charts
add up linearly interpolated annual values. The full method, a worked example and a
discussion of limitations are in `METHODOLOGY.md` in the repository. The package
builds on `rgcam` [@rgcam] for reading GCAM project files, `ggplot2`
[@Wickham2016] for the charts and `shiny` [@shiny] for the application.

# Example

\autoref{fig:waterfall} and \autoref{fig:wedges} use `example_project()`, an
illustrative project included in the package. All of its numbers are invented for
demonstration and represent no real region, model run or study.

```r
library(gcamabatement)
wedges <- compute_wedges(example_project(), "Reference", "Deep Mitigation")
plot_waterfall(wedges, year = 2050)
plot_wedges(wedges)
plot_waterfall(cumulative_wedges(wedges, 2025, 2050))
run_app()   # point-and-click version
```

![Abatement waterfall for 2050 from the illustrative example project. The chart
starts from reference emissions in 2015, adds reference growth to 2050, removes
each sector's abatement, and ends at the mitigation scenario's
emissions.\label{fig:waterfall}](figure_waterfall.png)

![Abatement wedges from 2015 to 2060 for the same illustrative example. Wedges are
measured from the reference line down to the mitigation
scenario.\label{fig:wedges}](figure_wedges.png)

# Research use

`gcamabatement` was developed to report the contribution of sectors and measures in
GCAM scenario studies of national energy transitions, replacing spreadsheet-based
workflows. It is used to prepare charts for scenario reports and
briefings, and it has been tested on project files from GCAM 7 and GCAM 8.2.

# References
