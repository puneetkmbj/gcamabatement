# Methodology: attributing GHG abatement between two GCAM scenarios

This document describes how `gcamabatement` estimates the contribution of each sector
and measure to the difference in greenhouse gas emissions between two GCAM scenarios,
and how those contributions become a waterfall chart (one year) or a wedge chart (the
full time series). Every calculation uses GCAM query
outputs from a single project file (`.dat`). No other model or input is needed.

## 1. Overview

Both charts answer one question: **why does the comparison scenario emit less than the
reference scenario?** The waterfall answers it for one target year; the wedge chart
answers it for every year. Both use the same wedges, calculated the same way.

The waterfall reads from left to right:

1. Reference emissions in a base year (2015 by default).
2. Growth in reference emissions from the base year to the target year.
3. Abatement in each sector, split into measures ("wedges").
4. Comparison scenario emissions in the target year.

The method has three steps:

1. **Emissions accounting.** Compute total CO2e for each scenario, and each sector's
   emissions, directly from GCAM outputs.
2. **Sector differences.** Each sector's abatement is its reference emissions minus its
   scenario emissions. These are direct model results.
3. **Attribution within sectors.** Estimate the measures that can be calculated from
   activity, energy and emissions factors. The rest of the sector's change goes to a
   named remainder wedge.

Step 2 is model output. Step 3 is an estimate that depends on the assumptions below.
**Sector totals are therefore firmer than the split within a sector.**

### Notation

For any quantity `X` in the target year:

| Symbol | Meaning |
|---|---|
| `X_R` | Value in the reference scenario |
| `X_S` | Value in the comparison scenario |
| `ΔX` | `X_S − X_R` (scenario minus reference) |

An **abatement** `A` is positive when the scenario emits less than the reference, and
negative when it emits more. All abatement is in MtCO2e.

## 2. Input data

### 2.1 GCAM queries

| Query | Used for | If missing |
|---|---|---|
| `CO2 emissions by sector (no bio) (excluding resource production)` | Sector CO2 | **Stops with an error** |
| `nonCO2 emissions by region` | CH4, N2O, F-gases | **Stops with an error** |
| `LUC emissions by region` | Land use change CO2 | **Stops with an error** |
| `CO2 emissions by resource production` | Resource Production | Treated as zero, with a note |
| `CO2 emissions by region` | Cross-check only | Check skipped |
| `elec gen by gen tech` | Grid emissions factor, Nuclear, Power CCS | Power is one wedge; no Buildings electricity credit |
| `final energy consumption by sector and fuel` | Electricity and hydrogen use | No Buildings electricity credit; no Industry electrification or hydrogen wedges |
| `building floorspace` | Cooling efficiency | Merged into Energy Conservation |
| `CO2 sequestration by tech` | Industry CCS; splitting CDR into DAC, ocean capture, BECCS and biochar | Industry CCS merged into the Industry remainder; BECCS stays in the sectors that store it; ocean capture is counted as DAC |
| `industry primary output by sector` | Industrial Activity | Uses product queries (section 6.4), or merges into Industry remainder |
| `transport final energy by mode and fuel` | Transport intensities | Transport split into Domestic and International only |
| `transport service output by tech` | Transport service | Transport split into Domestic and International only |
| `transport final energy by tech and vintage` | Hybrid fuel use | Hybrids get full credit (section 7.4) |

Alternative query names are accepted where GCAM versions differ. The first available
name is used, and stray spaces in names are ignored. The full list is in `R/queries.R`.

For sector CO2, the "no bio" queries are always tried first. In the queries that include
biomass carbon, biomass growth appears as negative emissions of supply sectors such as
`regional biomass` (which would land in Industry), and its combustion as emissions of the
sectors burning it. Totals are the same, but the split between sectors is not meaningful. If
only such a query is available it is used, with a note saying so.

The `(new)` versions of output queries, such as `transport service output by tech (new)`,
are deliberately not used. They count only what was built in that period, not the whole
fleet, so using them would understate service and overstate intensities.

### 2.2 Unit conversions

| Conversion | Value |
|---|---|
| MtC to MtCO2 | × 44/12 |
| EJ to TWh | × 277.778 |
| Gg to Mt | × 0.001 |
| Tg to Mt | × 1 |

### 2.3 Global warming potentials

Non-CO2 gases are converted using 100-year GWPs, consistent with IPCC AR5. Agricultural (`_AGR`) and burning (`_AWB`) variants use the value of
their parent gas.

| Family | Gas (GWP) |
|---|---|
| CH4 | CH4 (28) |
| N2O | N2O (265) |
| F-Gases | HFC125 (3170), HFC134a (1300), HFC143a (4800), HFC152a (138), HFC227ea (3350), HFC23 (12400), HFC236fa (8060), HFC245fa (858), HFC32 (677), HFC365mfc (804), HFC43 (1650), SF6 (23500), CF4 (6630), C2F6 (11100) |

Gases without a GWP in this table (such as BC, OC, CO, NOx, NMVOC, SO2 and NH3) are left
out of the totals. The table can be replaced with the `gwp` argument.

### 2.4 Sector mapping

GCAM sectors are assigned to chart sectors by name:

| Chart sector | GCAM sectors |
|---|---|
| Power | Names starting `elec` (such as `electricity`, `elec_gas (CC)`), `backup_electricity`, `csp_backup` |
| Buildings | Names starting `comm ` or `resid ` |
| Transport | Names starting `trn_` |
| CDR | `airCO2`, `CO2 removal`, `process heat dac`, and any sector whose name contains `biochar` |
| Industry | **Everything else**, including refining, hydrogen production, feedstocks and desalination |

Any sector can be moved to Power, Buildings, Industry, Transport or CDR with the
`sector_overrides` argument (or **Sector grouping** in the app); `list_sectors()` shows the
current mapping. A moved sector's change falls into the remainder wedge of its new sector, and
moving a sector into Power raises the grid emissions factor (section 5.1).

**Biogenic removals are moved to CDR.** In the no-bio query, the biogenic CO2 captured by a
BECCS technology, or stored by biochar, is a negative emission of the sector that stores it:
`elec_biomass (conv CCS)` in Power, or `refining` (cellulosic ethanol and FT biofuels with CCS)
and `H2 central production` (biomass to H2 with CCS) in Industry. Left there, it would hide in
those sectors' remainder wedges. Using `CO2 sequestration by tech`, the amount stored by each
such technology is added back to its sector and counted instead as a negative emission in CDR:

```
Sector CO2'  = Sector CO2 + Stored_bio(sector)
CDR CO2'     = CDR CO2 − Σ Stored_bio
```

Totals don't change; only where the removal is shown. Technologies count as BECCS when their
name contains `CCS` and the sector or technology name mentions `biomass`, `cellulosic`, `FT
biofuels` or `bioenergy`, and as biochar when it mentions `biochar` or `pyrolysis`.

## 3. Emissions accounting

For each scenario and year:

```
CO2 = sector CO2 + resource production CO2 + LUC CO2
Other GHGs = Σ (gas emissions × GWP)
Total GHG = CO2 + Other GHGs
```

**LUC time steps.** LUC can be reported on a different time step from other outputs. If it
has no value for a model year, that year is linearly interpolated.

**Resource production CO2.** This is always included in the total, so results are
measured the same way across GCAM versions. Depending on the version and query
definitions, GCAM's own `CO2 emissions by region` may or may not include it. The package
detects which applies and adds a note.

**Regions.** With no region selected, all regions in the file are summed. Emissions
factors and intensities are then calculated on the pooled total, not region by region.

## 4. Waterfall identity

The contributions always satisfy:

```
Total_R − Total_S = A_Power + A_Buildings + A_Industry + A_Transport
                    + A_LUC + A_OtherGHGs + A_Resource + A_CDR
```

This holds because every GCAM sector is assigned to exactly one chart sector, and each
sector's wedges are built to add up to its change in emissions. The package tests it by
comparing the sum of the wedges with independently calculated scenario totals.

This identity shows the accounting is complete. **It does not show that the split within
a sector is correct**, because a remainder wedge absorbs any error in the other wedges.

## 5. Power and Buildings

These are calculated together, because electricity saved in buildings moves from Power to
Buildings.

### 5.1 Grid emissions factor

```
EF_grid = Power CO2_R / Generation_R          [MtCO2/TWh]
```

The factor uses reference values for the target year, so each wedge values electricity at
what it would have emitted in the reference system.

### 5.2 Buildings electricity credit

```
Credit = (Building electricity_R − Building electricity_S) × EF_grid
```

Without this transfer, Power would take credit for demand reductions achieved in buildings.
It applies only to buildings. Set `credit_building_electricity = FALSE` to leave it in Power.

### 5.3 Power wedges

```
A_Power = (Power CO2_R − Power CO2_S) − Credit

Nuclear   = Δ(nuclear generation) × EF_grid
Power CCS = Δ(generation from fossil CCS technologies) × EF_grid
Renewables & Turbine Efficiency = A_Power − Nuclear − Power CCS     [remainder]
```

Each new TWh from nuclear or CCS is treated as displacing a TWh at the reference grid
average. Biomass CCS generation is left out of Power CCS: its removals are in CDR (section 8.1),
and the fossil generation it displaces falls into the remainder with other bioenergy.

### 5.4 Buildings wedges

```
A_Buildings = (Building CO2_R − Building CO2_S) + Credit
```

Cooling is calculated separately for commercial and residential buildings, using
electricity for cooling per unit of floorspace:

```
Cooling saving = Σ [ (Cooling elec_R / Floorspace_R) − (Cooling elec_S / Floorspace_S) ]
                 × Floorspace_R

Cooling Technical EE = Cooling saving × EF_grid
Energy Conservation  = Credit − Cooling Technical EE                [remainder of credit]
Electrification      = Building CO2_R − Building CO2_S
```

Using intensity per m² keeps changes in building area out of the cooling wedge.

## 6. Industry

```
A_Industry = Industry CO2_R − Industry CO2_S
```

### 6.1 Desalination

```
Desalination = desalinated water CO2_R − desalinated water CO2_S
```

This is the full change in that sector's CO2. It is shown separately because it can be
large and behaves differently from the rest of Industry.

### 6.2 Industry CCS

```
Industry CCS = Δ(fossil and process CO2 sequestered in Industry sectors)
```

Only technologies with `CCS` in their name count. Others, such as `refined liquids` in
feedstock sectors, represent carbon stored in products rather than capture. Biomass CCS
technologies are left out, since their stored carbon is a removal and is counted in CDR.

### 6.3 Electrification and Hydrogen

```
EF_fuel = CO2_R / Fossil final energy_R          [MtCO2/TWh-equivalent]

Electrification = Δ(Industry electricity) × EF_fuel
Hydrogen        = Δ(Industry hydrogen)    × EF_fuel
```

`EF_fuel` covers Industry sectors using refined liquids, gas or coal, and leaves out
feedstocks, the `cement` sector and water supply, whose emissions or fuel use are not
displaced in this way. Each unit of electricity or hydrogen is assumed to displace one
unit of average fossil energy.

### 6.4 Industrial Activity Optimization

```
Industrial Activity = Σ_sector [ (Output_R − Output_S) / Output_R ] × Sector CO2_R
```

A sector producing 10% less is credited with 10% of its reference CO2.

Sectors are left out if their names contain `feedstocks`, `other industrial`, `dac`,
`water`, `paper` or `biomass`, or end in `CCS`. Only sectors in the file are used, so a
database without paper or food processing needs no special handling.

If the file has no `industry primary output by sector` query, the wedge uses the cement,
fertilizer, iron and steel, and aluminum production queries. `process heat cement` follows
cement output and `alumina` follows aluminum output. A note says the wedge is partial. Its
numbers are then not directly comparable with a file that has the full query.

### 6.5 Energy Conservation

```
Energy Conservation = A_Industry − (all wedges above)               [remainder]
```

## 7. Transport

```
A_Transport = Transport CO2_R − Transport CO2_S
International = (trn_aviation_intl + trn_shipping_intl CO2)_R − (same)_S
A_Domestic = A_Transport − International
```

Domestic transport is split using service (passenger-km or tonne-km) and reference
emissions intensities.

### 7.1 Mode groups

Modes are grouped so that a shift between car sizes does not count as avoided travel:

| Group | GCAM modes |
|---|---|
| 4W | Car, Large Car and Truck, Mini Car |
| 2W | 2W and 3W |
| Trucks | Heavy, Medium and Light truck |
| Bus | Bus |
| Passenger Rail | Passenger Rail, HSR |
| Freight Rail | Freight Rail |
| Domestic Aviation | Domestic Aviation |
| Domestic Ship | Domestic Ship |

Nesting levels (`road`, `LDV`, `4W`), `Cycle` and `Walk` are left out, and vintages are
summed.

### 7.2 Reference intensities

```
EF_liquid = Domestic transport CO2_R / Domestic liquid fuel_R       [MtCO2/EJ]

I_g = Liquid fuel_R,g × EF_liquid / Liquid-fuelled service_R,g      [MtCO2 per million pkm or tkm]
```

Liquid-fuelled service includes conventional and hybrid vehicles.

### 7.3 Electric and fuel cell vehicles

```
Electric Vehicles  = Σ_g Δ(BEV or electric service)_g  × I_g
Fuel Cell Vehicles = Σ_g Δ(FCEV or hydrogen service)_g × I_g
```

These cover 4W, 2W, Trucks, Bus and Domestic Aviation. Electric rail is not included here:
its effect comes through Public Transport. These wedges count **avoided tailpipe emissions**.
Emissions from generating the electricity stay in Power (section 11).

### 7.4 Hybrids

Hybrids still burn liquids, so they are credited only for the fuel they save:

```
ICE Hybrid Vehicles = Σ_g Δ(hybrid service)_g × (I_g − I_hybrid,g)

I_hybrid,g = Hybrid fuel_S,g × EF_liquid / Hybrid service_S,g
```

If the file has no fuel use by technology, `I_hybrid` is taken as zero. Hybrids then get
full credit and Fuel Efficiency absorbs the difference.

### 7.5 Public Transport and Avoided Travel

Together, these two wedges equal the emissions effect of all changes in service:

```
Service effect = − Σ_g Δ(service)_g × I_g
```

The split is done separately for passengers and freight, since a tonne-km cannot replace a
passenger-km:

| Kind | Private modes | Public modes |
|---|---|---|
| Passenger | 4W, 2W, Domestic Aviation | Bus, Passenger Rail |
| Freight | Trucks, Domestic Ship | Freight Rail |

For each kind:

```
Falls    = Σ reductions in private service
Gains    = Σ increases in public service
Replaced = min(Falls, Gains)

I_replaced = Σ (private reduction × I_g) / Falls

Public contribution = Replaced × I_replaced − Σ_public Δ(service)_g × I_g
```

Then, across both kinds:

```
Public Transport = Σ Public contribution
Avoided Travel   = Service effect − Public Transport
```

Growth in public transport is credited with the emissions of the private travel it replaces,
minus its own emissions. If it grows more than private travel falls, only the amount that
fell counts as replaced, and the rest counts only as added emissions. **Public Transport can
therefore be negative**, which means the added service emits more than the travel it replaced.

Crediting added public transport without subtracting its own emissions would overstate this
wedge, and push the Fuel Efficiency remainder negative.

### 7.6 Fuel Efficiency Standards (ICE)

```
Fuel Efficiency = A_Domestic − (Electric Vehicles + Fuel Cell Vehicles + ICE Hybrid Vehicles
                                + Public Transport + Avoided Travel)  [remainder]
```

## 8. Other components

| Wedge | Calculation |
|---|---|
| Land Use Change | LUC CO2_R − LUC CO2_S |
| CH4, N2O, F-Gases | Family CO2e_R − Family CO2e_S |
| Resource Production | Resource CO2_R − Resource CO2_S |

Because `nonCO2 emissions by region` is a total, CH4 and N2O from resource production appear
under Other GHGs, not Resource Production.

### 8.1 Carbon dioxide removal

| Wedge | Calculation |
|---|---|
| Direct Ocean Capture | Stored_ocean,S − Stored_ocean,R |
| Direct Air Capture (DAC) | (DAC sector CO2_R − DAC sector CO2_S) − Direct Ocean Capture |
| BECCS | Stored_BECCS,S − Stored_BECCS,R (from all sectors, section 2.4) |
| Biochar | Biochar CO2'_R − Biochar CO2'_S: stored carbon, net of the biochar sector's own emissions |
| Other | One wedge per sector moved into CDR with `sector_overrides`, named after it |

GCAM reports the negative emissions of direct air capture and of direct ocean capture (both
stand-alone and co-located with desalination) together in `airCO2`. They are split using the
carbon each technology stores. The DAC wedge includes emissions from `process heat dac`, so it
is net of them. Electricity used by DAC stays in Power.

Removals by land, such as afforestation, stay in the LUC wedge. Other removal methods that a
particular GCAM setup adds (for example enhanced weathering) are not recognised automatically:
move their sectors into CDR with `sector_overrides` and they get their own wedge.

## 9. Building the charts

### 9.1 Waterfall

**Opening bar.** Reference emissions in the base year, split into CO2 and Other GHGs.

**Growth bar.** Reference change from the base year to the target year, split the same way.

**Sector bars.** Each starts where the previous bar ended:

```
Level_end = Level_start − Σ A_wedge
```

Wedges in the same bar are stacked. Reductions run downward. Increases in emissions rise
from the starting level, and reductions then descend from the top. Because the two overlap
vertically, increases are drawn as a narrow dashed strip beside the reductions, so neither
hides the other.

**Closing bar.** Comparison scenario emissions in the target year. Positive parts stack
upward from zero and negative parts (such as net-negative CO2) stack downward.

**Labels.** Wedges large enough hold their label. Thinner wedges are listed beside their bar,
below it where there is room and above it otherwise. Wedges under 0.5 MtCO2e are unlabelled
by default, but stay in the bar and the table.

### 9.2 Wedge chart

The wedge chart shows every year from the base year onward. Two lines show total
emissions: the reference and the comparison scenario. The wedges fill the gap between
them, using the same values as the waterfall.

**Stacking.** Everything is measured from the selected reference. For each year, wedges
hang down from the reference line in waterfall order, so Power sits at the top, next to
the reference line, and CDR at the bottom:

```
Upper edge of a wedge = Reference total − Σ (reductions of the wedges above it)
Lower edge            = Upper edge − max(A_wedge, 0)
```

When no wedge is negative, the bottom of the stack equals the scenario line exactly,
because the wedges add up to the gap (section 4). Choosing another reference moves the
whole stack to that scenario's line, and every wedge is recalculated against it.

**Increases.** A negative wedge in a year is stacked upward from the reference line
instead, drawn lighter, with a dashed line along the top of all increases. The reductions
below the reference line then add up to the gap plus those increases, so in such years
they reach below the scenario line by exactly the size of the increases. A caption says so
whenever a chart has increases. A wedge that changes sign between years moves from one
side to the other, passing through zero.

**Legend.** Wedges are listed in the same order as the stack, grouped by sector with a
bracket. Wedges that never reach 0.5 MtCO2e are left out of the legend but stay in the
chart.

**Reading it.** The vertical thickness of a wedge in a year is its abatement in that year.
The wedge chart shows when each measure matters; the waterfall gives exact values for one
year.

### 9.3 Cumulative waterfall

`cumulative_wedges()` adds up each wedge, and the reference and scenario totals, over
every calendar year of a period. Values between model years are linearly interpolated:

```
Cumulative A_w = Σ (y = from … to) A_w(y),   A_w(y) interpolated between model years
```

So 2025–2050 counts 26 years, with both end years included. The waterfall then runs from
the reference's cumulative emissions, through one bar per sector, to the scenario's
cumulative emissions. There is no growth bar, since both totals cover the same period.
Because each year closes exactly, the cumulative waterfall does too.

## 10. Worked example

> **Illustrative data.** This example uses `example_project()`, which ships with the package.
> Every number in it is invented for demonstration. It represents no real country, model run or
> study, and it should not be cited as a result.

`Reference` vs `Deep Mitigation` in 2050, for the fictional "Example Region". Numbers are
rounded, so some sums differ slightly in the last digit. Charts:
`examples/example_waterfall_2050.png` and `examples/example_wedges.png`.

### Totals

| MtCO2e | CO2 | Other GHGs | Total |
|---|---:|---:|---:|
| Reference, 2015 | 412.20 | 68.36 | 480.56 |
| Reference, 2050 | 658.74 | 103.41 | 762.15 |
| Growth, 2015–2050 | +246.54 | +35.05 | +281.59 |
| `Deep Mitigation`, 2050 | 262.10 | 62.40 | 324.50 |

Total abatement to explain: 762.15 − 324.50 = **437.65 MtCO2e**.

### Power and Buildings

- `EF_grid` = 249.96 MtCO2 / 544.44 TWh = 0.4591 MtCO2/TWh.
- Building electricity falls from 287.42 to 237.60 TWh, so Credit = 49.82 × 0.4591 = 22.87.
- `A_Power` = (249.96 − 80.10) − 22.87 = 146.99.
- Cooling saving is 39.11 TWh. Floorspace is the same in both scenarios, so this equals the fall
  in cooling electricity (commercial 51.66 to 38.10, residential 97.35 to 71.79 TWh).

| Wedge | Calculation | MtCO2e |
|---|---|---:|
| Nuclear | 61.21 TWh × 0.4591 | 28.10 |
| Power CCS | 51.01 TWh × 0.4591 | 23.42 |
| Renewables & Turbine Efficiency | 146.99 − 28.10 − 23.42 | 95.47 |
| **Power** | | **146.99** |
| Cooling Technical EE | 39.11 TWh × 0.4591 | 17.96 |
| Energy Conservation | 22.87 − 17.96 | 4.92 |
| Electrification | 8.44 − 3.38 | 5.07 |
| **Buildings** | | **27.94** |

### Industry

`A_Industry` = 187.11 − 111.41 = 75.70. `EF_fuel` = 0.2520 MtCO2/TWh (70.00 MtCO2/EJ).

| Wedge | Calculation | MtCO2e |
|---|---|---:|
| Desalination | No desalination sector in this example | 0.00 |
| Industry CCS | 18.31 − 0 | 18.31 |
| Electrification | (199.70 − 104.63) TWh × 0.2520 | 23.96 |
| Hydrogen | (9.42 − 0) TWh × 0.2520 | 2.38 |
| Industrial Activity Optimization | Sum across sectors | 5.81 |
| Energy Conservation | Remainder | 25.25 |
| **Industry** | | **75.70** |

### Transport

`A_Transport` = 202.63 − 105.92 = 96.72, of which International is 3.77, so `A_Domestic` = 92.95.
`EF_liquid` = 181.56 MtCO2 / 2.522 EJ = 72.00 MtCO2/EJ.

| Group | Service_R | Δ service | Δ BEV/electric | Δ hybrid | `I_g` (g per pkm or tkm) |
|---|---:|---:|---:|---:|---:|
| 4W | 726,666 | −65,400 | +322,368 | +59,514 | 143.4 |
| 2W | 31,666 | −1,188 | +14,859 | 0 | 39.8 |
| Trucks | 632,222 | −28,450 | +113,207 | 0 | 98.4 |
| Domestic Aviation | 47,222 | −3,542 | 0 | 0 | 126.2 |
| Bus | 126,666 | +33,250 | +59,969 | 0 | 46.5 |
| Passenger Rail | 35,555 | +16,000 | +23,200 | 0 | 19.9 |
| Freight Rail | 81,111 | +24,333 | +31,633 | 0 | 16.6 |

Service is in million pkm or tkm. 1 g per pkm = 10⁻⁶ MtCO2 per million pkm.

**Electric Vehicles** (electric rail excluded):
322,368 × 143.4 + 14,859 × 39.8 + 113,207 × 98.4 + 59,969 × 46.5, all × 10⁻⁶ = 60.74.

**Public Transport**, passenger part:
- Falls = 65,400 (4W) + 1,188 (2W) + 3,542 (aviation) = 70,130.
- Gains = 33,250 (bus) + 16,000 (rail) = 49,250.
- Replaced = min(70,130, 49,250) = 49,250.
- `I_replaced` = (65,400 × 143.4 + 1,188 × 39.8 + 3,542 × 126.2) / 70,130 = 140.8 g/pkm.
- Contribution = 49,250 × 140.8 × 10⁻⁶ − (33,250 × 46.5 + 16,000 × 19.9) × 10⁻⁶ = 5.07.

Freight part: trucks fall by 28,450 and freight rail grows by 24,333, so Replaced = 24,333 and
Contribution = 24,333 × (98.4 − 16.6) × 10⁻⁶ = 1.99. **Public Transport** = 5.07 + 1.99 = 7.06.

**Avoided Travel**: Service effect is 10.40, the sum of −Δ service × `I_g` across all groups.
Avoided Travel = 10.40 − 7.06 = 3.34: the private travel that fell without being replaced.

| Wedge | MtCO2e |
|---|---:|
| Electric Vehicles | 60.74 |
| Fuel Cell Vehicles | 6.59 |
| ICE Hybrid Vehicles | 3.61 |
| Public Transport | 7.06 |
| Avoided Travel | 3.34 |
| Fuel Efficiency Standards (ICE) (remainder) | 11.60 |
| International | 3.77 |
| **Transport** | **96.72** |

### Reconciliation

| Component | Abatement (MtCO2e) |
|---|---:|
| Power | 146.99 |
| Transport | 96.72 |
| Industry | 75.70 |
| Other GHGs (CH4 22.16, N2O 1.63, F-Gases 17.22) | 41.01 |
| Buildings | 27.94 |
| CDR (BECCS 20.81, DAC 13.29, Direct Ocean Capture 5.11, Biochar 3.30) | 42.51 |
| Resource Production | 4.03 |
| LUC | 2.75 |
| **Total** | **437.65** |

In the example, the BECCS power plant's removal (−18.36 MtCO2 in 2050) and the refinery's
(−2.44) are part of those sectors' no-bio CO2. They are added back to Power and Industry and
shown in CDR, so the Power and Industry figures above exclude them.

Waterfall check: 480.56 + 281.59 − 437.65 = 324.50, which is the `Deep Mitigation` total.

## 11. Limitations and interpretation

**This is an attribution, not a causal result.** GCAM responds to policy as a whole system.
These wedges show how a modelled difference can be accounted for, not what any measure would
achieve alone. Wedges should not be read as independent or additive policy effects.

**Remainder wedges collect more than their labels suggest.**

| Remainder | Also contains |
|---|---|
| Renewables & Turbine Efficiency | Gas and oil switching in power, and changes in generation due to electricity demand from transport, industry and DAC |
| Industry Energy Conservation | Hydrogen production and refining emissions, feedstock changes, any error in the other Industry wedges, and sectors outside Industrial Activity |
| Fuel Efficiency Standards (ICE) | Fleet turnover, fuel use changes within modes, and interactions between transport wedges |

Attribution error from any calculated wedge ends up in its sector's remainder. These wedges
deserve the most caution.

**Factors are first-order and use the reference scenario.** Grid, fuel and transport factors
are fixed at reference values for the target year. This is not an exact decomposition such as
LMDI, so interactions (such as less travel in cleaner vehicles) fall into the remainders. It
also makes results depend on the choice of reference.

**Electricity is treated asymmetrically.** Only buildings are credited for electricity savings.
Added electricity for EVs, industry and DAC is not charged to those sectors, so:
- Electric Vehicles and Industry Electrification are gross of generation emissions.
- The Power wedge is net of that added demand, and would be larger otherwise.

**Other simplifications:**
- Nuclear and Power CCS use the average grid factor, not the marginal plant actually displaced.
- Power CCS and Industry CCS don't subtract the emissions from the energy CCS itself uses, or
  residual emissions. Those effects fall into the remainders.
- Industry electrification assumes one unit of energy displaces one unit of fossil energy, which
  ignores the higher efficiency of electric equipment.
- Avoided Travel can include demand changes from prices and income, not only deliberate policy.
- Pooling regions means factors reflect the combined mix, so a multi-region split won't equal the
  sum of separate regional splits.

**Choices that affect results and should be reported:**
- The sector mapping, for example whether desalination belongs in Industry or Power.
- Including resource production CO2 in totals. A scenario's own emissions target may count it
  differently, so compare totals with how the target was defined.
- The GWP values.
- Which CO2 query is available. The no-bio sector query is preferred. With a query that includes
  biomass carbon, totals are right but the sector split is not (section 2.1).
- BECCS and biochar are credited with all the biogenic carbon they store. The emissions of
  growing, transporting and converting the biomass stay where GCAM reports them (in LUC, Other
  GHGs and the sectors using the energy), so the CDR wedge is a gross removal, not a net one.

**Validation so far:**
- The package has been run on project files from GCAM 7 and GCAM 8.2. In every comparison run,
  the wedges matched independently calculated scenario differences, and sector plus resource CO2
  agreed with GCAM's own regional CO2 total within 1%, after allowing for the resource production
  convention described above.
- Results have **not** been compared with another decomposition method such as LMDI. The split
  within sectors therefore has no external validation yet.

## 12. Reproducing the results

```r
library(gcamabatement)

# Your own project file
wedges <- compute_wedges("my_project.dat", reference = "Reference", scenario = "Mitigation")

# Or the illustrative example used in section 10
wedges <- compute_wedges(example_project(), "Reference", "Deep Mitigation")

wedges$checks          # total differences and the closure gap
wedges$notes           # missing queries and accounting differences
wedge_table(wedges)    # all wedges by year
plot_waterfall(wedges, year = 2050, base_year = 2015)
plot_wedges(wedges, base_year = 2015)
```
