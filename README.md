# LidarForFuel

LidarForFuel provides tools for applying the method described in the paper
[“Unlocking the potential of Airborne LiDAR for direct assessment of fuel bulk
density and load distributions for wildfire hazard
mapping”](https://www.sciencedirect.com/science/article/pii/S0168192324004544).
Since the paper was published, the approach has been further validated and
additional methods for deriving fuel metrics have been developed. This README
introduces the workflow and describes its main fuel metrics. For more
information, please contact the authors. We are currently working on a publication that will describe the details of the package and some evaluation results. 

## Installation

Install the latest development version from GitHub:

```r
install.packages("remotes")
remotes::install_github("oliviermartin7/lidarforfuel", ref = "Dev")
```

Load the package:

```r
library(lidarforfuel)
```

## Workflow

LidarForFuel computes fuel metrics from airborne LiDAR data. You can apply the
workflow to an individual forest plot or to a large area using a LiDAR tile
catalog with the `lidR` package.

The main workflow has three steps:

1. `fPCpretreatment()` normalizes the point cloud and adds sensor trajectory
   information.
2. `pad_metrics()` computes vertical plant area density (PAD) profiles.
3. `ffuelmetrics2()` derives fuel metrics from the profiles.

Other package functions can help you plot fuel profiles and metrics, estimate
sensor trajectories, calculate fuel mass per area from leaf mass area and wood
density, and filter point clouds.

![Overview of the LidarForFuel workflow](man/figures/workflow_fuel_metrics.png)

For detailed examples, see the
[plot-scale vignette](https://carto-nat-incendie.pages-forge.inrae.fr/LidarForFuel/articles/plot-scale.html)
and the
[large-scale mapping vignette](https://carto-nat-incendie.pages-forge.inrae.fr/LidarForFuel/articles/large-scale-mapping.html).

## Fuel metrics

The resulting metrics can help assess fire behavior. Examples include canopy
and surface fuel load, ladder fuel load, canopy base height, and fuel stratum
gap. For context on how fuel metrics relate to fire behavior, see
[Conifer Pyrometrics](https://fireresearch.ca/conifer-pyrometrics/).

For large-area analyses, use the workflow with `lidR::catalog_apply()` or
`lidR::pixel_metrics()`. You can also process one or more LAZ files covering a
specific forest plot or area.

The figure below shows an example of the vertical bulk density (BD) profile
produced by `plot_profile()`, including the strata limits identified by
`ffuelmetrics2()`. On this profile no ladder strata is identified and therefore ladder bottom = ladder top = surface top

![Example of a vertical bulk density profile and its strata limits](man/figures/Profile.png)

The metrics below are derived from vertical profiles using `ffuelmetrics2()`.
For the conceptual background, see the [original
paper](https://www.sciencedirect.com/science/article/pii/S0168192324004544).
Some metrics have changed since the paper was published; a future research
article will describe the current package methods in more detail.

CBH2 is calculated using a relative CBD threshold based on the maximum bulk
density in the upper part of the profile. In the previous version, the
threshold was either fixed or calculated relative to the full profile.
Ladder fuel strata are still identified using fixed absolute thresholds. You
can adjust these thresholds; by default, metrics are calculated for several
bulk density thresholds, which appear as suffixes in the output metric names.

### Canopy metrics

- **CTH** (m), canopy top height: the highest height at which CBD is at least
  one of the `CanopyTopBDThresholds` (0.0012 or 0.01 kg/m³).
- **CDH** (m), canopy dominant height: the highest height at which CBD is at
  least `0.1 × canBDmax`, capped at `CTH_0p0100`.
- **CBH2** (m), canopy base height, calculated using a relative CBD threshold.
  It is determined by searching for the CBH in the upper third of the canopy.
  If no clear CBH is found there, it may be set lower in the profile, but not
  below `CanopyHeightThreshold` (1 m by default). If neither option applies,
  it is set to `CanopyHeightThreshold`.
- **CBDcan** (kg/m³), canopy bulk density:
  `sum(CBDval) / (CH - CBH2)`.

### Ladder fuel metrics

- **LadderBot** and **LadderTop** (m) are the bottom and top of intermediate
  fuel strata with a bulk density greater than `LadderFuelBDthreshold`. Typical
  thresholds range from 0.01 to 0.1 kg/m³; the default thresholds are
  `c(0.01, 0.02, 0.05)`. The strata lie between `CanopyHeightThreshold` and
  CBH2.
- **FSG** (m), fuel strata gap:
  `CBH2 - LadderTop + 0.5 * dz`.
- **ProfType** is a categorical metrics identifiying the profile structure:
  - **-1:** No dominant strata; CBH2 equals `CanopyHeightThreshold` (1 m by
    default), indicating a continuous profile.
  - **-2:** One dominant canopy strata and no ladder fuel.
  - **-3:** Two strata: a dominant canopy and a continuous ladder fuel strata
    from `CanopyHeightThreshold` (`LadderBot`) to `LadderTop`.
  - **-4:** Three strata: a dominant canopy and an intermediate ladder fuel
    strata above 1 m (`LadderFuelBot > CanopyHeightThreshold`), resulting in
    at least two gaps.

![The four profile types and their strata limits](man/figures/Profile_types.png)

### Fuel load metrics

Fuel load metrics are expressed in kg/m².

- **FL_k1** and **FL_k2** are the fuel loads in the first and second layers:
  0–0.5 m and 0.5–1 m when `dz = 0.5 m`. These layers may need particular
  attention because ALS often describes them poorly, and vegetation returns
  can be mixed with ground returns.
- **SFL**, surface fuel load, is the fuel load below `CanopyHeightThreshold`;
  litter is excluded. It equals `FL_k1 + FL_k2` when `dz = 0.5 m`, or `FL_k1`
  when `dz = 1 m`.
- **CFL**, canopy fuel load, is the canopy fuel load that burns during
  crowning.
- **LadderFuelLoad** is the fuel load between `CanopyHeightThreshold` and
  `LadderTop`. For profile type 4, it should include the biomass between 1 m
  and `LadderBot`.
- **LFL** is the fuel load between 1 m and `LadderTop`, calculated only for the
  median of the selected threshold. It should equal `LadderFuelLoad_0p020` and can be zero when
  there is no ladder fuel.
- **CLFL** is the combined canopy and ladder fuel load.
- **SFLeq0** and **SFLeq_int** are equivalent surface fuel loads derived from
  the role of ladder fuel in crowning probability, following the approach of
  Perrakis (2022). They are calculated from `CanopyHeightThreshold` to
  `LadderTop`.

Total fuel load is calculated as:

`SFL + LFL + CFL = SFL + CLFL`.
