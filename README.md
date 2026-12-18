# Walking access to urban green space – AccessMod HPC workflow

Walking time to the nearest green space for every city of the GHS Urban Centre
Database (GHS-UCDB R2024A, 11,422 cities), separately for people aged 65+ and
under 65, for two green-space definitions:

* **conservative** – parks and similar (park, recreation ground, village green, …)
* **wide** – conservative plus forest, wood, grass, meadow, scrub
  (following Battiston & Schifanella, 2024, Supplementary Table 1)

Travel times are computed with [AccessMod](https://www.accessmod.org) (GRASS
GIS based) on a Slurm cluster, inside Apptainer images.

<img width="983" height="509" alt="workflow" src="https://github.com/user-attachments/assets/beb4ef6b-1a96-4bef-9d77-f18c32032fcd" />

---

## Repository content

```
run.sh                      submits one Slurm array task per task_id
sh/analysis.sh              one array task: get_inputs.R, then accessmod.R
R/init.R                    set-up for get_inputs.R (packages, cities of the task)
R/get_inputs.R              builds the AccessMod inputs of each city
R/functions.R               helpers (Overture queries, filters, population, metrics)
R/accessmod.R               travel time + population per minute, per city
R/modified_amFunctions.R    AccessMod functions adapted to the HPC
R/reset_tz.R                timezone fix for the HPC container
R/make_remaining_config.R   run status and config for the cities left (run manually)
config.json                 AccessMod analysis settings
Dockerfile                  R environment of the input-preparation image
data/inputs/
  cities_iso_task.gpkg      city hulls with iso3 and task_id (11,422 cities)
  cities_iso_task.csv       run configuration: ID_UC_G0, iso3, task_id
  ghs_ucdb_theme_general_characteristics_globe_r2024a.gpkg
                            GHS-UCDB R2024A city footprints (results are clipped to these)
  scenarios/                walking speed per landcover class (6 scenarios)
  worldpop_manual/xkx/      WorldPop 2025 rasters for Kosovo (not served by the WorldPop API)
```

### City files

`cities_iso_task.gpkg` contains the **convex hulls of the GHS-UCDB R2024A
footprints**. The ISO3 code of each city was taken from a global country raster
at a point on the city surface, with a few manual fixes for countries with
several codes. The 6 Hong Kong cities are coded `HKG` (WorldPop's China raster
does not cover Hong Kong); the 6 Kosovo cities are coded `XKX`. Cities are
grouped 10 per task (`task_id`).

### Data downloaded at run time (by `R/get_inputs.R`)

| Data | Source | Use |
|---|---|---|
| Landcover | ESA WorldCover 2021, v200 (10 m, resampled to 20 m) | base landcover |
| Elevation | `elevatr`, zoom 12 | slope for anisotropic walking |
| Population | WorldPop 2025, 100 m, total and age 65+ (STAC API) | population per age group |
| Green spaces, roads, water, rail, runways, military, airports | Overture Maps (OSM-sourced features only), release `2026-11-18.0` | green spaces and barriers |

Overture removes old releases from S3 after a few months, so the exact data
cannot always be downloaded again. If `2026-11-18.0` is gone, set `ovt_release`
in `R/get_inputs.R` to a current release; all cities of one run must use the
same release. The WorldPop files used are written to the Slurm logs when a
country is downloaded.

---

## Requirements

* A Slurm cluster with Apptainer and internet access from the compute nodes.
* The two images, pulled into `images/` (or set `ACCESSMOD_IMAGE` /
  `GETINPUTS_IMAGE` to other paths):

```bash
mkdir -p images
apptainer pull images/accessmod.sif       docker://fredmoser/accessmod:5.9.0
apptainer pull images/accessmodinputs.sif docker://ptimoner/accessmodinputs:0.3
```

The input-preparation image (`accessmodinputs:0.3`) contains R 4.5.0 with
sf 1.1.1, terra 1.9.34, dplyr 1.2.1, elevatr 0.99.1, glue 1.8.1, rstac 1.0.1,
purrr 1.2.2, stringr 1.6.0, isocountry 0.6.0, tidyr 1.3.2,
landscapemetrics 2.2.1, DBI 1.3.0 and duckdb 1.5.4 (with the spatial and
httpfs extensions). `Dockerfile` rebuilds it with the same versions of these
packages; pulling the image is the exact environment used for the results.

---

## Running

```bash
bash run.sh <output_dir> data/inputs/cities_iso_task.csv [run_name]
```

* `output_dir` – existing folder for the results
* config CSV – cities to process (`ID_UC_G0`, `iso3`, `task_id`); a subset of
  `cities_iso_task.csv` can be used to run only some cities.
  `cities_iso_task.gpkg` must be in the same folder.
* `run_name` – results folder inside `output_dir` (default: date and time)

Slurm settings (partition, time, memory, CPUs) are at the top of `run.sh`
(default: `shared-cpu`, 4 h, 30 GB, 3 CPUs per task). They can be set from the
environment, together with `ARRAY_MAX`, the number of tasks running at once:

```bash
ARRAY_MAX=60 bash run.sh <output_dir> <config.csv> <run_name>
JOB_TIME=24:00:00 PART_NAME=public-cpu JOB_MEM=60G bash run.sh <output_dir> <config_large_cities.csv> <run_name>
```

A few very large cities (e.g. New York, Tokyo, Seoul) take several hours: run
them one per task with more time and memory.

Inputs left in `data/inputs/tmp/` by an earlier run are reused, and those
cities skip `get_inputs.R`. Empty that folder before a run with changed code,
Overture release or data; `run.sh` prints how many old input folders it finds.

### What one array task does (`sh/analysis.sh`)

1. **`R/get_inputs.R`** – for each city of the task, in a temporary folder
   under `data/inputs/tmp/`:
   * 3 km buffer around the city hull, local UTM zone, 20 m grid;
   * **landcover**: WorldCover; water lines, water polygons, rail and runways
     set to NA (impassable), except water features tagged intermittent,
     seasonal, tunnel/culvert or fountain, and rail stretches flagged as
     tunnel or bridge; WorldCover
     water (class 80) set to NA; roads (classes 1001–1025) on top, so a road
     over a river is a bridge; airports and military areas set to NA on top
     of everything;
   * **population**: WorldPop 100 m, reprojected to 20 m keeping the totals,
     split into 65+ and under 65; cached per country in `data/inputs/pop_cache/`;
   * **green spaces**: Overture polygons ≥ 0.5 ha, without an OSM `access` tag
     of `private`, `no`, `customers` or `agricultural`; the conservative
     definition also excludes paved and sand surfaces; rasterized at 20 m for
     each definition; the centres of their edge cells are the AccessMod start
     points;
   * green-space summary and landscape metrics written to the results, both
     inside the GHS-UCDB footprint (cells outside it are NA for the metrics).
2. **`R/accessmod.R`** – for each city, definition and speed scenario:
   anisotropic walking travel time (knight move, slope from the DEM, settings
   in `config.json`) from the green-space edge points; green cells set to 0;
   result clipped to the GHS-UCDB footprint; population per minute computed,
   and the population split into reached / on a barrier / cut off.
   The temporary inputs are deleted afterwards.

### Finishing a run

Some tasks may fail or time out. Before resubmitting, check the run and build a
config with the cities that are left:

```bash
apptainer exec -B $PWD images/accessmodinputs.sif Rscript R/make_remaining_config.R \
  <output_dir>/<run_name> data/inputs/cities_iso_task.csv <cities_per_task> [max_cities]
bash run.sh <output_dir> data/inputs/remaining_cities.csv <run_name>
```

The script classifies every city as `complete`, `no_green_space` or `missing`
(written to `<run_name>/city_status.csv`), prints a summary, and writes
`data/inputs/remaining_cities.csv` with the missing cities regrouped into
tasks of `cities_per_task` cities (optionally only the first `max_cities`).
Resubmit with the same `run_name` so the results end up in the same folder.
Resubmitting the full config instead would rebuild the inputs of cities that
are already done.

### Speed scenarios

`data/inputs/scenarios/travel_scenario_pop_<group>_<level>.csv` gives the
walking speed (km/h) of every landcover class, for `65plus` and `under65` and
three levels (`lower`, `normal`, `upper`). Every class that can appear in
`landcover_merged.tif` (WorldCover classes and road classes) must be listed;
a class without speed is impassable.

---

## Outputs

```
<output_dir>/<run_name>/
  <ISO3>_<ID>/
    <ID>_<ISO3>_greenspace_summary.csv      green-space polygons by type, area inside the footprint
    conservative/ and wide/
      travel_time_<group>_<level>.tif       minutes to the nearest green space (footprint only)
      stats_<group>_<level>.csv             population per minute: zone (min), sum, cumSum
      greenspace_city_metrics_<definition>.csv
      pop_breakdown.csv                     per scenario: pop_total, pop_reached, pop_on_barrier, pop_cut_off
  log_errors.txt, log_errors_accessmod.txt, no_green_space.txt
  slurm_reports/
```

A definition folder without results means the city has no green space of that
definition.

The summary rows (subtype × class × surface) can overlap: do not sum
`pct_city_area`, use `pland` for the total green share. In the metrics file,
`check` is 1 when computed, 2 when no green cell lies inside the footprint
(`pland`, `np`, `pd`, `lpi`, `ed`, `te` = 0, the rest NA) and 0 when the
raster failed `check_landscape()` (all NA).

### Metrics-only run

`MODE=metrics bash run.sh <output_dir> <config.csv> <new_run_name>` runs
`sh/metrics.sh` instead of the full pipeline: the green-space queries,
summary and metrics only (no DEM, WorldPop, barriers or AccessMod), written to
the new results folder. Use it when only the metrics code changes, then
compare and copy the files into the full run.

The three logs are appended to by every task and every resubmission, one line
per event: `time | ISO3_ID | step | message`.

* `log_errors.txt` – a download or query failed (`worldcover`, `dem`,
  `worldpop`, `overture`). The city is skipped and its folders removed, so it
  counts as `missing` in `make_remaining_config.R` and is rerun.
* `no_green_space.txt` – all queries worked but the city has no green space:
  `none_found`, `no_polygons` or `none_after_filtering` (nothing ≥ 0.5 ha of
  either definition). Nothing to compute for these cities.
* `log_errors_accessmod.txt` – missing input files or empty statistics in
  `accessmod.R`.

---

## Known limitations

* **Population without travel time.** People on cells treated as impassable
  (water, rail, military areas: `pop_on_barrier`) or cut off from all green
  space (`pop_cut_off`) are not counted in the stats; `pop_breakdown.csv`
  gives both. The three parts add up to `pop_total`, the 20 m population
  inside the footprint. This total is about 1 % lower than WorldPop summed
  over the footprint at 100 m (cell centres vs 20 m mask at the edge).
* **Barrier rules.** Every river, canal and stream line is impassable unless a
  mapped road crosses it or it is tagged intermittent, seasonal or culverted;
  dense canal networks can isolate parts of a city.
* **Access is taken from OSM tags.** Green spaces are removed only when tagged
  as restricted; private or gated green space without such a tag is counted
  as accessible.
* **Military areas and airports** override green space and roads.

---

## Data licences

* GHS-UCDB R2024A – European Commission, Joint Research Centre, CC BY 4.0
* WorldPop 2025 – WorldPop (University of Southampton), CC BY 4.0
* ESA WorldCover 2021 – © ESA WorldCover project, CC BY 4.0
* Overture Maps – OSM-derived features under ODbL (© OpenStreetMap contributors)
