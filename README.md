# Ashland Road Orientation Chart

An R script that generates a **polar rose diagram** of road network orientation for **Ashland, Oregon**, weighted by total segment length.

## What it does

1. Fetches all drivable road geometries from OpenStreetMap via `osmdata`
2. Projects to UTM Zone 10N (EPSG:32610) for accurate metric distances
3. Decomposes every linestring into individual 2-point segments
4. Computes compass bearing and length for each segment
5. Bins bearings into 10° wedges (undirected, 0–180° mirrored) weighted by length in km
6. Renders a polar rose diagram with North at the top

## Output

![Ashland Road Orientation](ashland_road_orientation.png)

## Requirements

```r
install.packages(c("osmdata", "sf", "ggplot2", "dplyr"))
```

## Usage

```r
source("ashland_road_orientation.R")
```

Or from the terminal:

```bash
Rscript ashland_road_orientation.R
```

The chart is saved as `ashland_road_orientation.png` in the working directory.

## Configuration

| Parameter | Line | Default | Description |
|-----------|------|---------|-------------|
| `BIN_DEG` | ~60 | `10` | Bin width in degrees (try `5` or `15`) |
| `road_types` | ~18 | all drivable | OSM highway tags to include |

## Data

© [OpenStreetMap](https://www.openstreetmap.org/copyright) contributors
