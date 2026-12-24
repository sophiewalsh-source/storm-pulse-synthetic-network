# Storm Pulse Through a Synthetic Stream Network

This project models the movement of a storm pulse through a synthetic stream network in the Mill Creek Watershed, California.

The final product combines:

- Observed hourly precipitation
- Observed discharge from USGS streamgage 11381500
- A directed synthetic stream network
- Strahler stream order
- Length-based effective travel time
- An animated network pulse

## Study event

The selected event occurred from November 20–23, 2024.

- Total precipitation: 138.684 mm
- Maximum hourly precipitation: 5.842 mm
- Rainfall peak: November 20, 2024 at 18:54 UTC
- Discharge peak: November 23, 2024 at 05:54 UTC
- Observed peak lag: approximately 59 hours

## Network and model results

- Number of stream reaches: 6,358
- Outlet node: 6951
- Longest network path: 107,846 m
- Effective precipitation coefficient: 0.847
- Travel-time coefficient: 0.547 hours per kilometer
- Longest modeled cumulative travel time: approximately 59 hours

The effective precipitation coefficient and travel-time coefficient are modeling parameters calibrated to the selected event. They are not direct measurements of physical water velocity.

## Project structure

```text
watershed-project/
├── data/
├── figures/
├── outputs/
├── R/
│   ├── 05_route_network.R
│   └── 06_create_animation.R
├── index.qmd
├── index.html
└── README.md
```

## Archived version

The project is archived on Zenodo and is available at:

https://doi.org/10.5281/zenodo.25590935