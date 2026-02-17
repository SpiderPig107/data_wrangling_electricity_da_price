# Project Title: Irish Energy Market Data Wrangling (Hourly Price, Demand and Wind), 2018 - 2025

**Project Overview** 

This script cleans and merges seven years of Irish grid data with wholesale electricity prices. It transforms raw, 15-minute interval Excel files and price CSVs into a single, analysis-ready hourly time series.

**Source**

- Hourly wholesale price data from Ember: https://ember-energy.org/data/european-wholesale-electricity-price-data/

- EirGrid system data: https://www.eirgrid.ie/grid/system-and-renewable-data-reports

**Methodology**

Filtering: Isolated Republic of Ireland (IE) metrics from multi-region data.

Cleaning: Removed duplicate timestamps and handled 15-minute to hourly resampling.

Merging: Synchronised Generation, Demand, and Wind metrics with Spot Prices () via an inner join on the temporal index.

Output: A clean, zero-NA dataset spanning October 2018 to November 2025.
