# rivmatch()

Match named sampling points to nearby reference flowlines. Run `source("rivmatch.R")` from the repository root; sourcing does not run an example, query a web service, or read an external file. Requires R packages **sf** and **units**.

```r
snapped_points <- rivmatch(fish_points, nhd_lines, "GNIS_NAME", searchdist = 200)
```

The original four arguments still work. Numeric `searchdist` is in metres, irrespective of the input CRS; supply one radius for all points, one per row, or a length with units. Both objects need a defined CRS, but they can differ. `candidate_id` optionally names a stable unique ID column in the reference data. `ambiguity_m` defaults to 1 metre; two exact candidates whose distances differ by at most this threshold remain unsnapped.

Every candidate within a point's own radius is considered. Only an unambiguous exact name after case, punctuation and known abbreviation normalization is eligible to snap. A similar name can produce a `MAYBE` lead but never moves a point. Direction, size, fork/branch, and feature-type distinctions are preserved. Matching closed waterbody names does not establish that a site is a stream; filter reference features to your eligible hydrography in advance.

Output retains input row order and CRS, the legacy string `match` (`TRUE`, `MAYBE`, `FALSE`) and unit-bearing `distance_to_nearest` for the top-ranked name candidate, if any. `original_geometry` retains pre-snap geometry. New diagnostic columns show the candidate ID and name, similarity and reason, candidate count, and distance to the geometrically nearest candidate. Unnamed observations stay unsnapped. Inspect ambiguous and fuzzy leads before making any changes.

Run the synthetic example with `source("examples/rivmatch-example.R")`; run regression checks from the repository root with `Rscript tests/test-rivmatch.R`.

# est.month.mean()

The older temperature workflow (including its original input setup) is in `est.month.mean.R`, independent of `rivmatch.R`.

**Description:**

**est.month.mean()** is a function for taking an sf points object of instantaneous stream temperature readings and estimating the mean August temperature at those locations. It searches for USGS NWIS locations within a set 'searchdist' of each instantaneous reading and, if found, creates a mean August temperature estimate based on the relationship between the instantaneous and continuous locations' data. See https://github.com/niallgclancy/StreamTempConversion for proof-of-concept analysis.

**Arguments**

instantaneous_sf, searchdist
instantaneous_sf          simple features object for point data with the following column names (req'd): Month (integer), Day (integer), Year (integer), Time (military format), inst.temp (degrees celsius).
searchdist   distance (in units of sf object projection) to search for a USGS NWIS continuous stream temperature logger. 




## Note

If you are not familiar with the simple feature (sf) package, it is very easy to use. Shapefiles for both points and lines can easily be loaded into R as sf objects.
