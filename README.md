
<!-- README.md is generated from README.Rmd. Please edit that file -->

# Zoning for Autonomous Vehicles

When many drones serve the same area, how do you keep them from flying
into each other? This R package gives each drone its own zone, and
simulates the traffic to see what that costs compared with letting every
drone fly anywhere.

**In the simulations, zones kept the drones apart. When requests could
wait in line, they also answered them much faster.**

It was made as a 9th semester project in Mathematics-Economics at
Aalborg University in 2021-2022.

## Results

The experiment simulated 15 drones in 40 areas with 100 places that send
requests. Each number is the average over the 40 areas.

| When all drones are busy | Flight   | Average response time | Requests not served | Closest two drones came |
|:-------------------------|:---------|:----------------------|:--------------------|:------------------------|
| Requests wait in line    | Zones    | 5 minutes             | 4%                  | 1.06                    |
| Requests wait in line    | Anywhere | 94 minutes            | 78%                 | 0.00                    |
| Requests are turned away | Zones    | 6 seconds             | 42%                 | 1.16                    |
| Requests are turned away | Anywhere | 38 seconds            | 77%                 | 0.00                    |

Distances are in the units of the map, which is 20 by 20. Without zones,
two drones ended up in practically the same spot in almost every area.
The experiment also tried limits on how far a drone may fly from its
base, and three ways of placing the bases. See `experiment_results()`
for all of it.

## Installation

``` r
# install.packages("remotes")
remotes::install_github("Rosenkrands/zav")
```

## How it works

**1. Make an area.** Each point sends requests at its own rate.

``` r
library(zav)
set.seed(1)

instance <- generate_2d_instance(no_of_points = 100)
plot_point(instance)
```

<img src="man/figures/README-area-1.png" width="70%" />

**2. Place the bases and draw the zones.** Weighted k-means puts the
bases close to the busiest points.

``` r
solution <- solve_wkmeans(instance, no_of_centers = 5, type = "flexclust", nrep = 1000)
plot_bases(solution = solution)
```

<img src="man/figures/README-zones-1.png" width="70%" />

There is also a genetic algorithm, `solve_ga()`, which can maximise the
distance between zones instead.

**3. Simulate the drones** and follow the distance between each pair of
them.

``` r
result <- simulation(solution, flight = "zoned", queue = TRUE, LOS = 600)
```

<img src="man/figures/README-distances-1.png" width="100%" />

## Good to know

The experiment used another implementation of weighted k-means,
`type = "swkm"`. It needs the [SWKM](https://github.com/cuhklinlab/SWKM)
package and can hang on recent versions of R, so the example uses
`"flexclust"`.

Related projects:
[sar-path-planning](https://github.com/Rosenkrands/sar-path-planning)
plans search and rescue routes, and
[dz](https://github.com/Rosenkrands/dz) plans routes in zones that take
surprises into account.

## License

[MIT](LICENSE.md)
