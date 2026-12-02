# oper-harp-verif

A set of R scripts to carry out point verification using the [harp](https://harphub.github.io/harp/) package. These scripts are generally just wrappers in R to harp functions and are designed to carry out the full RRJVSP (Read forecasts, Read obs, Join, Verify, Save, and Plot) workflow.

The scripts require vfld and vobs data (e.g. from a HARMONIE-AROME experiment), or the equivalent forecast and observation databases, as input, and can perform the following tasks:
- Conversion of vfld/vobs data to sqlite or parquet databases.
- Point verification of deterministic or ensemble forecasts over multiple groups, producing verification rds files which can be visualised using ``harpVis::shiny_plot_point_verif``.
- Plotting a set of standard verification scores, producing png files which can be visualised using the local shiny app provided in this repo.
- Scorecard generation.
- Extraction of point data from grib/ICM files.

Please see the [documentation](https://harphub.github.io/oper-harp-verif/) for details on how to run the point verification workflow. Note that the scripts largely follow the methodology outlined in the harp [2022](https://harphub.github.io/harp-training-2022/index.html) and [2024](https://harphub.github.io/harp_training_2024/) training courses, to which users are referred to for background information. 

