---
title: Configuration file 
layout: default
nav_order: 4
---

# Create your configuration file
{: .no_toc }

## Table of contents
{: .no_toc .text-delta }

1. TOC
{:toc}
---
Create a configuration file for your project using the structure provided in the example configs. The config file is split into options used for pre-processing (`pre`), verification (`verif`), visualisation/output (`post`), and scorecards (`scorecards`). A description of these options is given below. Note that paths specified should already exist on your system as the scripts typically do not assume permission to generate parent directories.

## Avoiding config file duplication!

Config files can obviously get quite long given the large number of options available (both required and optional). Frequently you will just want to change one or two options in a configuration file, and as such duplication of all of the other options is a pain. A convenient way of handling this is to use an "experiment" config file, just containing the options you want to change, which references a "base" config file which contains all of the options. If an option is not defined in your "experiment" config file, it will be inherited from the value set in the "base" config file. You can do this by using the `inherits` option as below:

```
$ cat experiment_config.yml
inherits: "base_config.yml"
verif:
  project_name: "new_project_name"
  fcst_model:
    - old_model
    - new_model
```

Note that the config file pointed to by `inherits` should exist in directory `config_files`.

## `pre` options

### `fcst_model`
Carry out the vfld to database conversion for these forecast models. Note that this can differ from `verif:fcst_model` (e.g. the forecast database may already exist for some models, and you may want to skip regenerating these).

```yaml
pre: 
  fcst_model:
    - model_A 
    - model_B
```

### `lead_time`
Which lead times to use when converting the vfld. Can differ from `verif:lead_time`. 

```yaml
pre:
  lead_time: seq(0,48,1)
```

### `lead_time_batch_size`
Divides lead_time in batches of a specific size for processing. This can help to avoid Out of memory problems.

```yaml
pre:
  lead_time_batch_size: 7
```

### `vfld_path`
Path to where the vfld files are stored (note that the full file names to be read are constructed from `pre:vfld_path` and `pre:vfld_template`). The vfld files for each `pre:fcst_model` should exist in this directory.

```yaml
pre:
  vfld_path: "/path/to/vfld"
```

### `vfld_by`
Interval (in hours) between cycles to be used when generating the database from vfld i.e. read vfld files from `start_date` to `end_date` in steps of `pre:vfld_by`. This can differ from `verif:by_step`.

```yaml
pre:
  vfld_by: "3h"
```

### `vfld_template`
The template used to construct the vfld file names. See `harpIO::show_file_templates`. For deterministic/ensemble experiments, the standard choices are `vfld` and `vfld_eps`. If different templates are to be used for different forecast models, then include a `pre:vfld_template` entry corresponding to each forecast model. Custom templates can also be created.

Standard:
```yaml
pre:
  vfld_template: 
    - "det"
```

Custom:
```yaml
pre:
  vfld_template: 
    - "{fcst_model}/{YYYY}/{MM}/vfld{fcst_model}{YYYY}{MM}{DD}{HH}{LDT2}"
```

### `fcst_format`
The output format of the forecast database (fctable or fcparquet). Default is `fctable` i.e. SQLITE.

```yaml
pre:
  fcst_format: "fcparquet"
```

### `vobs_path`
Path to where the vobs files are stored.

```yaml
pre:
  vobs_path: "/path/to/vobs"
```

### `vobs_by`
Interval (in hours) between the vobs files i.e. read vobs files from `start_date` to `end_date` in steps of `pre:vobs_by`.

```yaml
pre:
  vobs_by: "1h"
```

### `vobs_template`
The template used to construct the vobs file names. See `harpIO::show_file_templates`. The standard choice is "vobs". See `harpIO::read_obs`for more information. 

```yaml
pre:
  vobs_template: "{YYYY}/{MM}/vobs{YYYY}{MM}{DD}{HH}"
```

### `obs_format`
The output format of the observation database (obstable or obsparquet). Default is `obstable` i.e. SQLITE.

```yaml
pre:
  obs_format: "obsparquet"
```

### `custom_asl_path`
Path to a specific HARMONIE-AROME allsynop.list to use when converting the vfld data. If not specified, harp's default stationlist is used (`harpCore::station_list`).

```yaml
pre:
  custom_asl_path: "/path/to/allsynop.list"
```

### `members`
Which members to read for each ensemble. If only one option is set for members, it will be repeated for each `pre:fcst_model`. Set to NULL for a deterministic experiment. Note: this variable is different from `verif:members` as the two can differ in general.

For deterministic models:

```yaml
pre:
  members: 
    - NULL
```

For ensembles:

```yaml
pre:
  members:
    - seq(0,6)
```

### `lags`
How the ensemble members are lagged for each `pre:fcst_model`. For a given model, `pre:lags` should be the same length as `pre:members`. Include a list if the lags differ for each of the `pre:fcst_model`. Note: this variable is different from `verif:lags` as the notation used for each is different.

For deterministic models:
```yaml
pre:
  lags:
    - NULL
```

For an enemble where members 0-3 have 0h lag and 4-6 has 3h lag:
```yaml
pre:
  lags:
    - c(0,0,0,0,3,3,3)
```

### `params`
Which parameters to consider when generating the database from vfld. See `harpIO::show_harp_parameters` and `harpIO::harp_params` for recognised vfld parameters in harp. Set to NULL to convert everything found.

```yaml
pre:
  params:
    - T2m
    - Td2m
    - T
```

To convert everything found in the vfld:
```yaml
pre:
  params:
    - NULL 
```

### `correct_t2m`
Use the `correct_t2m` option in `harpIO::interpolate_opts`. Default is TRUE.

```yaml
pre:
  correct_t2m: TRUE
```

### `keep_uncort2m`
Use the `keep_model_t2m` option in `harpIO::interpolate_opts`. Default is FALSE.

```yaml
pre:
  keep_uncort2m: FALSE
```

## `verif` options

### `project_name` 
A descriptive name for the verification project. This is the same as the the project name variable PROJECT in monitor’s configuration file `scr/Env_exp`. 

```yaml
verif:
  project_name: "TEST"
```

### `fcst_model`
The names of the forecast models to consider.

```yaml
verif:
  fcst_model:
    - model_A
    - model_B
```

### `fcst_ref_model` 
If this variable is set then the stations which exist in this model will be read and only these stations will be considered when reading the other models in `verif:fcst_model`. This is useful for reducing read time instead of reading all possible stations in each model. Typically `verif:fcst_ref_model` would be the model with the smallest number of stations in your `verif:fcst_model`. If `verif:fcst_ref_model` is unset then the scripts will attempt to find the model with the fewest number of stations.

```yaml
verif:
  fcst_ref_model: "model_B"
```

### `lead_time`
Lead times to consider in the verification e.g. 0 to 48 in steps of 3 hours. `seq` and `c()` will be parsed and evaluated by R.

```yaml
verif:
  lead_time: seq(0,48,3)
```

### `lead_time_param`
If you want to use specific lead times for variables. Useful if you are verifying a list of surface and upper-air parameters, e.g. "T2m,T,Pmsl", or accumulated variables and want to change the lead times used without having to change the config. Use of "UA" to specify lead times for all upper-air variables.

E.g. use hours 0-24 in steps of 1 for upper-air variables and 6-24 in steps 6 for accumulated precipitation:

```yaml
verif:
  lead_time_param: 
    UA: seq(0,24,1) 
    AccPcp6h: seq(6, 24, 6)
```

### `lead_time_batch_size`
Divides lead_time in batches of a specific size for processing. This can help to avoid Out of memory problems. 

{: .note }
> This is an experimental feature and is not compatible with some functionalities of the scripts e.g. scores by valid hour.

```yaml
verif:
  lead_time_batch_size: 7
```

### lead_time_aux
Lead times to consider when computing the auxiliary scores. Defaults to seq(3,48,4).

```yaml
verif:
  lead_time_aux: seq(0,48,3)
```

### `by_step`
Interval (in hours) between cycles to be used for verification i.e. cycles considered are `start_date` to `end_date` in steps of `verif:by_step`.

```yaml
verif:
  by_step: "6h"
```

### `fcst_type`
Forecast type, either `det` or `eps`. 

```yaml
verif:
  fcst_type: "det"
```

### `domains`
What SID lists to verify (equivalent to SURFSELECTION/TEMPSELECTION in monitor, where the station lists are defined in scr/selection.pm). The choice "All" will use all stations available in the data. SID lists, either defined explicitly or based on a geographic area, can be defined in `fn_station_selection` (see [the documentation](https://harphub.github.io/oper-harp-verif/Station_selection.html) for more information). Alternatively you can select a single SID by using it's SID number as a domain.

All stations in your domain:

```yaml
verif:
  domains:
    -"All"
```

Some known lat-lon boxes:

```yaml
verif:
  domains: 
    - "IRL"
    - "IE_EN"
```

Verify domain "IRL" and a single station (SID=3953):

```yaml
verif:
  domains:
    - "IRL"
    - "3953"
```

### `domains_UA`
What SID lists to verify for upper-air parameters (following same convention as `verif:domains` above). This may be useful if you want to use only certain domains for upper-air verification e.g. a large region containing more radiosondes. If this option is missing or set to NULL then it will default to `verif:domains`.

To use "domains" for "domains_UA":
```yaml
verif:
  domains_UA: 
    - NULL
```

To verify surface parameters over multiple domains but upper-air parameters over one: 
```yaml
verif:
  domains: 
    - "IRL" 
    - "IE_EN"
  domains_UA: 
    - "IE_EN"
``` 

### `members`

What ensemble members to use in the verification for each `verif:fcst_model`. Set to `NULL` to use all the members available in each ensemble. Include a list here if the members to be used differ for each of the `verif:fcst_model`.

For a deterministic model or to read all memeber in an ensemble: 
```yaml
verif:
  members: 
    - NULL 
```

Specific members from different ensembles: 
```yaml
verif:
  members: 
    - c(1,2,3) 
    - c(4,5,6)
```

### `lags`
How to lag the ensemble members for each ensemble. Include a list if the lags differ for each of the `verif:fcst_model`. Set to “0h” for no lagging. The parent cycles for lagging are determined by the `start date`, `end date`, and `verif:by_step`. See `harpIO::read_point_forecast` for more information. 

For a deterministic model: 
```yaml
verif:
  lags: 
    - "0h"
```

For 3hr lagging in the first ensemble, no lagging in the second:
```yaml
verif:
  lags:
    - c("0h","3h") 
    - "0h"
```

### `shifts`
How to shift forecasts forwards/backards in time for each model. Include a list if the shifts differ for each of the `verif:fcst_model`. Set to NULL to do nothing (i.e. default behaviour, equivalent to shifting by zero hours). Use digits only, where the shift is assumed to be in hours. Positive values shift forward in time, negative values backwards. 

{: .note }
> Experimental and for deterministic models only!

Default:
```yaml
verif:
  shifts:
    - NULL
```

Do not shift first model, but shift second by 6h forward in time:
```yaml
verif:
  shifts: 
    - "0"
    - "6"
```

### `num_ref_members`
Number of reference members to use when computing fair scores for an ensemble (e.g. "Inf"). Not used for deterministic models. See `harpPoint::ens_verify` for more details.

```yaml
verif:
  num_ref_memebrs: "Inf"
```

### `ua_fcst_cycle`
For upper air variables, do you want to group by fcst_cycle? Either TRUE or FALSE (default).

```yaml:
verif:
  ua_fcst_cycle: FALSE
```

### `ua_restrict_vh`
For upper air variables, do you want to restrict to valid hours 00, 06, 12, and 18Z? Either TRUE (default) or FALSE.

```yaml
verif:
  ua_restrict_vh: TRUE
```

### `force_valid_thr` 
Set to TRUE if you really want threshold scores over valid times/hours. FALSE is generally sufficient.

```yaml
verif:
  force_valid_thr: FALSE
```

### `lt_split` 
Set to TRUE if you want to split the auxiliary scores (e.g. scatterplots) into "short" (<=24) and "long" (>24) leadtime ranges. Results using all leadtimes will always be generated 

```yaml
verif:
  lt_split: FALSE
```

### `skip_qc`
Skip all quality control checks on observations and forecasts. Useful for debugging. Default is FALSE i.e. run the quality control checks. 

```yaml:
verif:
  skip_qc: FALSE
```

### `fcst_path`
Path to the forecast database generated from the vfld (or otherwise). It is assumed that all forecast data lives under this directory; if this is not suitable for your case, omit fcst_path and instead specify the full paths explicitly for each model via the `verif:fcst_template` option. 

```yaml:
verif:
  fcst_path: "/path/to/FCTABLE"
```

### `fcst_template` 
What is the file template to use for the forecast databases. Follows the same logic as members/lags above. Should generally stick to the default file name conventions if possible. Defaults to `fctable`. This can also be used to explicitly list the full paths to the forecast databases for each model (omit the `verif:fcst_path` option in this case). 

```yaml:
verif:
  fcst_template: 
    - "fctable"
```

### `fcst_format`
The format of the forecast databases (fctable or fcparquet). Defaults to `fctable` i.e. SQLITE.

```yaml
verif:
  fcst_format: "fcparquet"
```

### `obs_path`
Path to the observation database.

```yaml
verif:
  obs_path: "/path/to/OBSTBALE"
```

### `obs_template`
What is the file template to use for the observations database. Should generally stick to the default file name conventions if possible. Defaults to `obstable`.

```yaml
verif:
  obs_template: "obstable"
```

### `obs_format`
The format of the observations database (obstable or obsparquet). Defaults to `obstable` i.e. SQLITE.

```yaml
verif:
  obs_format: "obsparquet"
```

### `verif_path`
A root directory where the rds verification files are stored. For a given project, these rds files will be located in `verif:verif_path`/`verif:project_name`.

```yaml
verif:
  verif_path: "/path/to/rds"
```

### `model_as_obs`
An extra set of options which indicates that you want to use a forecast model analysis as observations. This will read lead time=0 forecasts from the forecast database. An extra set of options are nested from `model_as_obs`, see below.

```yaml
verif:
  model_as_obs:
    model_as_obs_name: X 
    model_as_obs_path: X 
    model_as_obs_by: X 
    model_as_obs_tmpl: X
    ...
```

The extra options are:
- `model_as_obs_name`: The name of the forecast model to read as observations.
- `model_as_obs_path`: The path to the forecast database to read as observations.
- `model_as_obs_by`: The frequency interval to read the forecast database. Defaults to "1h". Not all analysis files are required to exist.
- `model_as_obs_tmpl`: The file template to use for the forcast database to read as observations.
- `model_as_obs_format`: The file format to sue for the forecast database to read as observations. Default is "fctable".

### `use_climatology`
An extra set of options which indicates that you want to add in a model climatology. The climatology should be a pre-computed database covering valid times over an entire year. An extra set of options are nested from `use_climatology`, see below.

```yaml
verif:
  use_climatology:
    climatology_name: X
    climatology_path: X
    ...
```

The extra options are:
- `climatology_name`: The name of the climatology in the database.
- `climatology_path`: The path to the climatology database. 
- `climatology_year`: The year which was used when saving the climatology database.
- `climatology_by`: The frequency of valid dates available in the climatology database e.g "3h" would mean valid dates at 00, 03, ..., 21Z every day.
- `climatology_tmpl`: The file template for the climatology database
- `climatology_format`: The file format for the climatology database (sqlite or parquet).
- `clim_in_plots`: Should the climatology be included in the plots?
- `ava_model`: What model to use as reference when computing the activity vs accuracy plot. Set to FALSE to not use this.
- `ava_acc_metric`: What metric to use for "accuracy" in the activity vs accuracy plot.

### `parallel_read` 

{: .note }
> Experimental! Use the `future` and `furrr` packages to allow for parallel reading of the forecast databases. Default is FALSE.

```yaml
verif:
  parallel_read: FALSE
```

### `parallel_read_c`

{: .note }
> Experimental! Number of workers to use for parallel_read.

```yaml
verif:
  parallel_read_c: 4
```

### `drop_any_na` 
The corresponding logical flag used by `harpIO::read_point_forecast` (see the help of that function for a description). Default is TRUE.

```yaml
verif:
  drop_any_na: FALSE
```

### `lt_grp_only`
Logical flag to only use `lead_time` as the time grouping variable. Default is FALSE.

```yaml
verif:
  lt_grp_only: FALSE
```

### `quant_range`
Quantile range used when computing the number of observations which fall within quantiles `[quant_range[1],quant_range[2]]` of the ensemble forecasts. Uses the `quantile_coverage` implementation in `verification/new_det_ens_scores.R` (see therein for details). Only relevant for ensemble models. Default is NULL i.e. this score is not computed by default.

Find % of obs falling within the 5-95th percentiles:
```yaml
verif:
  quant_range: c(0.05,0.95)
```
Find % of obs falling within the ensemble range:
```yaml
verif:
  quant_range: c(0,1)
```

## `post` options

### `plot_output`
A root directory indicating where to save the png files generated during the verification process. For a given project, the png files will be stored in `post:plot_output`/`verif:project_name`. Set to "default" to use `verif:verif_path`/archive.

```yaml
post:
  plot_output: "/path/to/png"
```

### `create_png`
Logical glag to indicate if png files should be generated. 

```yaml
post:
  create_png: TRUE
```

### `use_parallel`
Use parallel workers for png image generation. Requries the `future.apply` package.

```yaml
post:
  use_parallel: FALSE
```

### `use_parallel_c`
If `use_parallel=TRUE`, how many cores to use in parallel? Be conservative (e.g. 4) and do not expect linear scaling!

```yaml
post:
  use_parallel_c: 4
```

### `save_sidrds`
Flag to indicate if the verification object used for SID scores (i.e. maps) should be saved. May be useful for investigating issues with certain stations. Files will be store in `post:plot_output`/`verif:project_name`. Default is FALSE.

```yaml
post:
  save_sidrds: TRUE
```

### `mc_file`
A file used to assign colours to specifc models. Must exist under `visualization/ model_colours` if specifed. See the example therein for details. If this option is set then `post:cmap` is NOT used. If this option is not set then `post:cmap` is used.

```yaml
post:
  mc_file: "example.R"
```

### `cmap` 
What palette to use for the line plots. Choose from a palette in "RColorBrewer" or a function from the "pals" package e.g. "trubetskoy". Defaults to "Set2" from RColorBrewer if not specified. Note this is NOT used if `post:mc_file` is set!

```yaml
post:
  cmap: "trubetskoy"
```

### `cmap_hex`
What pallete to use for scatterplots. Choose from `paired` (RColorBrewer), `magma`, `viridis`, or a scico pallette (see `scico::scico_pallete_names`). Defaults to `magma`. 

```yaml
post:
  cmap_hex: "bukavu"
```

### `map_cbar_d`
Logcial flag to indicate if a discrete colourbar (with fixed breaks and bounds) should be used in the station map plots as opposed to a continuous one where the bounds change depending on the data. Defaults to `FALSE`.

```yaml
post:
  map_cbar_discrete: TRUE
```

### `min_thr_cases`

When plotting threshold scores, remove threshold values where the number of observed cases is less than this value. Default is 20. Has no effect if `min_thr_cases` is larger than the maximum number of observed cases over all thresholds.

```yaml
post:
  min_thr_cases: 100
```

### `min_ua_lt_cases`

When plotting upper-air pressure levels as a function of lead time, remove values where the number of cases is less than this value. Default is 100. Has no effect if `min_ua_lt_cases` is larger than the maximum number of cases over all lead times for a given pressure level.

```yaml
post:
  min_ua_lt_cases: 100
```

## `scorecards` options

### `create_scrd` 
Logical switch to produce scorecard data, save the data, and plot the scorecard.

```yaml
scorecards:
  create_scrd: TRUE
```

### `ref_model`
The reference model for the scorecards. All models found in the data will be compared to this ref_model. 

```yaml
scorecards:
  ref_model: "old_model"
```

### `parameters`
Which parameters to plot in the scorecards (parameters appear as ordered here). For upper-air variables, if variable “X” is included in the verification, then you can include individual pressure levels in the scorecard plots by using “X750”, etc. 

```yaml
scorecards:
  parameters:
    - T2m
    - Td2m 
    - T925 
    - T700
```

### `scores`
Which of the deterministic or ensemble summary scores to plot in the scorecard. These appear from left to right in the scorecard. 

Deterministic:

```yaml:
scorecards:
  scores:
    - "bias"
    - "rmse"
```

Ensemble:

```yaml:
scorecards:
  scores: 
    - "mean_bias"
    - "spread"
```

### `domains`
Construct scorecards for these domains only (provided they exist in `verif:domains` or `verif:domains_UA`).

```yaml
scorecards:
  domains: 
    - "All"
```

### `pooled_by`
How to pool the data for bootstrapping. See `harpPoint:bootstrap_verify` for more details.

```yaml
scorecards:
  pooled_by: fcst_dttm
```

### `numboot`
Number of bootstrap replicates. See `harpPoint:bootstrap_verify` for more details. Should be “large”. 

```yaml
scorecards:
  numboot: 1000
```

### `parallel`
Use parallel processing when performing the bootstrapping.

```yaml
scorecards:
  parallel: FALSE
```

### `num_cores`
Number of cores to use if `parallel=TRUE`.

```yaml
scorecards:
  num_cores: 1
```

### `plot_signif`
As well as the scorecard, plot the actual score difference as a function of leadtime for each parameter and score (provided that `scorecards:create_scrd` is `TRUE`). Statistical significance of the score difference is also indicated. Uses `fn_plot_signif_diff.R`.

```yaml
scorecards:
  plot_signif: TRUE
```
