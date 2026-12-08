---
title: Troubleshooting
layout: default
nav_order: 8
---

# Troubleshooting
{: .no_toc }

## Table of contents
{: .no_toc .text-delta }

1. TOC
{:toc}
---

## Forecast and observations units are not compatible

You may need to adjust the scaling applied to your models and observations via the [set_params.R](https://harphub.github.io/oper-harp-verif/Point_verif_and_visualisation.html#set_paramsr) file.

{: .note }
> It is advisable to apply forecast/observations scaling to ensure consistent units instead of forcing the forecast and observation join (via `harpCore::join_to_fcst`).

## Warning message about `readLines(file, warn = readLines.warn)`

This has no material impact and is just due to the fact that there is no carriage return after the entry in your config file. To get rid fo this error, ensure there is a empty line at the end of your config file.

## How do I change the line colours for my forecast models

See the documentation for [mc_file](https://harphub.github.io/oper-harp-verif/Config_file.html#mc_file). 

## EPS results are not displaying in the harpVis app

If you see a dropdown menu titled `num_cases_forecasted`, it may be due to [this issue in harpPoint](https://github.com/harphub/harpPoint/pull/65). Try updating your version of harpPoint and recreating the rds files such that the column name is corrected.

## Scorecard generation is turned on in the config but were not produced

At the moment scorecards are only generated if you are verifying more than one parameter. Please ensure this is the case. If you have a need for a single parameter scorecard, please raise an issue.
