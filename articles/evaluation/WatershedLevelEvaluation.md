# Evaluation of watershed-level runoff against river gauge data

## Introduction

### Goal

The aim of this article is to provide an assessment of the predictive
performance of
[`spwb_land()`](https://emf-creaf.github.io/medfateland/reference/spwb_land.md)
and
[`growth_land()`](https://emf-creaf.github.io/medfateland/reference/spwb_land.md)
for the prediction of watershed outflow. To this aim, we simulate
hydrological processes in a set of benchmark watersheds and compare the
model predictions of watershed outflow against measurements obtained
using river gauges at watershed outlets. Simulations are performed after
calibrating watershed-level hydrological parameters with a subset of
observations. The vignette also includes estimates of computation time
for each watershed under different models and control parameters.

### Calibration and simulation

For each watershed, the following procedure has been conducted:

1.  Initial warm-up simulation with default parameters for a specified
    number of years, aimed to fill the aquifer and equilibrate soils.
2.  Calibration of watershed parameters for a specific period (warm-up +
    analysis) using a genetic algorithm and Kling–Gupta efficiency (KGE)
    or a combination of KGE and Nash-Sutcliffe Efficiency (NSE) (the
    later after log transformation) as optimization function.
    Calibration is conducted with the same function (either
    [`spwb_land()`](https://emf-creaf.github.io/medfateland/reference/spwb_land.md)
    or
    [`growth_land()`](https://emf-creaf.github.io/medfateland/reference/spwb_land.md)
    to be used in evaluation).
3.  Simulation with calibrated watershed parameters for the whole
    period, that includes both the calibration period and a later period
    used for independent evaluation.

Both in the calibration procedure and the final simulations with
calibrated parameters, the vegetation input has been aggregated into
size classes, for computational simplicity.

### Evaluation

For each watershed, simulation results are compared to observed
watershed outflow, differentiating between the period used for
calibration and a posterior period used for independent evaluation.

**Time series**

A comparison of observed vs. simulated (with
[`spwb_land()`](https://emf-creaf.github.io/medfateland/reference/spwb_land.md)
or
[`growth_land()`](https://emf-creaf.github.io/medfateland/reference/spwb_land.md))
time series is shown, at the daily and monthly scales.

**Goodness-of-fit statistics**

The following goodness of fit statistics are calculated using package
`hydroGOF`:

- Nash-Sutcliffe Efficiency (NSE): This coefficient is sensitive to
  extreme values and might yield sub-optimal results when the dataset
  contains large outliers.
- Kling–Gupta efficiency (KGE): Provides a decomposition of the
  Nash-Sutcliffe efficiency, which facilitates the analysis of the
  importance of different components (bias, correlation and
  variability).
- Index of agreement (d): Initially proposed by Willmott (1981) to
  overcome the drawbacks of the R2, such as the differences in observed
  and predicted means and variances (Legates and McCabe, 1999). d is
  also dimensionless and bounded between 0 and 1 and can be interpreted
  similarly to R2.
- Volumetric efficiency index (VE): Originally proposed by Criss and
  Winston (2008) to circumvent some of the NSE flaws. VE values are also
  bounded \[0, 1\] and represent the fraction of water delivered at the
  proper time.
- Root mean squared error (RMSE): The usual estimation of average model
  error (i.e. the square root of mean squared errors).

**Hydrological analysis**

The density distribution and percentiles of daily discharge are compared
between observations and predictions, for both the calibration and
evaluation periods.

## Calibration options

| medfateland_ver | medfate_ver | watershed | watershed_model | local_model | ga_metric | ga_population | ga_iterations | warmup_start | warmup_end | calibration_start | calibration_end |
|:---|:---|:---|:---|:---|:---|---:|---:|:---|:---|:---|:---|
| 3.0.1 | 5.2.1 | aiguadora | tetis | growth | kge | 31 | 20 | 2000-01-01 | 2001-12-31 | 2000-08-22 | 2010-08-22 |
| 3.0.1 | 5.2.1 | aiguadora | tetis | growth | kge_nse_log | 31 | 20 | 2000-01-01 | 2001-12-31 | 2000-08-22 | 2010-08-22 |
| 3.0.1 | 5.2.1 | aiguadora | tetis | spwb | kge | 31 | 20 | 2000-01-01 | 2001-12-31 | 2000-08-22 | 2010-08-22 |
| 3.0.1 | 5.2.1 | aiguadora | tetis | spwb | kge_nse_log | 31 | 20 | 2000-01-01 | 2001-12-31 | 2000-08-22 | 2010-08-22 |
| 3.0.1 | 5.2.1 | siurana | tetis | growth | kge | 31 | 20 | 2000-01-01 | 2001-12-31 | 2000-01-01 | 2009-12-31 |
| 3.0.1 | 5.2.1 | siurana | tetis | growth | kge_nse_log | 31 | 20 | 2000-01-01 | 2001-12-31 | 2000-01-01 | 2009-12-31 |
| 3.0.1 | 5.2.1 | siurana | tetis | spwb | kge | 31 | 20 | 2000-01-01 | 2001-12-31 | 2000-01-01 | 2009-12-31 |
| 3.0.1 | 5.2.1 | siurana | tetis | spwb | kge_nse_log | 31 | 20 | 2000-01-01 | 2001-12-31 | 2000-01-01 | 2009-12-31 |

## Calibrated watershed parameters

The following table contains the period of calibration and the set of
TETIS parameters resulting from calibration exercises with either
[`spwb_land()`](https://emf-creaf.github.io/medfateland/reference/spwb_land.md)
or
[`growth_land()`](https://emf-creaf.github.io/medfateland/reference/spwb_land.md):

| medfateland | medfate | watershed | model | local_model | ga_metric | R_localflow | R_interflow | n_interflow | R_baseflow | n_baseflow | deep_aquifer_loss | n_manning |
|:---|:---|:---|:---|:---|:---|---:|---:|---:|---:|---:|---:|---:|
| 3.0.1 | 5.2.1 | aiguadora | tetis | growth | kge | 0.4918287 | 4.895309 | 0.2528567 | 1.812842 | 1.4852713 | 3.7181725 | 0.0569373 |
| 3.0.1 | 5.2.1 | aiguadora | tetis | growth | kge_nse_log | 4.8219200 | 6.748715 | 0.1833258 | 1.569945 | 1.5158306 | 2.5391960 | 0.0633430 |
| 3.0.1 | 5.2.1 | aiguadora | tetis | spwb | kge | 0.4344998 | 4.184316 | 0.2261675 | 2.468155 | 1.3601384 | 3.0916237 | 0.0535287 |
| 3.0.1 | 5.2.1 | aiguadora | tetis | spwb | kge_nse_log | 0.8696372 | 3.816396 | 0.1213282 | 3.021543 | 0.9098548 | 3.4863936 | 0.0603164 |
| 3.0.1 | 5.2.1 | siurana | tetis | growth | kge | 1.5131640 | 3.535607 | 0.0198818 | 1.716381 | 1.2639145 | 1.6271475 | 0.0607637 |
| 3.0.1 | 5.2.1 | siurana | tetis | growth | kge_nse_log | 0.5988175 | 3.359291 | 0.0515161 | 4.277423 | 0.6675775 | 1.6488784 | 0.0700929 |
| 3.0.1 | 5.2.1 | siurana | tetis | spwb | kge | 0.4100967 | 3.022368 | 0.0234764 | 0.544885 | 1.4218110 | 1.1660104 | 0.0800557 |
| 3.0.1 | 5.2.1 | siurana | tetis | spwb | kge_nse_log | 0.6658823 | 1.552805 | 0.0150257 | 1.583283 | 0.4028180 | 0.6068048 | 0.0631002 |

## Evaluation results

### AIGUADORA watershed with TETIS and versions 3.0.1/5.2.1

#### Goodness-of-fit

*Daily*

| Period | Local.model | ga_metric | n | NSE | KGE | NSE_log | R2 | r | RMSE | PBIAS |
|:---|:---|:---|---:|---:|---:|---:|---:|---:|---:|---:|
| Calibration | spwb | kge | 2535 | 0.5746716 | 0.7886580 | 0.4911637 | 0.6470193 | 0.8043751 | 0.5008897 | 3.3841269 |
| Calibration | spwb | kge_nse_log | 2535 | 0.5438472 | 0.7611773 | 0.6333175 | 0.6365866 | 0.7978638 | 0.5066245 | 8.0985383 |
| Evaluation | spwb | kge | 1815 | 0.2613311 | 0.4009175 | -0.1128927 | 0.3469570 | 0.5890305 | 0.8083706 | -33.3629216 |
| Evaluation | spwb | kge_nse_log | 1815 | 0.2332996 | 0.3889623 | -0.1033944 | 0.3178340 | 0.5637677 | 0.8259856 | -32.1225867 |
| Calibration | growth | kge | 2535 | 0.5527110 | 0.7818161 | 0.4478088 | 0.6173368 | 0.7857079 | 0.5297717 | -0.9775232 |
| Calibration | growth | kge_nse_log | 2535 | 0.4089140 | 0.7142903 | 0.5747191 | 0.5556327 | 0.7454077 | 0.5613124 | -1.9474802 |
| Evaluation | growth | kge | 1815 | 0.2506020 | 0.3631623 | -0.0707030 | 0.3419938 | 0.5848024 | 0.8567742 | -36.4899696 |
| Evaluation | growth | kge_nse_log | 1815 | 0.2726843 | 0.3744939 | 0.0289922 | 0.3737592 | 0.6113585 | 0.8357039 | -38.0092304 |

*Monthly*

| Period | Local.model | ga_metric | n | NSE | KGE | NSE_log | R2 | r | RMSE | PBIAS |
|:---|:---|:---|---:|---:|---:|---:|---:|---:|---:|---:|
| Calibration | spwb | kge | 94 | 0.5968724 | 0.7603315 | 0.4952149 | 0.7110413 | 0.8432327 | 0.2850280 | 1.381288 |
| Calibration | spwb | kge_nse_log | 94 | 0.5273158 | 0.6878978 | 0.6534997 | 0.7089803 | 0.8420097 | 0.2885186 | 5.676401 |
| Evaluation | spwb | kge | 60 | 0.2041431 | 0.5497726 | -0.1024165 | 0.5015179 | 0.7081793 | 0.4484212 | -33.618429 |
| Evaluation | spwb | kge_nse_log | 60 | 0.1054915 | 0.5416052 | -0.1135309 | 0.4575521 | 0.6764260 | 0.4466472 | -32.461276 |
| Calibration | growth | kge | 94 | 0.5721163 | 0.7759264 | 0.4200522 | 0.6689999 | 0.8179242 | 0.3074932 | -2.784646 |
| Calibration | growth | kge_nse_log | 94 | 0.5913197 | 0.7921622 | 0.5908053 | 0.6690393 | 0.8179482 | 0.3097090 | -3.456355 |
| Evaluation | growth | kge | 60 | 0.1729461 | 0.4998214 | -0.1345922 | 0.4770211 | 0.6906671 | 0.4959062 | -36.719494 |
| Evaluation | growth | kge_nse_log | 60 | 0.2213095 | 0.4788176 | 0.0116420 | 0.4994634 | 0.7067272 | 0.5172341 | -38.153599 |

#### Time series

*Daily*

![](WatershedLevelEvaluation_files/figure-html/unnamed-chunk-14-1.png)

*Daily (sqrt transform)*

![](WatershedLevelEvaluation_files/figure-html/unnamed-chunk-15-1.png)

*Monthly*

![](WatershedLevelEvaluation_files/figure-html/unnamed-chunk-16-1.png)

#### Hydrological analysis (daily scale)

*Density distribution*

![](WatershedLevelEvaluation_files/figure-html/unnamed-chunk-18-1.png)

*Percentiles (calibration period)*

|       |    Obs | spwb.kge. | spwb.kge_nse_log. | growth.kge. | growth.kge_nse_log. |
|:------|-------:|----------:|------------------:|------------:|--------------------:|
| 0.1%  | 0.0300 |   0.02936 |           0.00654 |     0.02866 |             0.02799 |
| 1%    | 0.0300 |   0.04319 |           0.02406 |     0.05113 |             0.04003 |
| 5%    | 0.0500 |   0.08478 |           0.04281 |     0.07903 |             0.05496 |
| 10%   | 0.0600 |   0.10782 |           0.06640 |     0.10714 |             0.06889 |
| 15%   | 0.0800 |   0.13283 |           0.08921 |     0.13261 |             0.08817 |
| 25%   | 0.1000 |   0.17988 |           0.15833 |     0.16795 |             0.14312 |
| 50%   | 0.2600 |   0.29049 |           0.32989 |     0.29528 |             0.34961 |
| 75%   | 0.5700 |   0.59629 |           0.55443 |     0.65597 |             0.64653 |
| 85%   | 0.9300 |   0.90723 |           0.83009 |     0.99572 |             0.99510 |
| 90%   | 1.2400 |   1.17756 |           1.08845 |     1.25851 |             1.32737 |
| 95%   | 1.8500 |   1.72774 |           1.65637 |     1.85477 |             1.95481 |
| 99%   | 3.7998 |   3.50482 |           3.62244 |     3.49597 |             3.57981 |
| 99.9% | 8.6532 |   8.08570 |           7.74057 |     7.80147 |             6.38110 |

*Percentiles (evaluation period)*

|       |     Obs | spwb.kge. | spwb.kge_nse_log. | growth.kge. | growth.kge_nse_log. |
|:------|--------:|----------:|------------------:|------------:|--------------------:|
| 0.1%  | 0.04000 |   0.07506 |           0.04686 |     0.05456 |             0.05550 |
| 1%    | 0.06000 |   0.08715 |           0.06532 |     0.07626 |             0.07501 |
| 5%    | 0.07000 |   0.13231 |           0.10065 |     0.11749 |             0.09744 |
| 10%   | 0.09000 |   0.16835 |           0.13158 |     0.14759 |             0.11949 |
| 15%   | 0.10000 |   0.19477 |           0.17085 |     0.17178 |             0.13871 |
| 25%   | 0.13000 |   0.23777 |           0.25346 |     0.21276 |             0.19895 |
| 50%   | 0.27000 |   0.38236 |           0.41063 |     0.38872 |             0.43625 |
| 75%   | 0.54000 |   0.72940 |           0.64935 |     0.79534 |             0.77077 |
| 85%   | 0.85000 |   1.05451 |           0.96380 |     1.14805 |             1.15473 |
| 90%   | 1.17000 |   1.35403 |           1.26024 |     1.47643 |             1.52437 |
| 95%   | 1.76600 |   2.02022 |           1.94354 |     2.18099 |             2.39369 |
| 99%   | 3.36160 |   4.47462 |           4.59537 |     4.69310 |             4.42269 |
| 99.9% | 5.15324 |   8.50325 |           8.83557 |     8.42303 |             8.03447 |

### SIURANA watershed with TETIS and versions 3.0.1/5.2.1

#### Goodness-of-fit

*Daily*

| Period | Local.model | ga_metric | n | NSE | KGE | NSE_log | R2 | r | RMSE | PBIAS |
|:---|:---|:---|---:|---:|---:|---:|---:|---:|---:|---:|
| Calibration | spwb | kge | 3653 | 0.5025024 | 0.7422347 | 0.1742384 | 0.5564753 | 0.7459727 | 0.4033396 | 3.782575 |
| Calibration | spwb | kge_nse_log | 3653 | 0.4092353 | 0.7074986 | 0.2456042 | 0.5428522 | 0.7367851 | 0.3903586 | -7.764815 |
| Evaluation | spwb | kge | 4018 | 0.5014051 | 0.4601030 | 0.4477983 | 0.5471600 | 0.7397027 | 0.7748673 | -46.324890 |
| Evaluation | spwb | kge_nse_log | 4018 | 0.4766419 | 0.4380344 | -0.2902711 | 0.5889902 | 0.7674570 | 0.6878808 | -50.971728 |
| Calibration | growth | kge | 3653 | 0.4551864 | 0.7278300 | 0.3040567 | 0.5406628 | 0.7352977 | 0.4019465 | -5.725494 |
| Calibration | growth | kge_nse_log | 3653 | 0.4138136 | 0.7182820 | 0.2280449 | 0.5362169 | 0.7322683 | 0.3957619 | -3.107733 |
| Evaluation | growth | kge | 4018 | 0.4956789 | 0.4507825 | 0.2404045 | 0.5788622 | 0.7608299 | 0.7091465 | -49.436864 |
| Evaluation | growth | kge_nse_log | 4018 | 0.3807143 | 0.4566062 | -0.2094568 | 0.5197178 | 0.7209146 | 0.7381985 | -46.262355 |

*Monthly*

| Period | Local.model | ga_metric | n | NSE | KGE | NSE_log | R2 | r | RMSE | PBIAS |
|:---|:---|:---|---:|---:|---:|---:|---:|---:|---:|---:|
| Calibration | spwb | kge | 120 | 0.9057766 | 0.8567068 | 0.3819776 | 0.9137610 | 0.9559085 | 0.0944517 | 3.712426 |
| Calibration | spwb | kge_nse_log | 120 | 0.8945675 | 0.8749342 | 0.6914340 | 0.8979462 | 0.9476002 | 0.0946765 | -7.734742 |
| Evaluation | spwb | kge | 132 | 0.5947680 | 0.4030462 | 0.5582337 | 0.7297486 | 0.8542532 | 0.3095113 | -46.459785 |
| Evaluation | spwb | kge_nse_log | 132 | 0.5467300 | 0.3934199 | 0.1081966 | 0.7295093 | 0.8541132 | 0.3028183 | -51.108180 |
| Calibration | growth | kge | 120 | 0.8898867 | 0.8449339 | 0.4932621 | 0.8976848 | 0.9474623 | 0.1024443 | -5.755955 |
| Calibration | growth | kge_nse_log | 120 | 0.8867372 | 0.9227772 | 0.7451905 | 0.8874171 | 0.9420282 | 0.0937877 | -3.075666 |
| Evaluation | growth | kge | 132 | 0.5126178 | 0.3831072 | 0.3742131 | 0.6628334 | 0.8141458 | 0.3251487 | -49.577897 |
| Evaluation | growth | kge_nse_log | 132 | 0.5656499 | 0.4551979 | 0.1537441 | 0.7002783 | 0.8368263 | 0.2739450 | -46.402403 |

#### Time series

*Daily*

![](WatershedLevelEvaluation_files/figure-html/unnamed-chunk-36-1.png)

*Daily (sqrt transform)*

![](WatershedLevelEvaluation_files/figure-html/unnamed-chunk-37-1.png)

*Monthly*

![](WatershedLevelEvaluation_files/figure-html/unnamed-chunk-38-1.png)

#### Hydrological analysis (daily scale)

*Density distribution*

![](WatershedLevelEvaluation_files/figure-html/unnamed-chunk-40-1.png)

*Percentiles (calibration period)*

|       |     Obs | spwb.kge. | spwb.kge_nse_log. | growth.kge. | growth.kge_nse_log. |
|:------|--------:|----------:|------------------:|------------:|--------------------:|
| 0.1%  | 0.00000 |   0.00000 |           0.00183 |     0.00000 |             0.00064 |
| 1%    | 0.00000 |   0.00000 |           0.00243 |     0.00000 |             0.00198 |
| 5%    | 0.00000 |   0.00000 |           0.00390 |     0.00000 |             0.00646 |
| 10%   | 0.00137 |   0.00000 |           0.00518 |     0.00000 |             0.00983 |
| 15%   | 0.01160 |   0.00000 |           0.00755 |     0.00000 |             0.01160 |
| 25%   | 0.02310 |   0.00000 |           0.01627 |     0.00177 |             0.01617 |
| 50%   | 0.05120 |   0.02179 |           0.05103 |     0.03865 |             0.04269 |
| 75%   | 0.12500 |   0.10082 |           0.16730 |     0.12892 |             0.13578 |
| 85%   | 0.21990 |   0.20508 |           0.26120 |     0.28612 |             0.21855 |
| 90%   | 0.32996 |   0.30770 |           0.36782 |     0.41926 |             0.33855 |
| 95%   | 0.67227 |   0.69148 |           0.69883 |     0.75557 |             0.65745 |
| 99%   | 2.06434 |   2.62466 |           2.49509 |     2.45735 |             2.61791 |
| 99.9% | 7.35764 |   7.07053 |           6.28001 |     7.57556 |             6.44912 |

*Percentiles (evaluation period)*

|       |     Obs | spwb.kge. | spwb.kge_nse_log. | growth.kge. | growth.kge_nse_log. |
|:------|--------:|----------:|------------------:|------------:|--------------------:|
| 0.1%  | 0.00000 |   0.00000 |           0.00633 |     0.00000 |             0.00679 |
| 1%    | 0.00000 |   0.00000 |           0.00881 |     0.00000 |             0.01340 |
| 5%    | 0.00000 |   0.00021 |           0.02300 |     0.00185 |             0.02133 |
| 10%   | 0.00731 |   0.00237 |           0.03340 |     0.00616 |             0.02787 |
| 15%   | 0.01500 |   0.00701 |           0.04213 |     0.01243 |             0.03273 |
| 25%   | 0.02500 |   0.02431 |           0.06478 |     0.03823 |             0.04924 |
| 50%   | 0.05050 |   0.06048 |           0.12122 |     0.09786 |             0.11998 |
| 75%   | 0.12000 |   0.23345 |           0.29521 |     0.31015 |             0.24250 |
| 85%   | 0.19241 |   0.40080 |           0.47754 |     0.50298 |             0.41853 |
| 90%   | 0.27199 |   0.63235 |           0.70107 |     0.72070 |             0.61766 |
| 95%   | 0.50707 |   1.28423 |           1.27297 |     1.29264 |             1.21657 |
| 99%   | 1.94395 |   4.77785 |           3.92549 |     3.74379 |             3.77179 |
| 99.9% | 9.93253 |  14.34004 |          13.05639 |    14.26009 |            12.04884 |
