# Package index

## Model estimation

Estimate mixed-frequency models and inspect their summaries.

- [`mf_model()`](https://marcburri.github.io/bridgr/reference/mf_model.md)
  [`bridge()`](https://marcburri.github.io/bridgr/reference/mf_model.md)
  : Estimate a Mixed-Frequency Model
- [`summary(`*`<mf_model>`*`)`](https://marcburri.github.io/bridgr/reference/summary.mf_model.md)
  : Summarize a Mixed-Frequency Model
- [`print(`*`<summary.mf_model>`*`)`](https://marcburri.github.io/bridgr/reference/print.summary.mf_model.md)
  : Print a Mixed-Frequency Model Summary
- [`aggregation_parameters()`](https://marcburri.github.io/bridgr/reference/aggregation_parameters.md)
  : Estimated Parametric Aggregation Parameters
- [`weights(`*`<mf_model>`*`)`](https://marcburri.github.io/bridgr/reference/weights.mf_model.md)
  : Aggregation Weights of a Mixed-Frequency Model

## Forecasting

Generate and convert forecasts from fitted models.

- [`forecast(`*`<mf_model>`*`)`](https://marcburri.github.io/bridgr/reference/forecast.mf_model.md)
  [`print(`*`<mf_model_forecast>`*`)`](https://marcburri.github.io/bridgr/reference/forecast.mf_model.md)
  : Forecast a Mixed-Frequency Model
- [`as.forecast()`](https://marcburri.github.io/bridgr/reference/as.forecast.md)
  : Coerce a Mixed-Frequency Forecast to a forecast Object

## Model information

Access model indicators, fitted values, and other model properties.

- [`coef(`*`<mf_model>`*`)`](https://marcburri.github.io/bridgr/reference/mf_model-accessors.md)
  [`confint(`*`<mf_model>`*`)`](https://marcburri.github.io/bridgr/reference/mf_model-accessors.md)
  [`formula(`*`<mf_model>`*`)`](https://marcburri.github.io/bridgr/reference/mf_model-accessors.md)
  [`nobs(`*`<mf_model>`*`)`](https://marcburri.github.io/bridgr/reference/mf_model-accessors.md)
  [`vcov(`*`<mf_model>`*`)`](https://marcburri.github.io/bridgr/reference/mf_model-accessors.md)
  [`fitted(`*`<mf_model>`*`)`](https://marcburri.github.io/bridgr/reference/mf_model-accessors.md)
  [`residuals(`*`<mf_model>`*`)`](https://marcburri.github.io/bridgr/reference/mf_model-accessors.md)
  [`model.frame(`*`<mf_model>`*`)`](https://marcburri.github.io/bridgr/reference/mf_model-accessors.md)
  [`variable.names(`*`<mf_model>`*`)`](https://marcburri.github.io/bridgr/reference/mf_model-accessors.md)
  [`print(`*`<mf_model>`*`)`](https://marcburri.github.io/bridgr/reference/mf_model-accessors.md)
  : Accessor Methods for Mixed-Frequency Models
- [`indicators()`](https://marcburri.github.io/bridgr/reference/indicators.md)
  : Indicator Names of a Mixed-Frequency Model

## Visualization

Plot models and forecasts with bridgr’s theme and color scales.

- [`plot(`*`<mf_model>`*`)`](https://marcburri.github.io/bridgr/reference/plot.mf_model.md)
  : Plot a Mixed-Frequency Model
- [`plot(`*`<mf_model_forecast>`*`)`](https://marcburri.github.io/bridgr/reference/plot.mf_model_forecast.md)
  [`autoplot(`*`<mf_model_forecast>`*`)`](https://marcburri.github.io/bridgr/reference/plot.mf_model_forecast.md)
  : Plot a Mixed-Frequency Forecast
- [`theme_bridgr()`](https://marcburri.github.io/bridgr/reference/theme_bridgr.md)
  [`colors_bridgr()`](https://marcburri.github.io/bridgr/reference/theme_bridgr.md)
  [`scale_color_bridgr()`](https://marcburri.github.io/bridgr/reference/theme_bridgr.md)
  [`scale_fill_bridgr()`](https://marcburri.github.io/bridgr/reference/theme_bridgr.md)
  : bridgr Plot Theme and Color Scales

## Example data

- [`gdp`](https://marcburri.github.io/bridgr/reference/gdp.md)
  [`baro`](https://marcburri.github.io/bridgr/reference/gdp.md)
  [`wea`](https://marcburri.github.io/bridgr/reference/gdp.md)
  [`fcurve`](https://marcburri.github.io/bridgr/reference/gdp.md) :
  Swiss Economic Indicators

## Re-exported functions

Functions re-exported from other packages.

- [`reexports`](https://marcburri.github.io/bridgr/reference/reexports.md)
  [`forecast`](https://marcburri.github.io/bridgr/reference/reexports.md)
  [`autoplot`](https://marcburri.github.io/bridgr/reference/reexports.md)
  : Objects exported from other packages
