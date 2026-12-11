# Battery-thermal-runaway-prediction

This study used experimental accelerating rate calorimetry (ARC) data to evaluate explainable
machine learning forecasts of lithium-ion battery temperature and apparatus pressure at 5, 15, and
30 min. The evaluation used chronological validation, held-out testing, benchmark comparisons,
uncertainty analysis, and feature attribution. On the validation set, reductions in root mean squared
error (RMSE) relative to the stronger of the two simple benchmarks ranged from 3.39 to 26.85%.
At the 5-min forecast horizon, trend-residual XGBoost and LightGBM achieved held-out RMSEs
of 0.6055 ◦C and 0.0320 bar for temperature and pressure, respectively. At 5 min, the selected
temperature model reduced held-out RMSE by 56.44% relative to persistence. Across all three
held-out horizons, causal trend yielded the lowest temperature RMSE and persistence yielded
the lowest pressure RMSE in comparisons with the validation-selected models. None of the six
rapid-rise detectors qualified, and empirical prediction-band coverage fell below the nominal 90%
target. Shapley additive explanations (SHAP) of the 15-min tuned XGBoost models identified recent
sensor rates and derived features as influential predictors. These single-experiment results support
further investigation of short-horizon thermal monitoring for battery-powered mining equipment.
Operational use would require independent validation, more reliable prediction intervals, and a
qualified rapid-rise detector
