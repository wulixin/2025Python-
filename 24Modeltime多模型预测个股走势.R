#################################################
#
#
#     modeltime单个个股的多模型走势预测
#
#################################################


library(xgboost)
library(tidymodels)
library(modeltime)
library(tidyverse)
library(lubridate)
library(timetk)

# This toggles plots from plotly (interactive) to ggplot (static)
interactive <- FALSE

str(china_stocks)

china_stocksdata<-china_stocks%>%
  unnest(stock.prices)%>%
  mutate(Time=as.numeric(today()-ymd(list_date)))

m750<-china_stocksdata%>%filter(name=="真兰仪表")


m750 %>%
  plot_time_series(desc(Date), Close, .interactive = interactive)
#m750$Date<-desc(m750$Date)

# Split Data 80/20
splits <- initial_time_split(m750, prop = 0.9)

#Model1  Auto ARIMA (Modeltime)
# Model 1: auto_arima ----
model_fit_arima_no_boost <- arima_reg() %>%
  set_engine(engine = "auto_arima") %>%
  fit(Close ~ Date, data = training(splits))

m750$trade_date
#Model 2: Boosted Auto ARIMA (Modeltime)
# Model 2: arima_boost ----
model_fit_arima_boosted <- arima_boost(
  min_n = 2,
  learn_rate = 0.015
) %>%
  set_engine(engine = "auto_arima_xgboost") %>%
  fit(Close ~ Date + as.numeric(Date) + factor(month(Date), ordered = F),data = training(splits))
#> frequency = 12 observations per 1 year
#Model 3: Exponential Smoothing (Modeltime)


# Model 3: ets ----
model_fit_ets <- exp_smoothing() %>%
  set_engine(engine = "ets") %>%
  fit(Close ~ Date, data = training(splits))

#Model 4: Prophet (Modeltime)

# Model 4: prophet ----
model_fit_prophet <- prophet_reg() %>%
  set_engine(engine = "prophet") %>%
  fit(Close ~ Date, data = training(splits))

#Model 5: Linear Regression (Parsnip)
# Model 5: lm ----
model_fit_lm <- linear_reg() %>%
  set_engine("lm") %>%
  fit(Close ~ Date + factor(month(Date), 
                                        ordered = FALSE),
      data = training(splits))


#########Model 6: MARS (Workflow)
# Model 6: earth ----
model_spec_mars <- mars(mode = "regression") %>%
  set_engine("earth") 

recipe_spec <- recipe(Close ~ Date, data = training(splits)) %>%
  step_date(Date, features = "month", ordinal = FALSE) %>%
  step_mutate(date_num = as.numeric(Date)) %>%
  step_normalize(date_num) %>%
  step_rm(Date)

wflw_fit_mars <- workflow() %>%
  add_recipe(recipe_spec) %>%
  add_model(model_spec_mars) %>%
  fit(training(splits))


###########Step 3 - Add fitted models to a Model Table.
models_tbl <- modeltime_table(
  model_fit_arima_no_boost,
  model_fit_arima_boosted,
  model_fit_ets,
  model_fit_prophet,
  model_fit_lm,
  wflw_fit_mars
)

models_tbl



###########Step 4 - Calibrate the model to a testing set.

calibration_tbl <- models_tbl %>%
  modeltime_calibrate(new_data = testing(splits))

calibration_tbl


calibration_tbl %>%
  modeltime_forecast(
    new_data    = testing(splits),
    actual_data = m750
  ) %>%
  plot_modeltime_forecast(
    .legend_max_width = 25, # For mobile screens
    .interactive      = interactive
  )


#############5B - Accuracy Metrics
#MAE - Mean absolute error, mae()
#MAPE - Mean absolute percentage error, mape()
#MASE - Mean absolute scaled error, mase()
#SMAPE - Symmetric mean absolute percentage error, smape()
#RMSE - Root mean squared error, rmse()
#RSQ - R-squared, rsq()


calibration_tbl %>%
  modeltime_accuracy() %>%
  table_modeltime_accuracy(
    .interactive = interactive
  )



refit_tbl <- calibration_tbl %>%
  modeltime_refit(data = m750)

refit_tbl %>%
  modeltime_forecast(h = "3 years", actual_data = m750) %>%
  plot_modeltime_forecast(
    .legend_max_width = 25, # For mobile screens
    .interactive      = interactive
  )


#Many more algorithms
#Ensembling
#Machine Learning
#Deep Learning
#Scalable Modeling: 10,000+ time series




