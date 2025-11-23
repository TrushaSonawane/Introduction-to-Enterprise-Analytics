# Import required libraries
import pandas as pd
import numpy as np
import matplotlib.pyplot as plt
from statsmodels.tsa.holtwinters import ExponentialSmoothing
from sklearn.metrics import mean_absolute_percentage_error
from sklearn.linear_model import LinearRegression
from statsmodels.graphics.tsaplots import plot_acf
from statsmodels.graphics.gofplots import qqplot
from scipy.stats import shapiro

# Load the dataset
file_path = "ALY6050_Module3Project_Data.xlsx"
stock_data = pd.read_excel(file_path, sheet_name=0)

# Convert Date column to datetime format
stock_data['Date'] = pd.to_datetime(stock_data['Date'])

# Remove missing values
stock_data.dropna(inplace=True)

# Summary statistics of the data
print(stock_data.describe())

# Visualizing AAPL and HON stock prices
plt.figure(figsize=(12, 6))
plt.plot(stock_data['Date'], stock_data['AAPL (Apple Inc) / $'], label='Apple Inc. (AAPL)')
plt.plot(stock_data['Date'], stock_data['HON (Honeywell Inc)  /  $'], label='Honeywell International Inc. (HON)')
plt.title('Stock Price Trends: Apple Inc. vs Honeywell')
plt.xlabel('Date')
plt.ylabel('Stock Price')
plt.legend()
plt.show()

# ---------------------------
# EXPONENTIAL SMOOTHING FORECASTING
# ---------------------------
# Define smoothing factors
alpha_values = [0.15, 0.35, 0.55, 0.75]

# Function to apply exponential smoothing and calculate MAPE
def exp_smooth_forecast(stock_prices, alpha):
    model = ExponentialSmoothing(stock_prices, trend=None, seasonal=None, initialization_method="estimated")
    fit = model.fit(smoothing_level=alpha)
    forecast_value = fit.forecast(steps=1)  # Forecast next day (period 253)
    
    # Calculate Mean Absolute Percentage Error (MAPE)
    fitted_values = fit.fittedvalues
    actual_values = stock_prices[:len(fitted_values)]
    MAPE = mean_absolute_percentage_error(actual_values, fitted_values) * 100
    
    return forecast_value, MAPE

# Apply the function for AAPL and HON stocks
aapl_results = [exp_smooth_forecast(stock_data['AAPL (Apple Inc) / $'], a) for a in alpha_values]
hon_results = [exp_smooth_forecast(stock_data['HON (Honeywell Inc)  /  $'], a) for a in alpha_values]

# Convert results to a DataFrame
aapl_forecasts = pd.DataFrame({
    'Alpha': alpha_values,
    'Forecast': [result[0].values[0] for result in aapl_results],
    'MAPE': [result[1] for result in aapl_results]
})

hon_forecasts = pd.DataFrame({
    'Alpha': alpha_values,
    'Forecast': [result[0].values[0] for result in hon_results],
    'MAPE': [result[1] for result in hon_results]
})

# Find the best alpha (lowest MAPE)
best_aapl_alpha = aapl_forecasts.loc[aapl_forecasts['MAPE'].idxmin(), 'Alpha']
best_hon_alpha = hon_forecasts.loc[hon_forecasts['MAPE'].idxmin(), 'Alpha']

# Display results
print("Apple Inc. (AAPL) Forecasts & MAPE:")
print(aapl_forecasts)
print(f"Best Alpha for AAPL: {best_aapl_alpha}")

print("Honeywell (HON) Forecasts & MAPE:")
print(hon_forecasts)
print(f"Best Alpha for HON: {best_hon_alpha}")

# ---------------------------
# 3-PERIOD WEIGHTED MOVING AVERAGE (WMA)
# ---------------------------
def weighted_moving_average(prices):
    n = len(prices)
    WMA = np.zeros(n)
    
    # Apply weighted moving average formula
    for i in range(2, n):
        WMA[i] = 0.5 * prices[i] + 0.3 * prices[i-1] + 0.2 * prices[i-2]
    
    return WMA

# Compute WMA for AAPL and HON
stock_data['WMA_AAPL'] = weighted_moving_average(stock_data['AAPL (Apple Inc) / $'])
stock_data['WMA_HON'] = weighted_moving_average(stock_data['HON (Honeywell Inc)  /  $'])

# Plot Weighted Moving Averages
plt.figure(figsize=(12, 6))
plt.plot(stock_data['Date'], stock_data['AAPL (Apple Inc) / $'], label='Actual AAPL')
plt.plot(stock_data['Date'], stock_data['WMA_AAPL'], label='WMA AAPL')
plt.title('3-Period Weighted Moving Average for AAPL')
plt.xlabel('Date')
plt.ylabel('Stock Price')
plt.legend()
plt.show()

plt.figure(figsize=(12, 6))
plt.plot(stock_data['Date'], stock_data['HON (Honeywell Inc)  /  $'], label='Actual HON')
plt.plot(stock_data['Date'], stock_data['WMA_HON'], label='WMA HON')
plt.title('3-Period Weighted Moving Average for HON')
plt.xlabel('Date')
plt.ylabel('Stock Price')
plt.legend()
plt.show()

# ---------------------------
# LINEAR TREND FORECASTING (PERIODS 101-257)
# ---------------------------
def linear_forecast(prices):
    periods = np.arange(101, 258)  # Forecast periods
    base_value = prices[100]  # Observed value at period 101
    slope = (prices[99] - prices[0]) / 99  # Trend slope
    
    # Compute forecasts using linear trend equation
    forecast_values = base_value + slope * (periods - 101)
    return forecast_values

# Compute Linear Forecasts for AAPL and HON
forecast_aapl = linear_forecast(stock_data['AAPL (Apple Inc) / $'])
forecast_hon = linear_forecast(stock_data['HON (Honeywell Inc)  /  $'])

# Create DataFrame for Forecasts
forecast_data = pd.DataFrame({
    'Period': np.arange(101, 258),
    'AAPL_Forecast': forecast_aapl,
    'HON_Forecast': forecast_hon
})

# ---------------------------
# ACCURACY COMPARISON (PERIODS 253-257)
# ---------------------------
# Fetch actual stock prices for periods 253-257
actual_aapl_prices = stock_data['AAPL (Apple Inc) / $'].iloc[252:257].values
actual_hon_prices = stock_data['HON (Honeywell Inc)  /  $'].iloc[252:257].values

# Compare forecasts vs actuals
accuracy_comparison = pd.DataFrame({
    'Period': np.arange(253, 258),
    'AAPL_Forecast': forecast_data['AAPL_Forecast'].iloc[152:157].values,
    'AAPL_Actual': actual_aapl_prices,
    'Error': np.abs(forecast_data['AAPL_Forecast'].iloc[152:157].values - actual_aapl_prices)
})

# Calculate Mean Absolute Percentage Error (MAPE)
MAPE = np.mean(np.abs((accuracy_comparison['AAPL_Actual'] - accuracy_comparison['AAPL_Forecast']) / accuracy_comparison['AAPL_Actual']) * 100

print("Accuracy Comparison (AAPL Periods 253-257):")
print(accuracy_comparison)
print(f"MAPE: {MAPE}%")

# ---------------------------
# REGRESSION ANALYSIS
# ---------------------------
# Simple Regression for AAPL
X = stock_data[['Period']]
y_aapl = stock_data['AAPL (Apple Inc) / $']
aapl_reg = LinearRegression().fit(X, y_aapl)
print("AAPL Regression Coefficients:")
print(f"Intercept: {aapl_reg.intercept_}, Slope: {aapl_reg.coef_[0]}")

# Residual Analysis for AAPL
aapl_residuals = y_aapl - aapl_reg.predict(X)
plt.figure(figsize=(12, 6))
plt.plot(stock_data['Date'], aapl_residuals, label='AAPL Residuals')
plt.title('AAPL Residuals')
plt.xlabel('Date')
plt.ylabel('Residuals')
plt.legend()
plt.show()

plot_acf(aapl_residuals, lags=30)
plt.title('AAPL Residuals ACF')
plt.show()

qqplot(aapl_residuals, line='s')
plt.title('AAPL Residuals Q-Q Plot')
plt.show()

# Shapiro-Wilk Test for Normality
shapiro_test = shapiro(aapl_residuals)
print(f"Shapiro-Wilk Test for AAPL Residuals: Statistic={shapiro_test[0]}, p-value={shapiro_test[1]}")

# Repeat for HON
y_hon = stock_data['HON (Honeywell Inc)  /  $']
hon_reg = LinearRegression().fit(X, y_hon)
print("HON Regression Coefficients:")
print(f"Intercept: {hon_reg.intercept_}, Slope: {hon_reg.coef_[0]}")

hon_residuals = y_hon - hon_reg.predict(X)
plt.figure(figsize=(12, 6))
plt.plot(stock_data['Date'], hon_residuals, label='HON Residuals')
plt.title('HON Residuals')
plt.xlabel('Date')
plt.ylabel('Residuals')
plt.legend()
plt.show()

plot_acf(hon_residuals, lags=30)
plt.title('HON Residuals ACF')
plt.show()

qqplot(hon_residuals, line='s')
plt.title('HON Residuals Q-Q Plot')
plt.show()

shapiro_test = shapiro(hon_residuals)
print(f"Shapiro-Wilk Test for HON Residuals: Statistic={shapiro_test[0]}, p-value={shapiro_test[1]}")

# ---------------------------
# PORTFOLIO ALLOCATION (SUBJECTIVE QUESTION)
# ---------------------------
# Example portfolio allocation based on MAPE values
if aapl_forecasts['MAPE'].min() < hon_forecasts['MAPE'].min():
    print("Allocate more to AAPL due to lower MAPE.")
else:
    print("Allocate more to HON due to lower MAPE.")
