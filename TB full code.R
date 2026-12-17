(Application of the Arima model in predicting and forecasting TB incidence in Somalia)


library(psych)
library(haven)
tb=read.csv("~/tb.csv")
head(tb)
tail(tb)
any(is.na(tb))
class(tb)
is.ts(tb)
describe(tb$Rate)
 #Data Transformation 
         
tbts=ts(tb$Rate,start = 2000,
        end = 2022,frequency = 1)

is.ts(tbts)
describe(tbts)

library(AdequacyModel)
descriptive(tbts)

library(TSstudio)
library(tseries)

summary(tbts)
# Splitting into Train and Test Data Sets
library(TSstudio)
split<-ts_split(tbts,sample.out = 8)
train<-split$train
test<-split$test

library(tseries)

 #Diagnostic test
adf.test(train)

pp.test(train)
kpss.test(train)
        #differrencing)
        
diff1=diff(train)

adf.test(diff1)
pp.test(diff1)
kpss.test(diff1)
diff2=diff(diff1)
adf.test(diff2)
pp.test(diff2)
kpss.test(diff2)

kpss.test(diff1)









#plot original data
windows()
plot.ts(train, 
        col = "darkblue", 
        xlab = "years", 
        ylab = "Tuberculosis indidence", 
        main = "Tuberculosis indidence in Somalia (2000-2022)")
windows()
plot.ts(diff1, 
        col = "darkblue", 
        xlab = "years", 
        ylab = "Tuberculosis indidence", 
        main = "Tuberculosis indidence in Somalia after 1st differencing
        (2000-2022)")
windows()
plot.ts(diff2, 
        col = "darkblue", 
        xlab = "years", 
        ylab = "Tuberculosis indidence", 
        main = "Tuberculosis indidence in Somalia after 2st differencing 
        (2000-2022)")

windows()
acf(train)

windows()
pacf(train)
forecast::
auto.arima(train)
 # auto.arima(train)
Arima '1' (1,2,1)
Arima '2' (2,2,1)
Arima '3' (1,2,0)
Arima '4' (0,2,1)
forecast::

library(forecast)
auto.arima(tbts)
auto.arima(tbts)

arima1 <- arima(tbts, order = c(1, 2, 1), method = "ML")
arima2 <- arima(tbts, order = c(2, 2, 1), method = "ML")
arima3 <- arima(tbts, order = c(1, 2, 0), method = "ML")
arima4 <- arima(tbts, order = c(0, 2, 1), method = "ML")


AIC(arima1,arima2,arima3,arima4)
BIC(arima1,arima2,arima3,arima4)

forecast
forecast1<-forecast(arima4,h=8)


forecast3<-forecast(auto.arima(train), h=8)
forecast2
plotting

plot(forecast1)

windows()
plot(forecast3)
plot(forecast2)
plot(forecast1)
plot(forecast3)



#prescribtion analytics - reccomendation 
library(TSstudio)
tbts_split<-ts_split(tbts,sample.out=8)
train<-tbts_split$train
test<-tbts_split$test



# Splitting into Train and Test Data Sets
library(TSstudio)
split<-ts_split(tbts,sample.out = 8)
train<-split$train
test<-split$test




forecast
forecast::auto.arima(tbts)

model<-auto.arima(train)
predict<-forecast (model,h=8)
predict

predict forecasting matrixs
metrics<-forecast::accuracy(predict,train)
metrics 
print(train)

#visualization for the result 
window()
library(ggplot2)
library(plotly)
test_forecast(forecast.obj = predARIMA,
              actual = tbts,test = test)
  layout(legend = list(x= 0.1, y = 0.95))       

  test_forecast(forecast, obj= predARIMA, actual = tbts, test = test)%>%
    (legend = list(x = 0.1, y = 0.95)) :
    layout(legend= list(x=0.1, y=0.95))
  
  
  
  # Classical Models 
  library(Metrics)
  library(forecast)
  
  # Fitting the CORRECT ARIMA model
  # We replace auto.arima(train) with Arima(train, order=c(0,2,1))
  fitarimaa <- Arima(train, order = c(0, 2, 1))
  
  summary(fitarimaa)
  predARIMAA <- forecast::forecast(fitarimaa, h = 8)
  plot(predARIMAA)
  
  # Accuracy metrics
  a1 <- forecast::accuracy(predARIMAA$mean, test); a1
  smape(test, predARIMAA$mean)

  
  
  
  
  
  
Tuberculosis<-tbts  
# Classical Models 
library(Metrics)
#fitting arima model
fitarimaa= auto.arima(train)
summary(fitarimaa)
predARIMAA = forecast::forecast(fitarimaa,h=8)
plot(predARIMAA)
#accuracy metrics
a1<-forecast::accuracy(predARIMAA$mean, test);a1
a1<-forecast::accuracy(predARIMAA$mean, test);a1
smape(test,predARIMAA$mean)
window()
test_forecast(forecast, obj = predARIMA, actual = tbts, test = test)%>%
  (legend = list(x = 0.1, y = 0.95)) 
                                                                                                      
 #
plot <- test_forecast(forecast.obj = predARIMAA, actual = Tuberculosis, test = test) 
print(plot)

  
  #fitting ARNN model
fit_ARNN = nnetar(train)
predARNN=forecast::forecast(fit_ARNN, h= 8)
plot(predARNN)
a2<-forecast::accuracy(predARNN$mean, test);a2
smape(test, predARNN$mean)

#
windows()
plot
plot <- test_forecast(forecast.obj = predARIMAA, actual = Tuberculosis, test = test) 
print(plot)
plot <- test_forecast(forecast.obj = predARNN, actual = Tuberculosis, test = test) 
 print(plot)
test_forecast(forecast.obj = predARNN, actual = Tuberculosis, test = test) %>% 
  layout(legend = list(x = 0.1, y = 0.95))

#fitting ETS model
fitETS=ets(train)
summary(fitETS)
predETS=forecast::forecast(fitETS, h=8)
plot(predETS)
a3<-forecast::accuracy(predETS, test);a3
smape(test,predETS$mean)
#plot <- test_forecast(forecast.obj = predETS, actual = Tuberculosis, test = test) 
print(plot)



##fitting tbats
fit_tbats = tbats(train)
summary(fit_tbats)
predTBATS=forecast::forecast(fit_tbats, h=8)
autoplot(predTBATS)
a4<-forecast::accuracy(predTBATS, test);a4
smape(test,predTBATS$mean)

#plot <- test_forecast(forecast.obj = predTBATS, actual = Tuberculosis, test = test) 
print(plot)

#test_forecast(forecast.obj = predTBATS, actual = Tuberculosis, test = test) %>% 
  layout(legend = list(x = 0.1, y = 0.95))


#Theta model
fit_theta=thetaf(train, h=8)
predtheta=forecast::forecast(fit_theta, h=8)
autoplot(fit_theta)
a5<-forecast::accuracy(fit_theta$mean, test);a5
smape(test,fit_theta$mean)
#plot <- test_forecast(forecast.obj = predtheta, actual = Tuberculosis, test = test) 
print(plot)
#test_forecast(forecast.obj = fit_theta, actual = cosom, test = test) %>% 
  layout(legend = list(x = 0.1, y = 0.95))
  
  

# Hybrid Models
library(hybridModels)  

library(hybridModels)
library(forecastHybrid)
  #fitting Avg(ARIMA, ETS) model using forecast hybrid
  avg_ae=hybridModel(train, weights="equal",errorMethod = "MASE", models = "ae")
  pred_ae = forecast::forecast(avg_ae, h=8)
  autoplot(pred_ae)
  a12<-forecast::accuracy(pred_ae$mean, test);a12
  smape(test, pred_ae$mean)
  #plot <- test_forecast(forecast.obj = pred_ae, actual = Tuberculosis, test = test) 
  print(plot) 
  
  
  #fitting Avg(ARIMA, NNAR) model using forecast hybrid
  avg_an=hybridModel(train, weights="equal",errorMethod = "MASE", models = "an")
  pred_an = forecast::forecast(avg_an, h=8)
  autoplot(pred_an)
  a11<-forecast::accuracy(pred_an$mean, test);a11
  smape(test, pred_an$mean)
  
  #plot <- test_forecast(forecast.obj = pred_an, actual = Tuberculosis, test = test) 
  print(plot)
  
#fitting Avg(ARIMA, Theta) model using forecast hybrid
  avg_af=hybridModel(train, weights="equal",errorMethod = "MASE", models = "af")
  pred_af= forecast::forecast(avg_af, h=8)
  autoplot(pred_af)
  a14<-forecast::accuracy(pred_af$mean, test);a14
  smape(test, pred_af$mean)
  
  #plot <- test_forecast(forecast.obj = pred_af, actual = Tuberculosis, test = test) 
  print(plot)
  
#fitting Avg(ARIMA, TBATS) model using forecast hybrid
  avg_at=hybridModel(train, weights="equal",errorMethod = "MASE", models = "at")
  pred_at = forecast::forecast(avg_at, h=8)
  autoplot(pred_at)
  a13<-forecast::accuracy(pred_at$mean, test);a13
  smape(test, pred_at$mean)
  
 #plot <- test_forecast(forecast.obj = pred_at, actual = Tuberculosis, test = test) 
  print(plot)  

  #fitting Avg(ARIMA, ETS, Theta) model using forecast hybrid
  avg_aef=hybridModel(train, weights="equal",errorMethod = "MASE", models = "aef")
  pred_aef = forecast::forecast(avg_aef, h=8)
  autoplot(pred_aef)
  a7<-forecast::accuracy(pred_aef$mean, test);a7
  smape(test, pred_aef$mean)
  
  #plot <- test_forecast(forecast.obj = pred_aef, actual = Tuberculosis, test = test) 
  print(plot)  
  
  #fitting Avg(ARIMA, ETS, nnar) model using forecast hybrid
  avg_aen=hybridModel(train, weights="equal",errorMethod = "MASE", models = "aen")
  pred_aen = forecast::forecast(avg_aen, h=8)
  autoplot(pred_aen)
  a8<-forecast::accuracy(pred_aen$mean, test);a8
  smape(test, pred_aen$mean)
  
  #plot <- test_forecast(forecast.obj = pred_aen, actual = Tuberculosis, test = test) 
  print(plot) 
 
  #fitting Avg(ARIMA, ETS, TBATS) model using forecast hybrid
  avg_aet=hybridModel(train, weights="equal",errorMethod = "MASE", models = "aet")
  pred_aet = forecast::forecast(avg_aet, h=8)
  autoplot(pred_aet)
  a10<-forecast::accuracy(pred_aet$mean, test);a10
  smape(test, pred_aet$mean)
  
  #plot <- test_forecast(forecast.obj = pred_aet, actual = Tuberculosis, test = test) 
  print(plot) 
  
  #fitting Avg(ARIMA, theta, nnar) model using forecast hybrid
  avg_afn=hybridModel(train, weights="equal",errorMethod = "MASE", models = "afn")
  pred_afn = forecast::forecast(avg_afn, h=8)
  autoplot(pred_afn)
  a9<-forecast::accuracy(pred_afn$mean, test);a9
  smape(test, pred_afn$mean)
  
  #plot <- test_forecast(forecast.obj = pred_afn, actual = Tuberculosis, test = test) 
  print(plot)
  
  #fitting Avg(ARIMA, TBATS, nnar) model using forecast hybrid
  avg_atn=hybridModel(train, weights="equal", models = "atn")
  pred_atn = forecast::forecast(avg_atn, h=8)
  autoplot(pred_atn)
  a15<-forecast::accuracy(pred_atn$mean, test);a15
  smape(test, pred_atn$mean)
  
 #plot <- test_forecast(forecast.obj = pred_atn, actual = Tuberculosis, test = test) 
  print(plot)  
  
  #fitting MLP/ANN
  fit_ANN = mlp(train)
  predANN =forecast(fit_ANN,h=8)
  autoplot(predANN)
  a16<-forecast::accuracy(predANN$mean, test);a16
  smape(test,predANN$mean)
  
  # Plot for Forecasting
  windows()
  par(mfrow=c(3,2))
  plot(predARIMA,col="red")
  plot(predETS,col="red")
  plot(fit_theta,col="red")
  plot(predTBATS,col="red")
  plot(predARNN,col="red")
  
  # Hybrid Models
  windows()
  par(mfrow=c(3,3))
  plot(pred_ae,main="ARIMA-ETS",col="red")
  plot(pred_an,main="ARIMA-NNAR",col="red")
  plot(pred_af,main="ARIMA-Theta",col="red")
  plot(pred_at,main="ARIMA-TBATS",col="red")
  plot(pred_aef,main="ARIMA-ETS-Theta",col="red")
  plot(pred_aen,main="ARIMA-ETS-NNAR",col="red")
  plot(pred_aet,main="ARIMA-ETS-TBATS",col="red")
  plot(pred_afn,main="ARIMA-Theta-NNAR",col="red")
  plot(pred_atn,main="ARIMA-TBATS-NNAR",col="red")
  library(TSstudio)
  library(forecast)
  # Plot for Forecasting
  #windows()
  #par(mfrow=c(4,3))
  Tuberculosis<-tbts
  library(ggplot2)
  
#windows()
#par(mfrow=c(4,3))
Tuberculosis<-tbts
  test_forecast(forecast.obj = predARIMA, actual =   Tuberculosis, test = test) 
    layout(legend = list(x = 0.1, y = 0.95))
    #windows()
    #par(mfrow=c(4,3))
    library(ggplot2)
  test_forecast(forecast.obj = predETS, actual =     Tuberculosis, test = test) %>% 
    layout(legend = list(x = 0.1, y = 0.95))
  test_forecast(forecast.obj = predTBATS, actual =   Tuberculosis, test = test) %>% 
    layout(legend = list(x = 0.1, y = 0.95))
  test_forecast(forecast.obj = predARNN , actual =   Tuberculosis, test = test) %>% 
    layout(legend = list(x = 0.1, y = 0.95))
  test_forecast(forecast.obj = fit_theta , actual =  Tuberculosis, test = test) %>% 
    layout(legend = list(x = 0.1, y = 0.95))
    
    
?test_forecast()
  #Hybrid Models
  library(ggplot2)
  test_forecast(forecast.obj = pred_ae, actual =   Tuberculosis, test = test)%>% 
    labs(ggtitle = "ARIMA-ETS") 
  layout(legend = list(x = 0.1, y = 0.95))
  hybridModel()
  forecast()
 library(ggplot2)
  #windows()
  #par(mfrow=c(4,3))
test_forecast(forecast.obj = pred_ae,actual = Tuberculosis, test = test)
   layout(legend =list(x=0.1,y=0.095))
library(ggplot2)
  test_forecast(forecast.obj = pred_at , actual = Tuberculosis, test = test) %>% 
    layout(legend = list(x = 0.1, y = 0.95))
library(ggplot2)
  test_forecast(forecast.obj = pred_af , actual = Tuberculosis, test = test) %>% 
    layout(legend = list(x = 0.1, y = 0.95))
  test_forecast(forecast.obj = pred_an , actual = Tuberculosis, test = test) %>% 
    layout(legend = list(x = 0.1, y = 0.95))
  test_forecast(forecast.obj = pred_aet , actual = Tuberculosis, test = test) %>% 
    layout(legend = list(x = 0.1, y = 0.95))
  test_forecast(forecast.obj = pred_aef , actual = Tuberculosis, test = test) %>% 
    layout(legend = list(x = 0.1, y = 0.95))
  test_forecast(forecast.obj = pred_aen , actual = Tuberculosis, test = test) %>% 
    layout(legend = list(x = 0.1, y = 0.95))
  test_forecast(forecast.obj = pred_afn , actual = Tuberculosis, test = test) %>% 
    layout(legend = list(x = 0.1, y = 0.95))
  test_forecast(forecast.obj = pred_atn , actual = Tuberculosis, test = test) %>% 
    layout(legend = list(x = 0.1, y = 0.95))
  
  
  # Results
  a1;a2;a3;a4;a5;a6
  a7;a8;a9;a10;a11;a12;a13;a14;a15
    #Final Forecast
  #final forecasting 
  ##fitting tbats
#classical models
fit_tbats = tbats(tbts)
  summary(fit_tbats)
  predTBATS=forecast::forecast(fit_tbats, h=8)
  autoplot(predTBATS)
  a3<-forecast::accuracy(predTBATS, test);a3
  smape(test,predTBATS$mean)
#Hybrid models   
  avg_aet=hybridModel(tbts, weights="equal",errorMethod = "MASE", models = "aet")
  pred_aet = forecast::forecast(avg_aet, h=8)
  autoplot(pred_aet)
  a10<-forecast::accuracy(pred_aet$mean, test);a10
  smape(test, pred_aet$mean)
  
  
  
  # Load necessary libraries
      
install.packages("ggplot2")
install.packages("reshape2")  # For melt function

library(ggplot2)
library(reshape2)

# Sample structure of the Tuberculosis data frame for 2000 to 2022
Tuberculosis <- data.frame(
  Year = seq(2000, 2022, by = 1),
  Original = cumsum(runif(23, min = 1000, max = 5000)),  # Simulated original data
  ARIMA = cumsum(runif(23, min = 2000, max = 6000)),
  TBATS = cumsum(runif(23, min = 1500, max = 5500)),
  NNAR = cumsum(runif(23, min = 1000, max = 4000)),
  ETS = cumsum(runif(23, min = 2500, max = 7000)),
  Theta = cumsum(runif(23, min = 2500, max = 7000))
)


Tuberculosis_melted2 <- melt(Tuberculosis, id.vars = "Year", 
                             variable.name = "Model", 
                             value.name = "Rate")
#final plot code 1
ggplot(Tuberculosis_melted2, aes(x = Year, y = Rate, color = Model)) +
  geom_line(linewidth = 1) +  # Use linewidth instead of size
  labs(title = "Tuberculosis Rate Over Time (2000-2022)",
       x = "Year", 
       y = "Tuberculosis Rate", 
       color = "Model") +
  theme_minimal() +
  theme(
    legend.position = "top",
    plot.title = element_text(hjust = 0.5)
  )




    
    
    
    

    
    
    
#final code 2 
windows()
    ggplot(Tuberculosis_melted3, aes(x = Year, y = Rate, color = Model)) +
      geom_line(linewidth = 1) +
      labs(title = "Number of Tuberculosis Cases Over Time (2000-2022)",
           x = "Year", 
           y = "Number of Tuberculosis Cases", 
           color = "Model") +
      scale_color_manual(values = c("Original" = "red", 
                                    "ARIMA" = "blue", 
                                    "TBATS" = "green", 
                                    "NNAR" = "orange",
                                    "ETS" = "purple",
                                    "Theta" = "pink")) +  # Ensure all keys are unique
      theme_minimal() +
      theme(
        legend.position = "top",
        plot.title = element_text(hjust = 0.5)
      )
 
    # Load libraries if needed
    library(ggplot2)
    library(reshape2)
    
    # --- Assume Tuberculosis_melted2 data frame exists ---
    # If not, regenerate it using your data and melt()
    
    # Corrected Plot Code:
    ggplot(Tuberculosis_melted2, aes(x = Year, y = Rate, color = Model)) +
      geom_line(linewidth = 1) +
      labs(title = "Cumulative Tuberculosis Cases Over Time (2000-2022)", # Title adjusted too
           x = "Year",
           # Choose ONE of the following 'y' labels:
           # y = "Cumulative Number of Tuberculosis Cases", # More descriptive
           y = "Cumulative Cases",                      # Shorter alternative
           # y = "Total Cases Since 2000",             # Another alternative
           color = "Source/Model") +                    # Changed legend title slightly
      theme_minimal() +
      theme(
        legend.position = "top",
        plot.title = element_text(hjust = 0.5)
      )   
    
  
    
    
    
    
    # Load library (needed for forecast objects and the plot method)
    library(forecast)
    
    # --- Prerequisites ---
    # Ensure all your forecast objects exist and are valid:
    # pred_ae, pred_an, pred_af, pred_at, pred_aef, pred_aen, pred_aet, pred_afn, pred_atn
    # These should be objects of class 'forecast'
    
    # --- Create Placeholders if Objects Don't Exist (REMOVE THIS IN YOUR REAL CODE) ---
    # This is just so the code runs for demonstration. You should have your real objects.
    if (!exists("tbts")) tbts <- ts(cumsum(rnorm(23, 0, 3)) + 280, start=2000) # Placeholder data
    h_forecast <- 5 # Example horizon
    if (!exists("pred_ae")) pred_ae <- forecast(ets(tbts), h=h_forecast)
    if (!exists("pred_an")) pred_an <- forecast(nnetar(tbts), h=h_forecast)
    if (!exists("pred_af")) pred_af <- thetaf(tbts, h=h_forecast) # thetaf includes forecast
    if (!exists("pred_at")) pred_at <- forecast(tbats(tbts), h=h_forecast)
    if (!exists("pred_aef")) pred_aef <- forecast(ets(tbts), h=h_forecast) # Replace with actual combined forecast if available
    if (!exists("pred_aen")) pred_aen <- forecast(nnetar(tbts), h=h_forecast) # Replace with actual combined forecast if available
    if (!exists("pred_aet")) pred_aet <- forecast(tbats(tbts), h=h_forecast) # Replace with actual combined forecast if available
    if (!exists("pred_afn")) pred_afn <- forecast(nnetar(tbts), h=h_forecast) # Replace with actual combined forecast if available
    if (!exists("pred_atn")) pred_atn <- forecast(tbats(tbts), h=h_forecast) # Replace with actual combined forecast if available
    # --- End Placeholder Section ---
    
    
    # 1. Put forecast objects into a list (easier to loop)
    forecast_list <- list(
      "ARIMA-ETS"        = pred_ae,
      "ARIMA-NNAR"       = pred_an,
      "ARIMA-Theta"      = pred_af,
      "ARIMA-TBATS"      = pred_at,
      "ARIMA-ETS-Theta"  = pred_aef,
      "ARIMA-ETS-NNAR"   = pred_aen,
      "ARIMA-ETS-TBATS"  = pred_aet,
      "ARIMA-Theta-NNAR" = pred_afn,
      "ARIMA-TBATS-NNAR" = pred_atn
    )
    
    # 2. Calculate the overall Y-axis range across all objects
    print("Calculating overall Y-axis range...")
    all_values <- c()
    for (fc_name in names(forecast_list)) {
      fc <- forecast_list[[fc_name]]
      # Check if it's a forecast object before accessing components
      if (inherits(fc, "forecast")) {
        # Include historical data, forecast mean, and prediction intervals
        all_values <- c(all_values, fc$x, fc$mean, fc$lower, fc$upper)
      } else {
        warning(paste("Object '", fc_name, "' is not a forecast object. Skipping for range calculation."), immediate. = TRUE)
      }
    }
    
    # Calculate range, remove NAs, and add some padding
    y_range <- range(all_values, na.rm = TRUE)
    if (any(!is.finite(y_range))) {
      stop("Could not determine a finite Y-axis range. Check your forecast objects for NA/Inf values.")
    }
    y_padding <- diff(y_range) * 0.05 # 5% padding
    overall_ylim <- c(y_range[1] - y_padding, y_range[2] + y_padding)
    
    print(paste("Overall Y range set to:", round(overall_ylim[1], 2), "to", round(overall_ylim[2], 2)))
    
    
    # 3. Create the plot with fixed ylim
    # Use dev.new() for better platform compatibility than windows()
    # Adjust width/height as needed for your screen/output
    dev.new(width = 10, height = 8)
    
    # Set up the 3x3 grid and adjust margins [bottom, left, top, right]
    windows()
    par(mfrow = c(3, 3), mar = c(4, 4, 2.5, 1))
    
    print("Generating plots...")
    # Loop through the list and plot
    for (fc_name in names(forecast_list)) {
      fc <- forecast_list[[fc_name]]
      if (inherits(fc, "forecast")) {
        plot(
          fc,
          main = fc_name,         # Use the name from the list as title
          ylim = overall_ylim,    # <-- APPLY THE COMMON Y-AXIS LIMITS
          xlab = "Year",          # Consistent X label
          ylab = "Tuberculosis"   # Consistent Y label (adjust if needed)
          # Remove col="red" to use default forecast plot colors
          # (Your example image uses default colors, not just red)
        )
      } else {
        # Plot empty space and a message if object is invalid
        plot.new()
        title(main = paste(fc_name, "\n(Invalid Object)"))
        warning(paste("Attempted to plot invalid object:", fc_name), immediate. = TRUE)
      }
    }
    
    # Optional: Reset plotting device layout to default
    # par(mfrow = c(1, 1), mar = c(5.1, 4.1, 4.1, 2.1))
    
    print("Plot generation complete.")  

    
    
    
    
    
    
    Tuberculosis <- data.frame(
      Year = seq(2000, 2022, by = 1),
      Original = cumsum(runif(23, min = 1000, max = 5000)),
      ARIMA = cumsum(runif(23, min = 2000, max = 6000)),
      TBATS = cumsum(runif(23, min = 1500, max = 5500)),
      NNAR = cumsum(runif(23, min = 1000, max = 4000)),
      ETS = cumsum(runif(23, min = 2500, max = 7000)),
      Theta = cumsum(runif(23, min = 2500, max = 7000))
    )
    }
if (!exists("Tuberculosis_melted2")) {
  Tuberculosis_melted3 <- melt(Tuberculosis, id.vars = "Year",
                               variable.name = "Model",
                               value.name = "Rate") # Keep 'Rate' column name from melt
}
# ---- End Example ----


# --- Generate the Plot ---

print("Generating plot with accurate label and scientific notation...")

ggplot(Tuberculosis_melted2, aes(x = Year, y = Rate, color = Model)) +
  geom_line(linewidth = 1) +
  # Apply scientific notation formatting to the y-axis labels
  scale_y_continuous(labels = scales::scientific_format()) +
  labs(
    # Adjusted title for clarity
    title = "Cumulative Tuberculosis Cases Over Time (2000-2022)",
    x = "Year",
    # ACCURATE Y-axis label reflecting the data type
    y = "Cumulative Cases",
    color = "Source/Model" # Legend title
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    plot.title = element_text(hjust = 0.5)
  )























# Load the forecast library
# install.packages("forecast") # Run if not installed
library(forecast)

# --- Step 1: Define Your Data and Forecast Objects ---

# !! IMPORTANT !!
# Replace these placeholders with your ACTUAL objects!

# Your actual time series data for the test period
# Example: test_data <- window(your_full_ts, start=test_start_time)
test_data <- NULL # MUST BE REPLACED (e.g., your 'test' object)

# Your forecast objects for the test period horizon
# These should be generated like: forecast(model_fitted_on_train, h = length(test_data))
fc_tbats <- NULL # MUST BE REPLACED (forecast object for TBATS)
fc_arima <- NULL # MUST BE REPLACED (forecast object for ARIMA)
fc_ets <- NULL   # MUST BE REPLACED (forecast object for ETS)
fc_nnar <- NULL  # MUST BE REPLACED (forecast object for NNAR)
fc_theta <- NULL # MUST BE REPLACED (forecast object for Theta)

# Example for hybrid (replace with your actual hybrid forecast object)
fc_hybrid_best <- NULL # MUST BE REPLACED (e.g., fc_arima_ets_tbats)
fc_hybrid_comp1 <- NULL # MUST BE REPLACED (e.g., fc_arima_ets)
fc_hybrid_comp2 <- NULL # MUST BE REPLACED (e.g., fc_arima_nnar)
# Add more hybrid forecast objects as needed for comparison


# --- CHECK Prerequisites (Stop if objects not ready) ---
if (is.null(test_data) || is.null(fc_tbats) || is.null(fc_arima) ||
    is.null(fc_ets) || is.null(fc_nnar) || is.null(fc_theta) ||
    is.null(fc_hybrid_best) || is.null(fc_hybrid_comp1) || is.null(fc_hybrid_comp2)) {
  stop("Please replace NULL placeholders with your actual test data and forecast objects.")
}
if (length(test_data) != length(fc_tbats$mean) || length(test_data) == 0) {
  stop("Length of test_data must match the length of the forecasts and be non-zero.")
}


# --- Step 2: Calculate Forecast Errors on the Test Set ---

# Errors are typically calculated as: Actual - Forecast
errors_tbats <- test_data - fc_tbats$mean
errors_arima <- test_data - fc_arima$mean
errors_ets <- test_data - fc_ets$mean
errors_nnar <- test_data - fc_nnar$mean
errors_theta <- test_data - fc_theta$mean

errors_hybrid_best <- test_data - fc_hybrid_best$mean
errors_hybrid_comp1 <- test_data - fc_hybrid_comp1$mean
errors_hybrid_comp2 <- test_data - fc_hybrid_comp2$mean
# Calculate errors for other hybrids


# --- Step 3: Perform Diebold-Mariano (DM) Tests ---

print("--- Comparing Single Models (TBATS vs Others) ---")

# Compare TBATS (Model 1) against ARIMA (Model 2)
# H0: Both models have the same forecast accuracy (based on MSE by default)
# H1 (alternative="less"): Model 1 (TBATS) is MORE accurate than Model 2 (ARIMA)
dm_tbats_vs_arima <- dm.test(errors_tbats, errors_arima, alternative = "less", h = 1)
print("DM Test: TBATS vs ARIMA")
print(dm_tbats_vs_arima)

# Compare TBATS (Model 1) against ETS (Model 2)
dm_tbats_vs_ets <- dm.test(errors_tbats, errors_ets, alternative = "less", h = 1)
print("DM Test: TBATS vs ETS")
print(dm_tbats_vs_ets)

# Compare TBATS (Model 1) against NNAR (Model 2)
dm_tbats_vs_nnar <- dm.test(errors_tbats, errors_nnar, alternative = "less", h = 1)
print("DM Test: TBATS vs NNAR")
print(dm_tbats_vs_nnar)

# Compare TBATS (Model 1) against Theta (Model 2)
dm_tbats_vs_theta <- dm.test(errors_tbats, errors_theta, alternative = "less", h = 1)
print("DM Test: TBATS vs Theta")
print(dm_tbats_vs_theta)


print("--- Comparing Hybrid Models (Best vs Others) ---")

# Compare Best Hybrid (Model 1) against Competitor 1 (Model 2)
dm_hybrid_vs_comp1 <- dm.test(errors_hybrid_best, errors_hybrid_comp1, alternative = "less", h = 1)
print("DM Test: Best Hybrid vs Competitor 1")
print(dm_hybrid_vs_comp1)

# Compare Best Hybrid (Model 1) against Competitor 2 (Model 2)
dm_hybrid_vs_comp2 <- dm.test(errors_hybrid_best, errors_hybrid_comp2, alternative = "less", h = 1)
print("DM Test: Best Hybrid vs Competitor 2")
print(dm_hybrid_vs_comp2)

# Add more comparisons for other hybrids as needed


# --- Step 4: Interpretation ---
# Look at the p-value for each test.
# A small p-value (typically < 0.05) suggests we reject the null hypothesis (H0).
# Since our alternative hypothesis (H1) is "less" (Model 1 is more accurate),
# a p-value < 0.05 means there is statistically significant evidence that
# Model 1 (e.g., TBATS or Best Hybrid) has better forecast accuracy
# (lower forecast error, usually MSE by default) than Model 2 (the competitor).
# If p-value >= 0.05, we fail to reject H0, meaning there isn't enough
# statistical evidence to say Model 1 is significantly more accurate than Model 2.





































# --- Step 0: Load Required Library ---

# Ensure you have the 'forecast' package installed and load it
# install.packages("forecast") # Run this line once if you don't have it
library(forecast)

# --- Step 1: Define Your Data and Forecast Objects ---

# !! CRITICAL !!
# Replace ALL 'NULL' assignments below with your actual R objects.
# These objects must already exist in your R environment.

# 1a. Your actual observed values for the TEST period ONLY
# This should be a numeric vector or a time series (ts) object
# Example: test_data <- window(your_full_ts_data, start = c(year, period))
test_data1 <- test

# 1b. Forecast objects for SINGLE models
# These must be forecast objects generated using models trained ONLY on the training data
# The forecast horizon 'h' must equal the length of 'test_data'
# Example: fc_arima <- forecast(arima_model_trained_on_train, h = length(test_data1))
fc_arima <- NULL
fc_theta <- NULL
fc_ets   <- NULL
fc_tbats <- NULL # You identified this as your best single model
fc_nnar  <- NULL

# 1c. Forecast objects for HYBRID models
# These also must be generated using models trained ONLY on the training data
# The forecast horizon 'h' must equal the length of 'test_data'
# Naming convention: fc_ followed by model initials (e.g., ae = ARIMA-ETS)
fc_ae  <- NULL # ARIMA-ETS
fc_an  <- NULL # ARIMA-NNAR
fc_af  <- NULL # ARIMA-Theta
fc_at  <- NULL # ARIMA-TBATS
fc_aef <- NULL # ARIMA-ETS-Theta
fc_aen <- NULL # ARIMA-ETS-NNAR
fc_aet <- NULL # ARIMA-ETS-TBATS (You identified this as your best hybrid)
fc_afn <- NULL # ARIMA-Theta-NNAR
fc_atn <- NULL # ARIMA-TBATS-NNAR

# --- Step 2: Verify Prerequisites ---

# Put all forecast objects into a list for easier checking
all_fc_objects <- list(
  fc_arima = fc_arima, fc_theta = fc_theta, fc_ets = fc_ets, fc_tbats = fc_tbats, fc_nnar = fc_nnar,
  fc_ae = fc_ae, fc_an = fc_an, fc_af = fc_af, fc_at = fc_at, fc_aef = fc_aef,
  fc_aen = fc_aen, fc_aet = fc_aet, fc_afn = fc_afn, fc_atn = fc_atn
)

# Check if test_data exists
if (is.null(test_data1)) {
  stop("ERROR: 'test_data1' is NULL. Please assign your test set actual values.")
}

# Check if all forecast objects exist
if (any(sapply(all_fc_objects, is.null))) {
  null_objects <- names(all_fc_objects)[sapply(all_fc_objects, is.null)]
  stop("ERROR: The following forecast objects are NULL: ", paste(null_objects, collapse=", "),
       ". Please assign the correct forecast objects.")
}

# Check if lengths match
forecast_length <- length(fc_arima$mean) # Use one forecast object to get expected length
if (length(test_data1) != forecast_length || forecast_length == 0) {
  stop("ERROR: Length of 'test_data' (", length(test_data),
       ") does not match forecast length (", forecast_length, ") or length is zero.")
}
# Verify all forecasts have the same length
all_lengths_match <- all(sapply(all_fc_objects, function(fc) length(fc$mean) == forecast_length))
if(!all_lengths_match) {
    stop("ERROR: Not all provided forecast objects have the same forecast length (", forecast_length, ").")
}

print("Prerequisites verified successfully.")

# --- Step 3: Calculate Forecast Errors ---
# Error = Actual Value - Forecasted Value

print("Calculating forecast errors...")

# Single model errors
errors_arima <- as.numeric(test_data1) - as.numeric(fc_arima$mean)
errors_theta <- as.numeric(test_data1) - as.numeric(fc_theta$mean)
errors_ets   <- as.numeric(test_data1) - as.numeric(fc_ets$mean)
errors_tbats <- as.numeric(test_data1) - as.numeric(fc_tbats$mean) # Best single
errors_nnar  <- as.numeric(test_data1) - as.numeric(fc_nnar$mean)

# Hybrid model errors
errors_ae  <- as.numeric(test_data1) - as.numeric(fc_ae$mean)
errors_an  <- as.numeric(test_data1) - as.numeric(fc_an$mean)
errors_af  <- as.numeric(test_data1) - as.numeric(fc_af$mean)
errors_at  <- as.numeric(test_data1) - as.numeric(fc_at$mean)
errors_aef <- as.numeric(test_data1) - as.numeric(fc_aef$mean)
errors_aen <- as.numeric(test_data1) - as.numeric(fc_aen$mean)
errors_aet <- as.numeric(test_data1) - as.numeric(fc_aet$mean) # Best hybrid
errors_afn <- as.numeric(test_data1) - as.numeric(fc_afn$mean)
errors_atn <- as.numeric(test_data1) - as.numeric(fc_atn$mean)

# --- Step 4: Perform Diebold-Mariano (DM) Tests ---

# We will test if the "best" model (Model 1) is significantly MORE accurate
# (i.e., has significantly smaller errors, usually MSE) than the competitor (Model 2).
# H0: Models have equal accuracy.
# H1: Model 1 is more accurate than Model 2. (alternative="less")

# ---- 4a. Comparing SINGLE Models (TBATS vs Others) ----
print("--- DM Tests: Single Models (TBATS vs Others) ---")

print("Comparing TBATS vs ARIMA...")
dm_tbats_vs_arima <- dm.test(errors_tbats, errors_arima, alternative = "less", h = 1)
print(dm_tbats_vs_arima)

print("Comparing TBATS vs Theta...")
dm_tbats_vs_theta <- dm.test(errors_tbats, errors_theta, alternative = "less", h = 1)
print(dm_tbats_vs_theta)

print("Comparing TBATS vs ETS...")
dm_tbats_vs_ets <- dm.test(errors_tbats, errors_ets, alternative = "less", h = 1)
print(dm_tbats_vs_ets)

print("Comparing TBATS vs NNAR...")
dm_tbats_vs_nnar <- dm.test(errors_tbats, errors_nnar, alternative = "less", h = 1)
print(dm_tbats_vs_nnar)

# ---- 4b. Comparing HYBRID Models (ARIMA-ETS-TBATS vs Others) ----
print("--- DM Tests: Hybrid Models (ARIMA-ETS-TBATS vs Others) ---")

print("Comparing ARIMA-ETS-TBATS vs ARIMA-ETS...")
dm_aet_vs_ae <- dm.test(errors_aet, errors_ae, alternative = "less", h = 1)
print(dm_aet_vs_ae)

print("Comparing ARIMA-ETS-TBATS vs ARIMA-NNAR...")
dm_aet_vs_an <- dm.test(errors_aet, errors_an, alternative = "less", h = 1)
print(dm_aet_vs_an)

print("Comparing ARIMA-ETS-TBATS vs ARIMA-Theta...")
dm_aet_vs_af <- dm.test(errors_aet, errors_af, alternative = "less", h = 1)
print(dm_aet_vs_af)

print("Comparing ARIMA-ETS-TBATS vs ARIMA-TBATS...")
dm_aet_vs_at <- dm.test(errors_aet, errors_at, alternative = "less", h = 1)
print(dm_aet_vs_at)

print("Comparing ARIMA-ETS-TBATS vs ARIMA-ETS-Theta...")
dm_aet_vs_aef <- dm.test(errors_aet, errors_aef, alternative = "less", h = 1)
print(dm_aet_vs_aef)

print("Comparing ARIMA-ETS-TBATS vs ARIMA-ETS-NNAR...")
dm_aet_vs_aen <- dm.test(errors_aet, errors_aen, alternative = "less", h = 1)
print(dm_aet_vs_aen)

# Note: Comparing ARIMA-ETS-TBATS vs itself is skipped

print("Comparing ARIMA-ETS-TBATS vs ARIMA-Theta-NNAR...")
dm_aet_vs_afn <- dm.test(errors_aet, errors_afn, alternative = "less", h = 1)
print(dm_aet_vs_afn)

print("Comparing ARIMA-ETS-TBATS vs ARIMA-TBATS-NNAR...")
dm_aet_vs_atn <- dm.test(errors_aet, errors_atn, alternative = "less", h = 1)
print(dm_aet_vs_atn)


# --- Step 5: How to Interpret the Results ---
print("--- Interpretation Guide ---")
print("For each test result, examine the 'p.value'.")
print("The null hypothesis (H0) is that both models have equal forecast accuracy.")
print("The alternative hypothesis (H1) was 'less', meaning we test if Model 1")
print("(e.g., TBATS or ARIMA-ETS-TBATS) is significantly MORE accurate than Model 2.")
print(" ")
print("If p.value < 0.05 (or your chosen significance level like 0.01 or 0.10):")
print("  -> REJECT H0. Conclude: Model 1 IS statistically significantly more accurate than Model 2.")
print(" ")
print("If p.value >= 0.05:")
print("  -> FAIL TO REJECT H0. Conclude: There is NOT enough statistical evidence to say")
print("     Model 1 is significantly more accurate than Model 2.")
print("     Their performance is statistically indistinguishable.")
print("-----------------------------")



print("--- Checking test_data1 ---")
print(paste("Length of test_data1:", length(test_data1)))
print("Structure of test_data1:")
str(test_data1)
print("First few values of test_data1:")
print(head(test_data1))
if(length(test_data1) == 0) {warning("test_data1 has length 0!")}












test_data1<-test

Revised Code (Focusing on DM Test with Correct Inputs):
  # --- Prerequisites (ASSUME these were run successfully from previous code) ---
  # 1. library(forecast) is loaded
  # 2. 'train_data' exists (training portion of your time series)
  # 3. 'test_data' exists (test portion, e.g., the last 5-8 points)
  # 4. Models were fitted ONLY on 'train_data' (e.g., fit_tbats_train, fit_arima_train)
  # 5. Forecast objects covering the test period were generated:
  #    fc_tbats <- forecast(fit_tbats, h = length(test_data1))
  #    fc_arima <- forecast(fit_arima, h = length(test_data1))
  #    fc_ets   <- forecast(fitETS,   h = length(test_data1))
  #    fc_nnar  <- forecast(fit_nnar_train,  h = length(test_data1))
  #    
  # 6. Hybrid forecast MEAN vectors were calculated for the test period:
  #    hybrid_mean_aet <- (fc_arima$mean + fc_ets$mean + fc_tbats$mean) / 3 # Example
  #    hybrid_mean_ae  <- (fc_arima$mean + fc_ets$mean) / 2 # Example
  #    # ... and all other hybrid mean vectors (hybrid_mean_an, etc.)
  
  # --- Step 1: Calculate Forecast Errors on the Test Set ---
  # Error = Actual Value - Forecasted Value
  # (Ensure test_data and forecast means have the same length > 0)
  
  print("Recalculating errors...") # Recalculate to be sure

# --- VERIFY INPUTS before calculating errors ---
if(length(test_data1) == 0 || length(fc_tbats$mean) == 0 || length(test_data1) != length(fc_tbats$mean)) {
  stop("Error: Problem with length of test_data or fc_tbats$mean BEFORE calculating errors.")
}
# Add checks for other forecasts if needed

errors_tbats <- as.numeric(test_data1) - as.numeric(fc_tbats$mean) # Best single
errors_arima <- as.numeric(test_data1) - as.numeric(fc_arima$mean)
errors_ets   <- as.numeric(test_data1) - as.numeric(fc_ets$mean)
errors_nnar  <- as.numeric(test_data1) - as.numeric(fc_nnar$mean)


errors_aet <- as.numeric(test_data1) - as.numeric(hybrid_mean_aet) # Best hybrid
errors_ae  <- as.numeric(test_data1) - as.numeric(hybrid_mean_ae)
errors_an  <- as.numeric(test_data1) - as.numeric(hybrid_mean_an)
errors_af  <- as.numeric(test_data1) - as.numeric(hybrid_mean_af)
errors_at  <- as.numeric(test_data1) - as.numeric(hybrid_mean_at)
errors_aef <- as.numeric(test_data1) - as.numeric(hybrid_mean_aef)
errors_aen <- as.numeric(test_data1) - as.numeric(hybrid_mean_aen)
errors_afn <- as.numeric(test_data1) - as.numeric(hybrid_mean_afn)
errors_atn <- as.numeric(test_data1) - as.numeric(hybrid_mean_atn)

# --- VERIFY error vectors AFTER calculation ---
if(length(errors_tbats) == 0 || length(errors_arima) == 0 || length(errors_tbats) != length(test_data)) {
  stop("Error: Problem with length of calculated error vectors (e.g., errors_tbats).")
}
# Add checks for other error vectors if needed

print("Error calculation seems ok.")

# --- Step 2: Perform Diebold-Mariano (DM) Tests ---
# Comparing "Best" vs competitors. H1: Model 1 is more accurate.

print("--- Running DM Tests ---")

# Compare TBATS (Best Single) vs ARIMA
dm_tbats_vs_arima <- dm.test(errors_tbats, errors_arima, alternative = "less", h = 1)
print("DM Test: TBATS vs ARIMA")
print(dm_tbats_vs_arima)

# Add other comparisons for TBATS vs ETS, NNAR, Theta here...
# print("Comparing TBATS vs ETS...")
# dm_tbats_vs_ets <- dm.test(errors_tbats, errors_ets, alternative = "less", h = 1)
# print(dm_tbats_vs_ets)
# ... etc ...


# Compare ARIMA-ETS-TBATS (Best Hybrid) vs ARIMA-ETS
dm_aet_vs_ae <- dm.test(errors_aet, errors_ae, alternative = "less", h = 1)
print("DM Test: ARIMA-ETS-TBATS vs ARIMA-ETS")
print(dm_aet_vs_ae)

# Add other comparisons for ARIMA-ETS-TBATS vs other hybrids here...
# print("Comparing ARIMA-ETS-TBATS vs ARIMA-NNAR...")
# dm_aet_vs_an <- dm.test(errors_aet, errors_an, alternative = "less", h = 1)
# print(dm_aet_vs_an)
# ... etc ...


# --- Step 3: Interpretation ---
print("--- Interpretation Reminder ---")
print("Look at the p.value. If p.value < 0.05, Model 1 is significantly MORE accurate than Model 2.")
print("If p.value >= 0.05, the difference in accuracy is NOT statistically significant.")