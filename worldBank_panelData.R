#Magistrale Data Science 
#World Bank data
library(ExPanDaR) 
library(knitr)
library(tidyverse)
library(readxl)
library("plm")

#lettura dataset
wb <- read_xlsx("dati.xlsx")
View(wb)  #9248 osservazioni, 20 variabili
str(wb)
summary(wb)
attach(wb)
head(wb)

#trasformazione variabili
wb$income <- as.factor(wb$income)
wb$year <- as.numeric(wb$year)
str(wb)
summary(wb)

#controllo missing values
prepare_missing_values_graph(wb, ts_id = "year")

#statistiche variabile dipendente lifeexpencancy
t2 <- prepare_ext_obs_table(wb, cs_id = "country", ts_id = "year", var = "lifeexpectancy")
t2

#grafico della variabile dipendente
graph <- prepare_trend_graph(wb, ts_id = "year", "lifeexpectancy")
graph$plot

#dispersion over time for all countries
graph <- prepare_quantile_trend_graph(wb, ts_id = "year", quantiles = c(0.05, 0.25, 0.5, 0.75, 0.95), 
                                      var = "lifeexpectancy")
graph$plot  

#correlation table
t<- prepare_correlation_table(wb, bold = 0.01, format="html")
#corrplot
ret <- prepare_correlation_graph(wb)

#correlation between GDP per capita and life expectancy
prepare_scatter_plot(wb, x="gdp_capita", y="lifeexpectancy", color="region", loess = 1) #non linear

#plot life_expectancy over time
wb2 <- wb
wb2$year <- as.numeric(as.character(wb2$year))
prepare_scatter_plot(wb2, x="year", y="lifeexpectancy", color="region", loess = 1)
#this looks like a stable common time trend for most countries. 

###MODELLI
#costruzione modelli
#Pool and fixed effects models

data<- pdata.frame(wb,  index =c("country","year"))
attach(data)

model_pool <- plm(lifeexpectancy~gdp_capita + income + grossdomsavings_gdp +
                    imports_gdp + exports_gdp + co2_emissions_capita + childmortality,  
                  data= data,model = "pooling")
summary(model_pool)

hist(residuals(model_pool))

#test per l'eteroschedasticità
plmtest(model_pool) 
plmtest(model_pool,type="bp")  
plmtest(model_pool,effect = "individual",type="bp") 

model_fe <- plm(lifeexpectancy~gdp_capita + income + grossdomsavings_gdp +
                  imports_gdp + exports_gdp + co2_emissions_capita + 
                  childmortality,  data= data,model = "within")
summary(model_fe)

hist(residuals(model_fe))

#effetti fissi individuali e significatività statistica
fixef(model_fe)
summary(fixef(model_fe))

pFtest(model_fe, model_pool) 

# Random effects model
model_re <- plm(lifeexpectancy~gdp_capita + income + 
                  grossdomsavings_gdp + imports_gdp + exports_gdp +
                  co2_emissions_capita + childmortality,  data= data,
                model="random", random.method = "walhus")
summary(model_re)

phtest(model_fe, model_re)

#Twoway fixed effect
model_twowayfe=plm(lifeexpectancy~gdp_capita + income + grossdomsavings_gdp + 
                     imports_gdp + exports_gdp + co2_emissions_capita + childmortality,
                   data= data,model="within",effect="twoway")
summary(model_twowayfe)

plot(model_twowayfe$residuals)
hist(residuals(model_twowayfe))

fixef(model_twowayfe,effect="time")
summary(fixef(model_twowayfe))

#Twoway random
model_twowayre=plm(lifeexpectancy~gdp_capita + income + 
                     grossdomsavings_gdp + imports_gdp + exports_gdp + 
                     co2_emissions_capita + childmortality,  data= data,model="random",effect="twoway")
summary(model_twowayre)

plot(model_twowayre$residuals)
hist(residuals(model_twowayre))

phtest(model_twowayfe, model_twowayre)
pFtest(model_fe, model_twowayfe) 

