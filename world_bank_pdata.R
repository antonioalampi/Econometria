#world bank panel data analysis
#Research question:
#We will revisit the well-known notion that people living in richer countries (measured by GDP per capita)
#happen to have higher life expectancy and question whether this might hint at an underlying causality
#(as at least sometimes implicitly implied).
library(ExPanDaR) #package for data
library(knitr)
library(tidyverse)
library(readxl)

#The hidden code below is used to generate an analysis sample (wb)
#based on the data contained in the package and the table reports its variables.
assign_vars <- function(var_name, definition) {
  assignments <- paste0(var_name, " = ", definition, ",")
  assignments[length(assignments)] <- substr(assignments[length(assignments)], 1, 
                                             nchar(assignments[length(assignments)])-1)
  return(assignments)
}

calc_variables <- function(df, var_name, definition, type) {
  cs_id <- definition[type == "cs_id"]
  ts_id <- definition[type == "ts_id"]
  
  code <- c("df %>% arrange(",
            paste(c(cs_id, ts_id), collapse=", "),
            ") %>%")
  vars_to_assign <- which(var_name %in% cs_id)
  code <- c(code, "mutate(", 
            assign_vars(var_name[vars_to_assign], definition[vars_to_assign]), 
            ") %>% ")
  
  code <- c(code,"group_by(", 
            paste(cs_id, collapse=", "), 
            ") %>%")
  
  vars_to_assign <- which(!var_name %in% cs_id)
  code <- c(code, "transmute(", 
            assign_vars(var_name[vars_to_assign], definition[vars_to_assign]), 
            ") -> ret ")
  
  eval(parse(text = code))
  return(as.data.frame(ret))
}

worldbank_var_def <- worldbank_var_def %>%
  filter(var_name != "population",
         var_name != "gdp",
         var_name != "time")

wb <- calc_variables(worldbank, 
                     worldbank_var_def$var_name, 
                     worldbank_var_def$var_def,
                     worldbank_var_def$type)

data_def <- worldbank_var_def %>%
  rename(Variable = var_name) %>%
  left_join(worldbank_data_def, by = c("var_def" = "var_name")) %>%
  rename(Definition = var_def.y) %>%
  select(Variable, Definition)

IRdisplay::display_html(htmltools::HTML(kable(data_def, format = "html")))


wb<-as.data.frame(wb)
file_excel<-"dati.xlsx"
write.xlsx(wb,file_excel, rownames=FALSE)

########################
#lettura dataset
wb2 <- read_xlsx("dati.xlsx")
View(wb)   #9248 osservazioni, 20 variabili
str(wb)
summary(wb)
attach(wb2)
head(wb)

income2 <- as.factor(wb2$income)
years <- as.numeric(wb2$year)
str(wb2)
str(wb2$income)
str(income)
str(year)
wb2<-cbind(wb2, years)
str(wb2)
wb2<-cbind(wb2, income2)


#controllo missing values
prepare_missing_values_graph(wb, ts_id = "year")
#gdp_per_capita is available for all observations 
#lifeexpectancy has some missing value
#Many interesting control variables are only available for shorter time periods and not for all countries.

#statistiche descrittive
t <- prepare_descriptive_table(wb)
t
IRdisplay::display_html(htmltools::HTML(t$kable_ret))

#variabile dipendente lifeexpencancy
t <- prepare_ext_obs_table(wb, cs_id = "country", ts_id = "year", var = "lifeexpectancy")
IRdisplay::display_html(htmltools::HTML(t$kable_ret))

#subset solo per gli anni più recenti
t <- prepare_ext_obs_table(wb[wb$year == 2016,], cs_id = "country", ts_id = "year", 
                           var = "lifeexpectancy")
IRdisplay::display_html(htmltools::HTML(t$kable_ret))
#Sierra Leone with a life expectancy of 52 years is still very bad but much better than Rwanda in the nineties.

#grafico di lifeexpencancy mostra un trend
graph <- prepare_trend_graph(wb, ts_id = "year", "lifeexpectancy")
graph$plot
#In general, Life expectancy is increasing heavily over time.

#dispersion over time for all countries:
graph <- prepare_quantile_trend_graph(wb, ts_id = "year", quantiles = c(0.05, 0.25, 0.5, 0.75, 0.95), 
                                      var = "lifeexpectancy")
graph$plot  #c'è differenza tra i vari Paesi

#correlation table
t<- prepare_correlation_table(wb, bold = 0.01, format="html")
IRdisplay::display_html(htmltools::HTML(t$kable_ret))

#corrplot
ret <- prepare_correlation_graph(wb)
#life expectancy is highly correlated with GDP per capita.
#But so it is with other variables, e.g. research and development expenses in % GDP and the literacy rate.

#correlation between GDP per capita and life expectancy
prepare_scatter_plot(wb, x="gdp_capita", y="lifeexpectancy", color="region", loess = 1) #non linear

#plot life expectancy over time
wb2 <- wb
wb2$year <- as.numeric(as.character(wb2$year))
prepare_scatter_plot(wb2, x="year", y="lifeexpectancy", color="region", loess = 1)
#this looks like a stable common time trend for most countries. 

#standard regression models
dvs <- rep("lifeexpectancy", 4)
idvs <- list(c("gdp_capita"), 
             c("resdevelop_gdp"), 
             c("pubspendhealth_gdp"),
             c("gdp_capita", "resdevelop_gdp", "pubspendhealth_gdp")) 
t <- prepare_regression_table(wb, dvs, idvs)
IRdisplay::display_html(htmltools::HTML(t$table))
#OLS regression, all three "independent" variables are significantly associated with life expectancy.
#You also see the varying sample sizes because of missing data

#clustering by country per vedere meglio gli effetti
clusters <- list("country", "country", "country", "country")
t <- prepare_regression_table(wb, dvs, idvs, clusters = clusters)
IRdisplay::display_html(htmltools::HTML(t$table))
#The standard errors widen but the coefficients remain significant
#Public spending for Health in % GDP becomes borderline significant

#country fixed effects.
feffects <- list("country", "country", "country", "country")
t <- prepare_regression_table(wb, dvs, idvs, feffects, clusters)
IRdisplay::display_html(htmltools::HTML(t$table))
#Public Spending on Health in % GDP now turned negative. This is odd.
#But we know from the correlation table that multi-collinearity will likely be an issue.

#By including yearly fixed effect we now have a standard panel data fixed effects model.
#coefficients output:
feffects <- list(c("country", "year"), c("country", "year"), c("country", "year"), c("country", "year"))

t <- prepare_regression_table(wb, dvs, idvs, feffects, clusters)
IRdisplay::display_html(htmltools::HTML(t$table))

#Now the only significant association is now the univariate regression for life expectancy
#and this shows a negative association, indicating that higher GDP per country is associated
#with lower life expectancy after allowing for unobserved time and country heterogeneity.

#Conclusions:
#Correlations do not imply causality

#If we allow for the possibility that life expectancy changes over time because of global changes,
#then we cannot observe a robust association of GDP per capita with life expectancy.


#Whether GDP per capital has a causal effect on life expectancy cannot be assessed by a simplistic analysis like the one presented here


#MODELLI 
library("plm")
#Pool and fixed effects models
data<- pdata.frame(OECD,  index =c("Country","Year"))
attach(data)

#assunzione del modello pooling: come quelle del modello OLS (osservazioni iid,errore indipendente,no collinearità tra variabili, non eteroschedasticità...) 
model_pool <- plm(ly~ll+lk+log(Open),  data= data,model = "pooling")
summary(model_pool)

#contributo nel modello: 0.72% lavoro e 0.40% capitale 
#le assunzioni sulle significatività non sono valide perchè la struttura della matrice var-cov non è giusta
#(varianza costante considerata, non si coglie l'eterogeneità presente nei dati)

#test per l'eteroschedasticità (3 modi diversi)
plmtest(model_pool) #Test Honda: p-value basso rifiuto H0 di distribuzione normale OLS, c'è eteroschdasticità
plmtest(model_pool,type="bp") #test BP generale  
plmtest(model_pool,effect = "individual",type="bp") 
#--> IL MODELLO POOLED NON E' APPROPRIATO PERCHE' NON TIENE CONTO DELL'ETEROGENEITA' LATENTE NEI DATI

#MODELLI PANEL, PARTE STATICA 
lopen=log(Open)

model_fe <- plm(ly~ll+lk+lopen,  data=data,  model="within")
summary(model_fe)
#residui buoni centrati intorno allo zero, specificazione corretta, linear nel log,
#i coefficienti sono cambiati rispetto al pooled
#la specificazione del modello sembra buona 

#effetti fissi individuali e significatività statistica
fixef(model_fe)
summary(fixef(model_fe))

#test per capire se gli effetti fissi sono significativi 
#confronto tra modello pooled ed effetti fissi 
#se c'è distorsione nei coefficienti utilizzo effetti fissi
#est F che tutti gli effetti individuali siano pari a 0 (H0) --> pag 16 dispensa 
#gli effetti fissi sono delle dicotomiche (vedi teoria)
#se non rifiuto H0 non c'è eterogeneità, ma c'è eteroschedasticità (ho problemi sul momento secondo come dice il BP)
pFtest(model_fe, model_pool)  #rifiuto H0 

# Random effects model
model_re <- plm(ly~ll+lk+lopen,  data =data,   model="random", random.method = "walhus")
summary(model_re)

#parte fissa indipendente da quella deterministica 
#varianza idiosincratica sigma(u), individuale alpha(i)
#coeff tutti significativi 
#il lavoro contribiusce maggiormente alla produzione rispetto agli altri
#modello random condizioni: non correlazione tra alpha(i) e le osservazioni (se c'è correlazione non posso usarlo),
#ma volendo si può utilizzare anche l'effetto fisso (infatti i coeff dei 2 modelli sono molto simili)

#Husman test (per capire se posso usare il random effect)
#testa se c'è indipendenza tra parte specifica dell'effetto random  e le osservazioni
#k = df num parametri 
phtest(model_fe, model_re) #rifiuto H0 devo c'è correlazione, devo usare fixed effect
#in teoria solo se vale dicotomia di mundlak posso usare anche effetto random in questo caso

#Twoway (effetti fissi anche temporali per catturare fattori che variano nel tempo, shock temporali ecc)
model_twowayfe=plm(ly~ll+lk+Open,  data=data,model="within",effect="twoway")
summary(model_twowayfe)

fixef(model_twowayfe,effect="time")
summary(fixef(model_twowayfe))

model_twowayre=plm(ly~ll+lk+Open,  data= data,model="random",effect="twoway")
summary(model_twowayre)
summary(model_twowayre$residuals)

#Grafics analysis
plot(model_twowayfe$residuals)
plot(model_twowayre$residuals)
hist(residuals(model_twowayfe))
hist(model_twowayfe$residuals)
hist(residuals(model_twowayre))
plot(Year,model_twowayfe$residuals)