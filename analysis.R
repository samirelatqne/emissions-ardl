#
### Setup
library(renv)
library(readr)
library(tidyverse)
library(urca)
library(vars)
library(dLagM)

### Data preparation
## Loading data
GDP <- read_csv("data/raw/API_NY.GDP.PCAP.KN_DS2_en_csv_v2_64405.csv", 
                trim_ws = FALSE, skip = 4)
AGRI <- read_csv("data/raw/API_NV.AGR.TOTL.KN_DS2_en_csv_v2_82410.csv", 
                 trim_ws = FALSE, skip = 4)
CH4 <- read_csv("data/raw/API_EN.GHG.CH4.MT.CE.AR5_DS2_en_csv_v2_83543.csv", 
                trim_ws = FALSE, skip = 4)
N2O <- read_csv("data/raw/API_EN.GHG.N2O.MT.CE.AR5_DS2_en_csv_v2_82670.csv", 
                trim_ws = FALSE, skip = 4)

## Tidying data
names(GDP) <- gsub(" ", "_", names(GDP))
names(AGRI) <- gsub(" ", "_", names(AGRI))
GDP <- GDP[,c(1:70)]
AGRI <- AGRI[,c(1:70)]

names(CH4) <- gsub(" ", "_", names(CH4))
names(N2O) <- gsub(" ", "_", names(N2O))
CH4 <- CH4[,c(1:69)]
N2O <- N2O[,c(1:69)]

GDP <- GDP |>
  gather('1960':'2025', key = "Year", value = "GDP") |>
  select(Country_Name, Indicator_Name, Year, GDP)

AGRI <- AGRI |>
  gather('1960':'2025', key = "Year", value = "AGRI") |>
  select(Country_Name, Indicator_Name, Year, AGRI)

CH4 <- CH4 |>
  gather('1960':'2024', key = "Year", value = "CH4") |>
  select(Country_Name, Indicator_Name, Year, CH4)

N2O <- N2O |>
  gather('1960':'2024', key = "Year", value = "N2O") |>
  select(Country_Name, Indicator_Name, Year, N2O)

## Converting variable year class from character to integer
GDP$Year <- as.integer(GDP$Year)
AGRI$Year <- as.integer(AGRI$Year)
CH4$Year <- as.integer(CH4$Year)
N2O$Year <- as.integer(N2O$Year)

## Selecting data for the analysis: Morocco from 1970 to 2024
gdp <- GDP |>
  filter(Country_Name == "Morocco", Year >= 1970 & Year <= 2024) |>
  select(c(Year, GDP))

agri <- AGRI |>
  filter(Country_Name == "Morocco", Year >= 1970 & Year <= 2024) |>
  select(AGRI)

ch4 <- CH4 |>
  filter(Country_Name == "Morocco", Year >= 1970 & Year <= 2024) |>
  select(CH4)

n2o <- N2O |>
  filter(Country_Name == "Morocco", Year >= 1970 & Year <= 2024) |>
  select(N2O)

## Merging variables to a single dataframe: dbase
dbase <- bind_cols(gdp, agri, ch4, n2o)
dbase <- as.data.frame(dbase)

## Saving dataframe
# creating folder to save database:
# dir.create("data/processed")

write.csv(dbase, "data/processed/dbase.csv")
write_rds(dbase, "data/processed/dbase.RDS")

### Descriptive statistics
summary(dbase[-1])
descriptive <- summary(dbase[-1])

## Visualization
# Graph1: GDP, AGRI and CH4 (all variables are Z-Score)
png("graph1.png", width = 800, height = 500)
ggplot(dbase, aes(x = Year)) +
  geom_line(aes(y = as.numeric(scale(GDP)), color = "GDP"), linewidth = 1) +
  geom_line(aes(y = as.numeric(scale(AGRI)), color = "AGRI"), linewidth = 1) +
  geom_line(aes(y = as.numeric(scale(CH4)), color = "Methane CH4 Emissions"), linewidth = 1) +
  scale_x_continuous(
    breaks = seq(min(dbase$Year), max(dbase$Year), by = 3)
  ) +
  labs(
    x = "Year",
    y = "Standardized value (z-score)",
    color = "Variable"
  ) +
  theme_classic()
dev.off()

# Graph2: GDP, AGRI and N2O (all variables are Z-Score)
png("graph2.png", width = 800, height = 500)
ggplot(dbase, aes(x = Year)) +
  geom_line(aes(y = as.numeric(scale(GDP)), color = "GDP"), linewidth = 1) +
  geom_line(aes(y = as.numeric(scale(AGRI)), color = "AGRI"), linewidth = 1) +
  geom_line(aes(y = as.numeric(scale(N2O)), color = "Nitrous Oxide N2O emissions"), linewidth = 1) +
  scale_x_continuous(
    breaks = seq(min(dbase$Year), max(dbase$Year), by = 3)
  ) +
  labs(
    x = "Year",
    y = "Standardized value (z-score)",
    color = "Variable"
  ) +
  theme_classic()
dev.off()

### ARDL Bound Testing
## Stationarity: Augmented Dickey-Fuller

summary(ur.df(dbase$GDP, type = "trend", lags = 2, selectlags = "Fixed")) # Not Stationary
summary(ur.df(dbase$CH4, type = "trend", lags = 2, selectlags = "Fixed")) # Not Stationary
summary(ur.df(dbase$N2O, type = "trend", lags = 2, selectlags = "Fixed")) # Not Stationary

summary(ur.df(diff(dbase$GDP), type = "trend", lags = 2, selectlags = "Fixed")) # I(1)
summary(ur.df(diff(dbase$CH4), type = "trend", lags = 2, selectlags = "Fixed")) # I(1)
summary(ur.df(diff(dbase$N2O), type = "trend", lags = 2, selectlags = "Fixed")) # I(1)

## ARDL model selection
# Optimum lags:
VARselect(dbase$CH4) # AIC 1
VARselect(dbase$N2O) # AIC 1
VARselect(dbase$GDP) # AIC 2
VARselect(dbase$AGRI) # AIC 3

# Estimation
model1 <- ardlBound(data = dbase, formula = CH4 ~ GDP + AGRI, case = 5, 
                    autoOrder = TRUE, ic = "BIC", max.p = 3, max.q = 1)

model2 <- ardlBound(data = dbase, formula = CH4 ~ GDP + AGRI, case = 5,
                    max.p = 3, max.q = 1)

model1$ARDL.model
model2$ARDL.model

