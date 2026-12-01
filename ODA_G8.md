---
title: "ODA Report Group 8"
output: word_document
date: "2025-03-06"
---

```{r setup, include=FALSE}
knitr::opts_chunk$set(echo = TRUE)
library(dplyr)
library(esquisse)
library(lubridate)
library(readr)
library(ggplot2)
library(Rcmdr)
library(gridExtra)
library(abind, pos=23)
library(e1071, pos=24)
library(car)
Oxygen_1 <- read.csv("O2_Station_1.csv")
Oxygen_2 <- read.csv("O2_Station_2.csv")
Salinity_1 <- read.csv("Salinity_Station_1.csv")
Salinity_2 <- read.csv("Salinity_Station_2.csv")
SST_1 <- read.csv("Temperature_Station_1.csv")
SST_2 <- read.csv("Temperature_Station_2.csv")
Oxygen_1$time <- ymd_hms(Oxygen_1$time,tz = "UTC")
Oxygen_2$time <- ymd_hms(Oxygen_2$time,tz = "UTC")
Salinity_1$time <- ymd_hms(Salinity_1$time,tz = "UTC")
Salinity_2$time <- ymd_hms(Salinity_2$time,tz = "UTC")
SST_1$time <- ymd_hms(SST_1$time,tz = "UTC")
SST_2$time <- ymd_hms(SST_2$time,tz = "UTC")
Oxygen_1$o2 <- Oxygen_1$o2 * 0.032
Oxygen_2$o2 <- Oxygen_2$o2 * 0.032
```

# **Introduction**.

The gulf of Cadiz is an area of high productivity, a strange phenomenon as been observe, a warm water pocket that regenerate itself and even push out some upwelling event depending on the wind this report will explore the hypothesis that these high temperature are linked with the outlet of Mediterranean near the Gibraltar detroit.

# **Methods**.

To see if there is a potential correlation we will use the Rstudio software with the R.4.4.2 version of the software. All the data are extracted from the Copernicus website supported by the European commission.

We will use a variety of library in order to lower our workload.

####Selection of Region of interest and Station

Our area of interest is the Gulf of Cadiz area (36°50′N 7°10′W), with 2 points of interest. 
point 1 7.886W 36.903N
Point 2: 5.983W, 35.979N

# **Variables and Databases**.

The variables that will be studied are as follows, Salinity, Sea surface temperature in°C and O2 concentration in $mmol/m^3$. These variables are related on the physical level, as gases tend to dissolves as temperature decrease. Salinity and temperature (SST) affect sea water density, wich affect thermohaline ocean circulation. 

The dataset used are extracted from the Atlantic-Iberian Biscay Irish- Ocean Physics Analysis and Forecast for the Salinity and SST, the data is Level 4 data, the period of interest is from the 01-01-2024 to the 01-01-2025. The product idea is IBI_ANALYSISFORECAST_PHY_005_001.

For the O2 the parent files comes from Atlantic-Iberian Biscay Irish- Ocean Biogeochemical Analysis and Forecast, the data is level 4, on the same period of interest. The product ID is 
IBI_ANALYSISFORECAST_BGC_005_004.

For each of our variables there is 366 observations. 

# **Data Visualization**.

```{r}
O2.station1 <- ggplot(Oxygen_1) +
  aes(x = time, y = o2) +
  geom_line(linewidth = 1L, colour = "#FF0000") +
  labs(title = "O2 variation in Station 1 across 2024", y = "O2 in mg/L") +
  scale_y_continuous(limits = c(6,9), breaks = seq(6,9, by= 1))+
  theme_classic()

O2.station2 <- ggplot(Oxygen_2) +
  aes(x = time, y = o2) +
  geom_line(linewidth = 1L, colour = "#FF0000") +
  labs(title = "O2 across 2024 in Station 2", y = "O2 in mg/L") +
  scale_y_continuous(limits = c(3,9), breaks = seq(6,9, by= 1))+
  theme_classic()

So.station1 <- ggplot(Salinity_1) +
  aes(x = time, y = so) +
  geom_line(linewidth = 1L, colour = "#FF8C00") +
  labs(title = "Salinity variation in Station 1 over 2024") +
  scale_y_continuous(limits = c(31,37), breaks = seq(31,37, by= 1))+
  theme_classic()

So.station2 <- ggplot(Salinity_2) +
  aes(x = time, y = so) +
  geom_line(linewidth = 1L, colour = "#FF8C00") +
  labs(title = "Salinity variation in Station 2 over 2024") +
  scale_y_continuous(limits = c(31,37), breaks = seq(31,37, by= 1))+
  theme_classic()

Temp.station1 <- ggplot(SST_1) +
  aes(x = time, y = thetao) +
  geom_line(linewidth = 1L, colour = "#B83FF9") +
  labs(title = "SST at Station 1 over 2024", y = "SST in °C") +
  scale_y_continuous(limits = c(15,26), breaks = seq(15,26, by= 1))+
  theme_classic()

Temp.station2 <- ggplot(SST_2) +
  aes(x = time, y = thetao) +
  geom_line(linewidth = 1L, colour = "#B83FF9") +
  labs(title = "SST at Station 2 over 2024", y = "SST in °C") +
  scale_y_continuous(limits = c(15,26), breaks = seq(15,26, by= 1))+
  theme_classic()

grid.arrange(O2.station1,O2.station2, ncol=2)
grid.arrange(So.station1,So.station2, ncol=2)
grid.arrange(Temp.station1,Temp.station2, ncol=2)
```

# **Data Aggregation**.

```{r, include=FALSE}
Oxygen_1 <- Oxygen_1 |>
  mutate(mois = format(time, "%m"))

Oxygen_2 <- Oxygen_2 |>
  mutate(mois = format(time,"%m"))

Salinity_1 <- Salinity_1 |>
  mutate(mois = format(time,"%m"))

Salinity_2 <- Salinity_2|>
  mutate(mois = format(time,"%m"))

SST_1 <- SST_1|>
  mutate(mois = format(time,"%m"))

SST_2 <- SST_2|>
  mutate(mois = format(time,"%m"))
```


```{r}
monthly.o2.station1 <- ggplot(Oxygen_1) +
  aes(x = mois, y = o2) +
  ylab("O2 in mg/L")+
  geom_boxplot(fill = "yellow") +
  scale_y_continuous(limits = c(6,9), breaks = seq(6,9, by= 1))+
  theme_classic()

monthly.o2.station2 <- ggplot(Oxygen_1) +
  aes(x = mois, y = o2) +
  ylab("O2 in mg/L")+
  geom_boxplot(fill = "yellow") +
  scale_y_continuous(limits = c(6,9), breaks = seq(6,9, by= 1))+
  theme_classic()

monthly.so.station1 <- ggplot(Salinity_1) +
  aes(x = mois, y = so) +
  ylab("Salinity")+
  geom_boxplot(fill = "lightblue") +
  scale_y_continuous(limits = c(30,38), breaks = seq(30,38, by= 1))+
  theme_minimal()

monthly.so.station2 <- ggplot(Salinity_2) +
  aes(x = mois, y = so) +
  ylab("Salinity")+
  geom_boxplot(fill = "lightblue") +
  scale_y_continuous(limits = c(30,38), breaks = seq(30,38, by= 1))+
  theme_minimal()

monthly.sst.station1 <- ggplot(SST_1) +
  aes(x = mois, y= thetao) +
  ylab("SST in °C")+
  geom_boxplot(fill = "magenta") +
  scale_y_continuous(limits = c(15,26), breaks = seq(15,26, by= 1))+
  theme_minimal()

monthly.sst.station2 <- ggplot(SST_2) +
  aes(x = mois, y = thetao) +
  ylab("SST in °C")+
  geom_boxplot(fill = "magenta") +
  scale_y_continuous(limits = c(15,26), breaks = seq(15,26, by= 1))+
  theme_minimal()

grid.arrange(monthly.o2.station1,monthly.o2.station2, ncol = 2)
grid.arrange(monthly.so.station1,monthly.so.station2, ncol = 2)
grid.arrange(monthly.sst.station1,monthly.sst.station2, ncol = 2)
```


# **Descriptive Statistics**.

```{r, include=FALSE}
Station_1 <- data.frame(Oxygen_1$time, Oxygen_1$o2, Salinity_1$so,SST_1$thetao)
Station_1 <- setNames(Station_1, c("date", "O2", "Salinity", "SST"))
Station_1 <- Station_1 |>
  mutate(mois = format(date, "%m"))
Station_1 <- within(Station_1, {
  mois <- as.factor(mois)
})
summary(Station_1)

  

Station_2 <- data.frame(Oxygen_2$time, Oxygen_2$o2, Salinity_2$so, SST_2$thetao)
Station_2 <- setNames(Station_2, c("date", "O2", "Salinity", "SST"))
Station_2 <- Station_2 |>
  mutate(mois = format(date, "%m"))
Station_2 <- within(Station_2, {
  mois <- as.factor(mois)
})
summary(Station_2)
```


```{r}
station1.descriptive <- numSummary(Station_1[,c("O2", "Salinity", "SST"), drop=FALSE], 
  statistics=c("mean", "sd", "IQR", "quantiles", "Cv", "skewness"), 
  quantiles=c(0,.25,.5,.75,1), type="2")
print(station1.descriptive)

station2.descriptive <- numSummary(Station_2[,c("O2", "Salinity", "SST"), drop=FALSE], 
  statistics=c("mean", "sd", "IQR", "quantiles", "Cv", "skewness"), 
  quantiles=c(0,.25,.5,.75,1), type="2")
print(station2.descriptive)

```
the skewness test shows us that the median is the strongest descriptive statistic that we can use with our data. 

####Data Quality and Issues
-identifications of anomalies
-Boxplot analysis

# **Comparative Analysis**.

-Comparative Analysis of variables in each station

#  -**Station 1.**

In this part, we will try to find a correlation between the temperature and O2 and the temperature and Salinity and Station 1.

#Normality test.

#Graphical analysis. 
### Quantile-Comparison Plot: O2
```{r}
with(Station_1, qqPlot(O2, dist="norm", id=list(method="y", n=2, 
  labels=rownames(Station_1)), groups=mois))
```

### Quantile-Comparison Plot: Salinity
```{r}
with(Station_1, qqPlot(Salinity, dist="norm", id=list(method="y", n=2, 
  labels=rownames(Station_1)), groups=mois))
```

### Quantile-Comparison Plot: SST
```{r}
with(Station_1, qqPlot(SST, dist="norm", id=list(method="y", n=2, 
  labels=rownames(Station_1)), groups=mois))
```

From these graphs, we can assume all data follows a normal distribution. To reinforce the assumption we can make a Shapiro-Wilk test on each of these variables. 

We must form hypothesis : 

$H_0$ : The data follows a normal distribution.
$H_1$ : The data does not follow a normal distribution.

### Test de normalité: O2 ~ mois
```{r, include=FALSE}
normalityTest(O2 ~ mois, test="shapiro.test", data=Station_1)
```

### Test de normalité: Salinity ~ mois
```{r}
normalityTest(Salinity ~ mois, test="shapiro.test", data=Station_1)
```

### Test de normalité: SST ~ mois
```{r}
normalityTest(SST ~ mois, test="shapiro.test", data=Station_1)
```

In our data for Station 1, only the variable SST follows a normal distribution. Therefore our analysis must reject $H_0$. Our data does not follow a normal distribution.

#Relation between the temperature and O2 in station 1.

-Homocedascity. 

We will use Levene's test, 

We can form the following hypothesis :

$H_0 : \sigma^2{january}=\sigma^2{february}=\cdots=\sigma^2{december}$
$H_1 : \sigma^2_i \neq \sigma^2_j$

### Test de Levene: O2 ~ mois
```{r, include=FALSE}
Tapply(O2 ~ mois, var, na.action=na.omit, data=Station_1) 
  # variances by group
leveneTest(O2 ~ mois, data=Station_1, center="median")
```

p-value < 0.05. For O2, $H_0$ is rejected. 

### Test de Levene: SST ~ mois
```{r}
Tapply(SST ~ mois, var, na.action=na.omit, data=Station_1) 
  # variances by group
leveneTest(SST ~ mois, data=Station_1, center="median")
```

p-value < 0.05, For the temperature, $H_0$ is rejected.

Because $\sigma^2$ aren't equal for the data, we have to use a non parametric test on mean. The Student test alows us to do so, we will use it in a paired and two sided configuration. 

We form the following hypothesis :

$H_0 : \mu_{O2}=\mu_{SST}$
$H_1 : \mu_{O2} \neq \mu_{SST}$

### Paired t-Test: O2, SST
```{r}
with(Station_1, (t.test(O2, SST, alternative='two.sided', conf.level=.95, 
  paired=TRUE)))
```

p-value = 2.2e-16 < 0.05. $H_0$ is rejected as p-value < 0.05, which means $\mu_i \neq \mu_j$.
Before looking for correlation we must check the linear regression of our data through a dispersion plot.

```{r}
lrstation1.O2_SST <- lm(Station_1$O2 ~Station_1$SST)
plot(lrstation1.O2_SST, which = 1)
```
We can observe no particular patterns so we can assume the data is linear, this allows us to use a Spearman correlation test in order to check a possible correlation. 
We can form the following hypothesis :

$H_0$ : there is no correlation between the O2 concentration and Temperature in station 1 $\rho_s = 0$.
$H_1$ : there is a correlation between the O2 concentration and Temperature in station 1 $\rho_s \neq 0$.

### Correlation Test: O2, SST
```{r}
with(Station_1, cor.test(O2, SST, alternative="two.sided", 
  method="spearman"))
```
$\rho$ = -0.7, p-value = 2.2e-16 < 0.05. 

We can reject **H_0** as p-value < 0.05, from the $\rho_s = -0.70$ value, we can assume a strong negative correlation between O2 and sea surface temperature in station 1.

#Relation between the temperature and salinity in station 1.

From the previous test have most of the relevant data. 

-Homodascity : 

We will use Levene's test, 

We can form the following hypothesis :

$H_0 : \sigma^2{january}=\sigma^2{february}=\cdots=\sigma^2{december}$
$H_1 : \sigma^2_i \neq \sigma^2_j$

### Test de Levene: Salinity ~ mois
```{r}
Tapply(Salinity ~ mois, var, na.action=na.omit, data=Station_1) 
  # variances by group
leveneTest(Salinity ~ mois, data=Station_1, center="median")
```

p-value = 2.2e-16 < 0.05, $H_0$ is rejected. 

Because $\sigma^2$ aren't equal for the data, we have to use a non parametric test on mean. The Student test alows us to do so, we will use it in a paired and two sided configuration. 

We form the following hypothesis :

$H_0 : \mu_{Salinity}=\mu_{SST}$
$H_1 : \mu_{Salinity} \neq \mu_{SST}$

### Paired t-Test: Salinity, SST
```{r}
with(Station_1, (t.test(Salinity, SST, alternative='two.sided', 
  conf.level=.95, paired=TRUE)))
```

p-value = 2.2e-16 < 0.05, $H_0$ is rejected as p-value < 0.05, which means $\mu_i \neq \mu_j$.
Before looking for correlation we must check the linear regression of our data through a dispersion plot.

```{r}
lrstation1.So_SST <- lm(Station_1$Salinity ~Station_1$SST)
plot(lrstation1.So_SST, which = 1)
```
Based on this plot, it is reasonable to conclude that the data supports a linear relationship between the salinity and sea surface temperature (SST) at Station 1.

$H_0$ : there is no correlation between the Salinity and Temperature in station 1 $\rho_s = 0$.
$H_1$ : there is a correlation between the Salinity and temperature in station 1 $\rho_s \neq 0$.


### Correlation Test: Salinity, SST
```{r}
with(Station_1, cor.test(Salinity, SST, alternative="two.sided", 
  method="spearman"))
```

p-value = 2.392e-11 < 0.05, so $H_0$ is rejected. We can safely assume that there is a correlation between Salinity and Temperature in Station 1. The $\rho_s = 0.24$ will inform us of a small positive coefficient. 

# -**Station 2.**

In this part, we will try to find a correlation between the temperature and O2 and the temperature and Salinity and Station 1.

#Normality test.

#Graphical analysis.

### Quantile-Comparison Plot: O2
```{r}
with(Station_2, qqPlot(O2, dist="norm", id=list(method="y", n=2, 
  labels=rownames(Station_2)), groups=mois))
```

### Quantile-Comparison Plot: Salinity
```{r}
with(Station_2, qqPlot(Salinity, dist="norm", id=list(method="y", n=2, 
  labels=rownames(Station_2)), groups=mois))
```

### Quantile-Comparison Plot: SST
```{r}
with(Station_2, qqPlot(SST, dist="norm", id=list(method="y", n=2, 
  labels=rownames(Station_2)), groups=mois))
```
From these graphs, we can assume all data follows a normal distribution. To reinforce the assumption we can make a Shapiro-Wilk test on each of these variables. 

We must form hypothesis : 

$H_0$ : The data follows a normal distribution.
$H_1$ : The data does not follow a normal distribution.

### Test de normalité: O2 ~ mois
```{r}
normalityTest(O2 ~ mois, test="shapiro.test", data=Station_2)
```
p-values < 0.05, for O2 in station 2 $H_0$ is rejected, the data does not follow a normal distribution. 

### Test de normalité: Salinity ~ mois
```{r}
normalityTest(Salinity ~ mois, test="shapiro.test", data=Station_2)
```
p-values < 0.05, for Salinity in station 2 $H_0$ is rejected, the data does not follow a normal distribution.

### Test de normalité: SST ~ mois
```{r}
normalityTest(SST ~ mois, test="shapiro.test", data=Station_2)
```
p-values < 0.05, for Sea surface temperature in station 2 $H_0$ is rejected, the data does not follow a normal distribution. 

-Homocedascity. 

We will use Levene's test, 

We can form the following hypothesis :

$H_0 : \sigma^2{january}=\sigma^2{february}=\cdots=\sigma^2{december}$
$H_1 : \sigma^2_i \neq \sigma^2_j$

### Test de Levene: O2 ~ mois
```{r}
Tapply(O2 ~ mois, var, na.action=na.omit, data=Station_2) 
  # variances by group
leveneTest(O2 ~ mois, data=Station_2, center="median")
```
p-value = 0.0000001182 < 0.05, so $H_0$ is rejected, $\sigma^2$ are not equal from month to month considering the O2 concentration in $mmol/m^3$ in station 2. 

### Test de Levene: Salinity ~ mois
```{r}
Tapply(Salinity ~ mois, var, na.action=na.omit, data=Station_2) 
  # variances by group
leveneTest(Salinity ~ mois, data=Station_2, center="median")
```
p-value = 1.254e-13 < 0.05, so $H_0$ is rejected, $\sigma^2$ are not equal from month to month considering the Salinity in station 2.

### Test de Levene: SST ~ mois
```{r}
Tapply(SST ~ mois, var, na.action=na.omit, data=Station_2) 
  # variances by group
leveneTest(SST ~ mois, data=Station_2, center="median")
```
p-value = 3.902e-15 < 0.05, so $H_0$ is rejected, $\sigma^2$ are not equal from month to month considering the sea surface temperature in station 2.

Because $\sigma^2$ aren't equal for the data, we have to use a non parametric test on mean. The Student test allows us to do so, we will use it in a paired and two sided configuration. 

#Relation between the temperature and O2 in station 2.

We form the following hypothesis :

$H_0 : \mu_{O2}=\mu_{SST}$
$H_1 : \mu_{O2} \neq \mu_{SST}$

### Paired t-Test: O2, SST
```{r}
with(Station_2, (t.test(O2, SST, alternative='two.sided', conf.level=.95, 
  paired=TRUE)))
```
p-value = 2.2e-16 < 0.05, so $H_0$ is rejected, there is a significant difference between $\mu{O2}$ and $\mu{SST}$ in station 2.

Before looking for correlation we must check the linear regression of our data through a dispersion plot.

```{r}
lrstation2.O2_SST <- lm(Station_2$O2 ~Station_2$SST)
plot(lrstation2.O2_SST, which = 1)
```
Based on this plot, it is reasonable to conclude that the data supports a linear relationship between the O2 concentration in $mmol/m^3$ and sea surface temperature (SST) at Station 2.

$H_0$ : there is no correlation between the Salinity and Temperature in station 1 $\rho_s = 0$.
$H_1$ : there is a correlation between the Salinity and temperature in station 1 $\rho_s \neq 0$.

### Correlation Test: O2, SST
```{r}
with(Station_2, cor.test(O2, SST, alternative="two.sided", 
  method="spearman"))
```
p-value = 2.2e-16 < 0.05, so $H_0$ is rejected. We can safely assume that there is a correlation between O2 concentration and Temperature in Station 2. The $\rho_s = -0.84$ we can assume a strong negative correlation. 

#Relation between the temperature and Salinity in station 2.

We form the following hypothesis :

$H_0 : \mu_{Salinity}=\mu_{SST}$
$H_1 : \mu_{Salinity} \neq \mu_{SST}$

### Paired t-Test: Salinity, SST
```{r}
with(Station_2, (t.test(Salinity, SST, alternative='two.sided', 
  conf.level=.95, paired=TRUE)))
```
p-value = 2.2e-16 < 0.05, so $H_0$ is rejected, there is a significant difference between $\mu{Salinity}$ and $\mu{SST} $in station 2. 

Before looking for correlation we must check the linear regression of our data through a dispersion plot.

```{r}
lrstation2.So_SST <- lm(Station_2$Salinity ~Station_2$SST)
plot(lrstation2.So_SST, which = 1)
```
Based on this plot, it is reasonable to conclude that the data supports a linear relationship between the salinity and sea surface temperature (SST) at Station 2.

$H_0$ : there is a correlation between the Salinity and Temperature in station 2 $\rho_s = 0$.
$H_1$ : there is no correlation between the Salinity and temperature in station 2 $\rho_s \neq 0$.

### Correlation Test: Salinity, SST
```{r}
with(Station_2, cor.test(Salinity, SST, alternative="two.sided", 
  method="spearman"))
```

p-value = 0.00114 < 0.05, so $H_0$ is rejected. We can safely assume that there is a correlation between Salinity and Temperature in Station 2. However as $\rho_s = 0.13$ this correlation is small.


## Comparative Analysis of variables between stations.
  -**Oxygen**
We are looking for a correlation between the O2 in Station 1 and Station 2.
```{r, include=FALSE}
Oxygen <- data.frame(Oxygen_1$time,Oxygen_1$o2,Oxygen_2$o2)
Oxygen <- setNames(Oxygen, c("date","O2.station.1","O2.station.2"))
Oxygen <- Oxygen |>
  mutate(mois = format(date, "%m"))
Oxygen <- within(Oxygen, {
  mois <- as.factor(mois)
})
```

# Graphic representation of O2 in both Station. 

```{r}
ggplot(Oxygen, aes(x=date)) + 
  geom_line(aes(y=O2.station.1, color = "O2.station.1"), linewidth = 1) + 
  geom_line(aes(y=O2.station.2, color = "O2.station.2"), linewidth = 1) + 
  labs(title = "Graphic representation of O2 between the two station", x = "Time", 
       y = "O2 in mg/L") +
  scale_color_manual(name = "Legend", values = c("O2.station.1"="green", "O2.station.2"="blue"))+
  theme_minimal()
```

#Normality test.

-Graphical Analysis.

### Quantile-Comparison Plot: O2.station.1
```{r}
with(Oxygen, qqPlot(O2.station.1, dist="norm", id=list(method="y", n=2, 
  labels=rownames(Oxygen)), groups=mois))
```

### Quantile-Comparison Plot: O2.station.2
```{r}
with(Oxygen, qqPlot(O2.station.2, dist="norm", id=list(method="y", n=2, 
  labels=rownames(Oxygen)), groups=mois))
```

On a graphical Analysis of the Q-Q plot we can assume that the data most likely follows a normal distribution. 

$H_0$ : The data follows a normal distribution.
$H_1$ : The data does not follow a normal distribution.

### Test de normalité: O2.station.1 ~ mois
```{r, include=FALSE}
normalityTest(O2.station.1 ~ mois, test="shapiro.test", data=Oxygen)
```
For the data of station 1, the data follows a normal distribution for each month. Therefore $H_0$ is accepted. 

### Test de normalité: O2.station.2 ~ mois
```{r, include=FALSE}
normalityTest(O2.station.2 ~ mois, test="shapiro.test", data=Oxygen)
```
For the data of station 1, the data follows a normal distribution for each month. Therefore $H_0$ is accepted. 

#Homocedascity.

We have a sample size > to 30, and normality of the data is proved.

We can form the following hypothesis :

$H_0 : \sigma^2{january}=\sigma^2{february}=\cdots=\sigma^2{december}$
$H_1 : \sigma^2_i \neq \sigma^2_j$

### Bartlett's Test: O2.station.1 ~ mois
```{r, include=FALSE}
Tapply(O2.station.1 ~ mois, var, na.action=na.omit, data=Oxygen) # variances by group
bartlett.test(O2.station.1 ~ mois, data=Oxygen)
```

### Bartlett's Test: O2.station.2 ~ mois
```{r, include=FALSE}
Tapply(O2.station.2 ~ mois, var, na.action=na.omit, data=Oxygen) # variances by group
bartlett.test(O2.station.2 ~ mois, data=Oxygen)
```

For both p-value < 0.05, So $H_0$ is rejected, the $\sigma^2$ between month are different between each month.

Because $\sigma^2$ aren't equal for the data, we have to use a non parametric test on mean. The Student test alows us to do so, we will use it in a paired and two sided configuration. 

We form the following hypothesis :

$H_0 : \mu_{station1}=\mu_{station2}$
$H_1 : \mu_{station1}=\mu_{station2}$

### Paired t-Test: O2.station.1, O2.station.2
```{r, include=FALSE}
with(Oxygen, (t.test(O2.station.1, O2.station.2, alternative='two.sided', conf.level=.95, 
  paired=TRUE)))
```

$H_0$ is rejected as p-value < 0.05, which means $\mu_i \neq \mu_j$.
Before looking for correlation we must check the linear regression of our data through a dispersion plot.

```{r}
lrO2 <- lm(Oxygen$O2.station.1~Oxygen$O2.station.2)
plot(lrO2, which = 1)
```
We can observe no particular patterns so we can assume the data is linear, this allows us to use a Spearman correlation test in order to check a possible correlation. 
We can form the following hypothesis :

$H_0$ : there is no correlation between the O2 concentration in station 1 and 2 $\rho_s = 0$.
$H_1$ : there is a correlation between the O2 concentration in station 1 and 2 $\rho_s \neq 0$.

### Correlation Test: O2.station.1, O2.station.2
```{r}
with(Oxygen, cor.test(O2.station.1, O2.station.2, alternative="two.sided", method="spearman"))
```

As the p-value < 0.05, the $H_0$ is rejected. We affirm there is a relation of correlation between the concentration of O2 in station 1 and 2,as $\rho_s = 0.71$ this correlation is positive.

  -**Salinity**
```{r, include=FALSE}
Salinity <- data.frame(Salinity_1$time,Salinity_1$so,Salinity_2$so)
Salinity <- setNames(Salinity, c("date","Salinity.station.1","Salinity.station.2"))
Salinity <- Salinity |>
  mutate(mois = format(date, "%m"))
Salinity <- within(Salinity, {
  mois <- as.factor(mois)
})
```

# Graphic representation of Salinity in both stations. 

```{r}
ggplot(Salinity, aes(x=date)) + 
  geom_line(aes(y=Salinity.station.1, color = "Salinity.station.1"), linewidth = 1) + 
  geom_line(aes(y=Salinity.station.2, color = "Salinity.station.2"), linewidth = 1) + 
  labs(title = "Graphic representation of Salinity between the two station", x = "Time", 
       y = "O2 in mg/L") +
  scale_color_manual(name = "Legend", values = c("Salinity.station.1"="orange", "Salinity.station.2"="red"))+
  theme_minimal()
```

# Normality test.

-Graphical Analysis. 

### Quantile-Comparison Plot: Salinity.station.1
```{r}
with(Salinity, qqPlot(Salinity.station.1, dist="norm", id=list(method="y", 
  n=2, labels=rownames(Salinity)), groups=mois))
```

### Quantile-Comparison Plot: Salinity.station.2
```{r}
with(Salinity, qqPlot(Salinity.station.2, dist="norm", id=list(method="y", 
  n=2, labels=rownames(Salinity)), groups=mois))
```

On a graphical Analysis of the Q-Q plot we can assume that the data most likely follows a normal distribution.

$H_0$ : The data follows a normal distribution.
$H_1$ : The data does not follow a normal distribution.

### Test de normalité: Salinity.station.1 ~ mois
```{r, include=FALSE}
normalityTest(Salinity.station.1 ~ mois, test="shapiro.test", data=Salinity)
```

### Test de normalité: Salinity.station.2 ~ mois
```{r, include=FALSE}
normalityTest(Salinity.station.2 ~ mois, test="shapiro.test", data=Salinity)
```
We can reject $H_0$, as for several month th data does not follow a normal distribution. 

#Homocedascity.

We have a sample size > to 30, and normality of the data is proved. Has the data doesn't follow a normal distribution, we can use a Levene's test as these one is more robust against data without a normal distribution. 

We can form the following hypothesis :

$H_0 : \sigma^2{january}=\sigma^2{february}=\cdots=\sigma^2{december}$
$H_1 : \sigma^2_i \neq \sigma^2_j$

### Test de Levene: Salinity.station.1 ~ mois
```{r, include=FALSE}
Tapply(Salinity.station.1 ~ mois, var, na.action=na.omit, data=Salinity) 
  # variances by group
leveneTest(Salinity.station.1 ~ mois, data=Salinity, center="median")
```

### Test de Levene: Salinity.station.2 ~ mois
```{r, include=FALSE}
Tapply(Salinity.station.2 ~ mois, var, na.action=na.omit, data=Salinity) 
  # variances by group
leveneTest(Salinity.station.2 ~ mois, data=Salinity, center="median")
```

For both test, p-value < 0.05 so $H_0$ is rejected. There is a significant difference between one or more $\sigma^2$ for the data we use.

Because $\sigma^2$ aren't equal for the data, we have to use a non parametric test on mean. The Student test alows us to do so, we will use it in a paired and two sided configuration. 

We form the following hypothesis :

$H_0 : \mu_{station1}=\mu_{station2}$
$H_1 : \mu_{station1}=\mu_{station2}$

### Paired t-Test: Salinity.station.1, Salinity.station.2
```{r, include=FALSE}
with(Salinity, (t.test(Salinity.station.1, Salinity.station.2, 
  alternative='two.sided', conf.level=.95, paired=TRUE)))
```

We observe that p-value < 0.05, so $H_1$ is accepted and there is a significant difference between the means of station 1 and 2. 

We are looking for a correlation so before hand we must look at the linearity of the data. in order to do so we use the same method as for **O2**.

```{r}
lrSo <- lm(Salinity$Salinity.station.1 ~Salinity$Salinity.station.2)
plot(lrSo,which = 1)
```

We can observe no particular patterns so we can assume the data is linear, this allows us to use a Spearman correlation test in order to check a possible correlation. 
We can form the following hypothesis :

$H_0$ : there is a correlation between the Salinity concentration in station 1 and 2 $\rho_s = 0$.
$H_1$ : there is no correlation between the Salinity concentration in station 1 and 2 $\rho_s \neq 0$.

### Correlation Test: Salinity.station.1, Salinity.station.2
```{r}
with(Salinity, cor.test(Salinity.station.1, Salinity.station.2, 
  alternative="two.sided", method="spearman"))
```

The p-value is 0.5522, according to this we can accept $H_0$ and conclude that there is no correlation between the salinity in station 1 and station 2. The correlation factor $\rho_s$ = 0.07 making any possible correlation to weak to be proven. 

  -**SST**
  
```{r, include=FALSE}
SST <- data.frame(SST_1$time,SST_1$thetao,SST_2$thetao)
SST <- setNames(SST,c("date","SST.station.1","SST.station.2"))
SST <- SST |>
  mutate(mois = format(date, "%m"))
SST <- within(SST, {
  mois <- as.factor(mois)
})
```

# Graphic representation of Temperature in both stations.

```{r}
ggplot(Salinity, aes(x=date)) + 
  geom_line(aes(y=SST$SST.station.1, color = "SST.station.1"), linewidth = 1) + 
  geom_line(aes(y=SST$SST.station.2, color = "SST.station.2"), linewidth = 1) + 
  labs(title = "Graphic representation of Salinity between the two station", x = "Time", 
       y = "O2 in mmol/m3") +
  scale_color_manual(name = "Legend", values = c("SST.station.1"="magenta", "SST.station.2"="purple"))+
  theme_minimal()
```

#Normality test.

-Graphical Analysis.

### Quantile-Comparison Plot: SST.station.1
```{r}
with(SST, qqPlot(SST.station.1, dist="norm", id=list(method="y", n=2, 
  labels=rownames(SST)), groups=mois))
```

### Quantile-Comparison Plot: SST.station.2
```{r}
with(SST, qqPlot(SST.station.2, dist="norm", id=list(method="y", n=2, 
  labels=rownames(SST)), groups=mois))
```

From the graphical analysis, we can expect the data to follow a normal distribution. To confirm this we do a Shapiro-Wilk normality test.

We form the following hypothesis :

$H_0$ : the data follow a normal distribution.
$H_1$ : the data does not follow a normal distribution.

### Test de normalité: SST.station.1 ~ mois
```{r, include=FALSE}
normalityTest(SST.station.1 ~ mois, test="shapiro.test", data=SST)
```

### Test de normalité: SST.station.2 ~ mois
```{r, include=FALSE}
normalityTest(SST.station.2 ~ mois, test="shapiro.test", data=SST)
```

None of the p-value are inferior to 0.05 so $H_0$ is accepted, the data follows a normal distribution.

#Homocedascity.

We have a sample size > to 30, and normality of the data is proved. Has the data does follow a normal distribution, we can use a Bartlett test or Levene's test as these (more robust). 

We can form the following hypothesis :

$H_0 : \sigma^2{january}=\sigma^2{february}=\cdots=\sigma^2{december}$
$H_1 : \sigma^2_i \neq \sigma^2_j$

### Bartlett's Test: SST.station.1 ~ mois
```{r, include=FALSE}
Tapply(SST.station.1 ~ mois, var, na.action=na.omit, data=SST) 
  # variances by group
bartlett.test(SST.station.1 ~ mois, data=SST)
```

### Bartlett's Test: SST.station.2 ~ mois
```{r, include=FALSE}
Tapply(SST.station.2 ~ mois, var, na.action=na.omit, data=SST) 
  # variances by group
bartlett.test(SST.station.2 ~ mois, data=SST)
```

As the results of the Bartlett test show, for station 1 p-value < 0.05 and the same for station 2. $H_0$ is rejected. There is a significant difference between one or more $\sigma^2$ for the data we use.

Because $\sigma^2$ aren't equal for the data, we have to use a non parametric test on mean. The Student test alows us to do so, we will use it in a paired and two sided configuration. 

We form the following hypothesis :

$H_0 : \mu_{station1}=\mu_{station2}$
$H_1 : \mu_{station1}=\mu_{station2}$

### Paired t-Test: SST.station.1, SST.station.2
```{r, include=FALSE}
with(SST, (t.test(SST.station.1, SST.station.2, alternative='two.sided', 
  conf.level=.95, paired=TRUE)))
```

The p-value is 2.2e-16, which is inferior to 0.05. $H_1$ is accepted, there is significant difference between the $\mu$ of each variables.

We are looking for a correlation so before hand we must look at the linearity of the data. in order to do so we use the same method as for **SST**.

```{r}
lrSST <- lm(SST$SST.station.1 ~SST$SST.station.2)
plot(lrSST,which = 1)
```
We can observe no particular patterns so we can assume the data is linear, this allows us to use a Spearman correlation test in order to check a possible correlation. 
We can form the following hypothesis :

$H_0$ : there is no correlation between the temperature concentration in station 1 and 2 $\rho_s = 0$.
$H_1$ : there is a correlation between the temperature concentration in station 1 and 2 $\rho_s \ neq 0$.

### Correlation Test: SST.station.1, SST.station.2
```{r}
with(SST, cor.test(SST.station.1, SST.station.2, alternative="two.sided", 
  method="spearman"))
```

The p-value is 2.2e-16, inferior to 0.05. $H_0$ is rejected, we can safely assume there is a correlation between the temperature in station 1 and 2 for the year 2024. The correlation factor $\rho_s = 0.87$ suggesting a strong correlation. 

#**Discussion**

####Report Organization
-Introductiion
-Data and Methods
-Discussion
-Conclusion
