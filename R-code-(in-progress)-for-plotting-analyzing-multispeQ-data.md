## Welcome to the photosynQ_R_code wiki!

```{r}

library(ggplot2)
library(dplyr)
library(ggpubr)

setwd("C:/Analysis/R_analysis/photosynq")
ps <- read.csv("2024_05_15_wisteriana_photosynQ.csv", header=T)

df.summary <- ps %>%
    group_by(species) %>%
    summarise(
        sdphi2 = sd(Phi2, na.rm = TRUE),
        phi2 = mean(Phi2),
		sdphinpq = sd(PhiNPQ, na.rm = TRUE),
		phinpq = mean(PhiNPQ),
		sdspad = sd(SPAD, na.rm = TRUE),
		spad = mean(SPAD),
		count = length(species)
    )
df.summary

### With SD
df.summary <- ps %>%
    group_by(species) %>%
    summarise(
        sdphi2 = sd(Phi2, na.rm = TRUE),
        phi2 = mean(Phi2),
		sdphinpq = sd(PhiNPQ, na.rm = TRUE),
		phinpq = mean(PhiNPQ),
		sdspad = sd(SPAD, na.rm = TRUE),
		spad = mean(SPAD),
		chl = mean(chl_content),
		sdchl = sd(chl_content, na.rm = TRUE),
		count = length(species)
    )
df.summary

### With SE
df.summary <- ps %>%
    group_by(species) %>%
    summarise(
        sdphi2 = se(Phi2, na.rm = TRUE),
        phi2 = mean(Phi2),
		sdphinpq = se(PhiNPQ, na.rm = TRUE),
		phinpq = mean(PhiNPQ),
		sdspad = se(SPAD, na.rm = TRUE),
		spad = mean(SPAD),
		chl = mean(chl_content),
		sdchl = se(chl_content, na.rm = TRUE),
		count = length(species)
    )
df.summary


phi2npq <- ggplot(data = df.summary, mapping = aes(phi2, phinpq)) +
    geom_point(aes(color = species, size = count)) +   
	geom_errorbar(aes(xmin = phi2 - sdphi2, xmax = phi2 + sdphi2), width = .025) +
	geom_errorbar(aes(ymin = phinpq - sdphinpq, ymax = phinpq + sdphinpq), width = .025) +
	ggtitle("Phi2 vs PhiNPQ")

phi2spad <- ggplot(data = df.summary, mapping = aes(phi2, spad)) +
    geom_point(aes(color = species, size = count)) +   
	geom_errorbar(aes(xmin = phi2 - sdphi2, xmax = phi2 + sdphi2), width = .025) +
	geom_errorbar(aes(ymin = spad - sdspad, ymax = spad + sdspad), width = .025) +
	ggtitle("Phi2 vs SPAD")


phi2chl <- ggplot(data = df.summary, mapping = aes(phi2, chl)) +
    geom_point(aes(color = species, size = count)) +   
	geom_errorbar(aes(xmin = phi2 - sdphi2, xmax = phi2 + sdphi2), width = .025) +
	geom_errorbar(aes(ymin = chl - sdchl, ymax = chl + sdchl), width = .025) +
	ggtitle("Phi2 vs Chlorophyll content (mg/m^2)")

ggarrange(phi2npq, phi2spad, phi2chl, ncol = 3, common.legend = TRUE)

library(dplyr)
library(tidyr)

ps %>%
  group_by(species) %>%
  summarise(
	mean = ~mean(., na.rm = T),
    sd = ~sd(., na.rm = T),
    Count = ~n())




ggplot(ps, aes(fill=PhiNPQ, y=Phi2, x=species)) + 
    geom_bar(position="stack", stat="identity")


## Plotting values one at a time
ggplot(ps,aes(y=chl_content, x=species, fill=species))+
    stat_summary(fun.y="mean", geom="bar",position="dodge")+
    stat_summary(fun.data = mean_se, geom = "errorbar", position="dodge",width=.8)
	
library(rstatix)

p3 <- ggplot(ps, aes(x = species, y = log(chl_content), fill = species)) + geom_boxplot(outlier.shape = NA) + geom_jitter(width = 0.2) + theme(legend.position="top")
p3


p4 <- ggplot(ps, aes(chl_content, Phi2, colour = species)) + geom_point(size = 3) + 
    geom_smooth(method = "lm", aes(fill = species), alpha = 0.1) + theme(legend.position="top")
	
```