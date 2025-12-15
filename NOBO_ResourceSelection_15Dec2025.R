# read in packages 
library(dotwhisker); library(AICcmodavg); library(lme4);library(tidyr)

# set working directory
setwd("C:/Users/User/Desktop/ResSel_NOBO_15Dec2025/")

# read in NOBO data (note: variables are scaled)
nobo_c = read.csv("./nc_nobos.csv")

## Models ----
#### Annual Model ----
all_mod_fixedcourse = glmer(response ~ DTN_road + DTN_bf + ndvi + burn_stat + course + (1|Bird.ID), family = binomial, data = nobo_c,  
                            control=glmerControl(optimizer="bobyqa",optCtrl=list(maxfun=2e5)))

##### Figure ---- 
# dot whisker plot with editing 
Fig1_all = dwplot(all_mod_fixedcourse, 
                  ci = 0.95, 
                  dodge_size = .5, 
                  show_intercept = FALSE, 
                  model_order = NULL, 
                  dot_args = list(size = 2, alpha = 1),
                  whisker_args = list(size = .5, colour = "grey3"),
                  vline = geom_vline(xintercept = 0, linetype = 2, colour ="grey8", linewidth = 3), 
                  vars_order = c("DTN_bf", "burn_stat","ndvi", "DTN_road")) %>% 
  relabel_predictors(
    c(
      DTN_bf = "DTN Brood Field",
      DTN_road = "DTN Road",
      ndvi = "NDVI", 
      burn_stat = "Burn Status")
  ) +
  theme_bw() + xlab("β +/- 95% CI") + ylab("") + 
  scale_color_discrete(name = "Model", labels = c("Annual"), type = c('green4', 'slateblue4'))  

Fig1_all + xlim(c(-.8,.8)) + coord_flip() +
  theme(text = element_text(size=30),
        axis.text.x = element_text(angle=25, hjust=1), 
        legend.text = element_text(size = 25))

#### Breeding vs nonbreeding ----
# Subset to just the breeding season
breeding22 <- nobo_c[nobo_c$Date >= "2022-04-01" & nobo_c$Date <= "2022-09-30", ]
breeding23 <- nobo_c[nobo_c$Date >= "2023-04-01" & nobo_c$Date <= "2023-09-30", ] 
breeding24 = nobo_c[nobo_c$Date >= "2024-04-01" & nobo_c$Date <= "2024-09-30", ]
breeding = rbind(breeding22, breeding23, breeding24)

# Subset to just the nonbreeding season 
non_breeding1 = nobo_c[nobo_c$Date >= "2022-01-01" & nobo_c$Date <= "2022-03-31", ]
non_breeding2 = nobo_c[nobo_c$Date >= "2022-10-01" & nobo_c$Date <= "2023-03-31", ]
non_breeding3 = nobo_c[nobo_c$Date >= "2023-10-01" & nobo_c$Date <= "2024-03-31", ]
nonbreeding = rbind(non_breeding1, non_breeding2, non_breeding3)

# model
nonbreeding_mod = glmer(response ~ DTN_road + DTN_bf + ndvi + burn_stat + course + (1|Bird.ID), family = binomial, data = nonbreeding, 
                        control=glmerControl(optimizer="bobyqa",optCtrl=list(maxfun=2e5))) #  increase the amount of iterations
breeding_mod = glmer(response ~ DTN_road +  DTN_bf + ndvi + burn_stat + course + (1|Bird.ID), family = binomial, data = breeding,
                     control=glmerControl(optimizer="bobyqa",optCtrl=list(maxfun=2e5)))

##### Figure ----
# A basic dot whisker plot without editing anything 
fig_a = dwplot(list(breeding_mod, nonbreeding_mod))
fig_a
brVSnb_mods = list(breeding_mod, nonbreeding_mod)

# dot whisker plot with editing 
Figa_biannual = dwplot(brVSnb_mods,
                       ci = 0.95, 
                       dodge_size = .6, 
                       show_intercept = FALSE, 
                       model_order = NULL, 
                       dot_args = list(size = 7),
                       whisker_args = list(size = 1, colour = "grey3"),
                       vline = geom_vline(xintercept = 0, linetype = 2, colour ="black", size = 3), 
                       vars_order = c("DTN_bf", "burn_stat","ndvi", "DTN_road")) %>% 
  relabel_predictors(
    c(
      DTN_bf = "DTN Brood Field",
      DTN_road = "DTN Road",
      ndvi = "NDVI", 
      burn_stat = "Burn Status")
  ) +
  
  theme_bw() + xlab("β +/- 95% CI") + ylab("") + 
  scale_color_discrete(name = "Model", labels = c("Breeding", "Non-breeding"), type = c('green4', 'cornflowerblue')) 

Figa_biannual + xlim(c(-.9,.8)) + coord_flip()+
  theme(text = element_text(size=30),
        axis.text.x = element_text(angle=25, hjust=1), 
        legend.text = element_text(size = 25))

#### Daily Moving Window  ----
# pull in 30 day lookuptable and add it to nobo
day30 <- read.csv("./30DayWindowtable.csv")
day30 <- day30[,1:31] # remove weird extra blank columns

# blank table to hold results
BigDataFrame <- data.frame("ordinal" = 0, 
                           "DTN_road" = 0, "DTN_road_SE" = 0,
                           "DTN_bf" = 0, "DTN_bf_SE" = 0,
                           "ndvi" = 0, "ndvi_SE" = 0,
                           "burn_stat" = 0, "burn_stat_SE" = 0)
##### ForLoop ----
# create the daily moving window  
for(i in 1:365){
  #i= 209
  DesiredDates <- subset(day30, ordinal == i)
  subset_i <- subset(nobo_c, ordinal == DesiredDates[,2] |
                       ordinal == DesiredDates[,3] |
                       ordinal == DesiredDates[,4] |
                       ordinal == DesiredDates[,5] |
                       ordinal == DesiredDates[,6] |
                       ordinal == DesiredDates[,7] |
                       ordinal == DesiredDates[,8] |
                       ordinal == DesiredDates[,9] |
                       ordinal == DesiredDates[,10] |
                       ordinal == DesiredDates[,11] |
                       ordinal == DesiredDates[,12] |
                       ordinal == DesiredDates[,13] |
                       ordinal == DesiredDates[,14] |
                       ordinal == DesiredDates[,15] |
                       ordinal == DesiredDates[,16] |
                       ordinal == DesiredDates[,17] |
                       ordinal == DesiredDates[,18] |
                       ordinal == DesiredDates[,19] |
                       ordinal == DesiredDates[,20] |
                       ordinal == DesiredDates[,21] |
                       ordinal == DesiredDates[,22] |
                       ordinal == DesiredDates[,23] |
                       ordinal == DesiredDates[,24] |
                       ordinal == DesiredDates[,25] |
                       ordinal == DesiredDates[,26] |
                       ordinal == DesiredDates[,27] |
                       ordinal == DesiredDates[,28] |
                       ordinal == DesiredDates[,29] |
                       ordinal == DesiredDates[,30] |
                       ordinal == DesiredDates[,31])
  
  mod1 = glmer(response ~ DTN_road + DTN_bf + ndvi + burn_stat + course + (1|Bird.ID), family = binomial, data = subset_i, 
               control=glmerControl(optimizer="bobyqa",optCtrl=list(maxfun=2e5))) # runs a model for every day of the year with a telemetry data set comprised of 14 days before, focal day, and 14 days after 
  sum1 <- summary(mod1)
  newrow <- c(i,
              sum1$coefficients[2,1],sum1$coefficients[2,2],
              sum1$coefficients[3,1],sum1$coefficients[3,2],
              sum1$coefficients[4,1],sum1$coefficients[4,2],
              sum1$coefficients[5,1],sum1$coefficients[5,2],
              sum1$coefficients[6,1],sum1$coefficients[6,2],
              sum1$coefficients[7,1],sum1$coefficients[7,2],
              sum1$coefficients[8,1],sum1$coefficients[8,2])
  BigDataFrame <- rbind(BigDataFrame, newrow)
  print(paste0("Day ", i, " is done"))
}

# take the data frame and remove the first row 
BigDataFrame = BigDataFrame[2:366,]


##### Confidence Intervals ----

# DTN_road 
BigDataFrame$DTN_road_UCI = BigDataFrame$DTN_road + (1.96 * BigDataFrame$DTN_road_SE) # upper CI 
BigDataFrame$DTN_road_LCI = BigDataFrame$DTN_road - (1.96 * BigDataFrame$DTN_road_SE) # lower CI 
# ndvi
BigDataFrame$ndvi_UCI = BigDataFrame$ndvi + (1.96 * BigDataFrame$ndvi_SE) # upper CI 
BigDataFrame$ndvi_LCI = BigDataFrame$ndvi - (1.96 * BigDataFrame$ndvi_SE) # lower CI 
# DTN_bf
BigDataFrame$DTN_bf_UCI = BigDataFrame$DTN_bf + (1.96 * BigDataFrame$DTN_bf_SE) # upper CI 
BigDataFrame$DTN_bf_LCI = BigDataFrame$DTN_bf - (1.96 * BigDataFrame$DTN_bf_SE) # lower CI 
# burn_stat
BigDataFrame$burn_stat_UCI = BigDataFrame$burn_stat + (1.96 * BigDataFrame$burn_stat_SE) # upper CI 
BigDataFrame$burn_stat_LCI = BigDataFrame$burn_stat - (1.96 * BigDataFrame$burn_stat_SE) # lower CI 

## start new graphics frame
plot.new()
par(mar = c(5, 5, 5, 5)) # Set the margin on all sides to 2

par(mfrow = c(2,2))

##### Figures ----
# NDVI
ndvi_fig = plot(x = BigDataFrame$ordinal, y = BigDataFrame$ndvi, xlim = c(0, 365), 
                ylim = c(-0,1), type = 'l', xlab = "Ordinal Date", ylab = "NDVI (Beta +/- 95% CI)", 
                cex.lab=2,
                cex.axis = 1.7 #change font size of axis labels
                
) +
  polygon(c(rev(BigDataFrame$ordinal), BigDataFrame$ordinal), c(rev(BigDataFrame$ndvi_UCI), BigDataFrame$ndvi_LCI), col = 'darkseagreen1', border = NA) +
  lines(BigDataFrame$ordinal, y = BigDataFrame$ndvi_UCI, lty = 'solid', col = 'darkgreen', lwd = 1.5) + 
  lines(BigDataFrame$ordinal, y = BigDataFrame$ndvi_LCI, lty = 'solid', col = 'darkgreen', lwd = 1.5) +
  lines(BigDataFrame$ordinal, y = BigDataFrame$ndvi, lty = 'solid', col = 'black', lwd = 2)  +
  abline(h= 0, col = "darkblue", lty = "dashed", lwd = 3)


# Burn Status
burn_stat_fig = plot(x = BigDataFrame$ordinal, y = BigDataFrame$burn_stat, xlim = c(0, 365), 
                     ylim = c(-1.5,0.8), type = 'l', xlab = "Ordinal Date", ylab = "% Burn (Beta +/- 95% CI)", 
                     cex.lab=2,
                     cex.axis = 1.7 #change font size of axis labels
) +
  polygon(c(rev(BigDataFrame$ordinal), BigDataFrame$ordinal), c(rev(BigDataFrame$burn_stat_UCI), BigDataFrame$burn_stat_LCI), col = 'darkseagreen1', border = NA) +
  lines(BigDataFrame$ordinal, y = BigDataFrame$burn_stat_UCI, lty = 'solid', col = 'darkgreen', lwd = 1.5) + 
  lines(BigDataFrame$ordinal, y = BigDataFrame$burn_stat_LCI, lty = 'solid', col = 'darkgreen', lwd = 1.5) +
  lines(BigDataFrame$ordinal, y = BigDataFrame$burn_stat, lty = 'solid', col = 'black', lwd = 2) +
  abline(h= 0, col = "darkblue", lty = "dashed", lwd = 3)


# DTN Road
par(mar = c(5, 5, 5, 5)) # Set the margin on all sides to 2

DTN_road_fig = plot(x = BigDataFrame$ordinal, y = BigDataFrame$DTN_road, xlim = c(0, 365), 
                    ylim = c(-1,0), type = 'l', xlab = "Ordinal Date", ylab = "DTN road (Beta +/- 95% CI)", 
                    cex.lab=2,
                    cex.axis = 1.7#change font size of axis labels
) +
  polygon(c(rev(BigDataFrame$ordinal), BigDataFrame$ordinal), c(rev(BigDataFrame$DTN_road_UCI), BigDataFrame$DTN_road_LCI), col = 'darkseagreen1', border = NA) +
  lines(BigDataFrame$ordinal, y = BigDataFrame$DTN_road_UCI, lty = 'solid', col = 'darkgreen', lwd = 1.5) + 
  lines(BigDataFrame$ordinal, y = BigDataFrame$DTN_road_LCI, lty = 'solid', col = 'darkgreen', lwd = 1.5) +
  lines(BigDataFrame$ordinal, y = BigDataFrame$DTN_road, lty = 'solid', col = 'black', lwd = 2) +
  abline(h= 0, col = "darkblue", lty = "dashed", lwd = 3)


# DTN Fallow
DTN_bf_fig = plot(x = BigDataFrame$ordinal, y = BigDataFrame$DTN_bf, xlim = c(0, 365), 
                  ylim = c(-0.5,0.0), type = 'l', xlab = "Ordinal Date", ylab = "% BF (Beta +/- 95% CI)", 
                  cex.lab=2,
                  cex.axis = 1.7 #change font size of axis labels
) +
  polygon(c(rev(BigDataFrame$ordinal), BigDataFrame$ordinal), c(rev(BigDataFrame$DTN_bf_UCI), BigDataFrame$DTN_bf_LCI), col = 'darkseagreen1', border = NA) +
  lines(BigDataFrame$ordinal, y = BigDataFrame$DTN_bf_UCI, lty = 'solid', col = 'darkgreen', lwd = 1.5) + 
  lines(BigDataFrame$ordinal, y = BigDataFrame$DTN_bf_LCI, lty = 'solid', col = 'darkgreen', lwd = 1.5) +
  lines(BigDataFrame$ordinal, y = BigDataFrame$DTN_bf, lty = 'solid', col = 'black', lwd = 2) +
  abline(h= 0, col = "darkblue", lty = "dashed", lwd = 3)