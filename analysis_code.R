##########
# Set-Up #
##########

# ENSURE THIS FILE AND THE DATA FILE ARE IN THE SAME DIRECTORY
# THEN IN R-STUDIO: SESSION > SET WORKING DIRECTORY > TO SOURCE FILE LOCATION

rm(list=ls())

# Load necessary packages 
library(plyr)
library(dplyr)
library(tidyverse)
library(brms)
library(ggplot2)
library(ggsignif)
library(lattice)
library(grid)

####################
# Graphing Globals #
####################

# Color Palette and Position Dodge 
plotPalette <- c("#377EB8FF", "#E41A1CFF", "#FF9900", "#669900", "#F0E442", "#0072B2", "#D55E00", "#CC79A7")
pd <- position_dodge(0.2)

################
# SSE Function #
################
# summarySE
summarySE <- function(data=NULL, measurevar, groupvars=NULL, na.rm=FALSE,
                      conf.interval=.95, .drop=TRUE) {
  require(plyr)
  
  # New version of length which can handle NA's: if na.rm==T, don't count them
  length2 <- function (x, na.rm=FALSE) {
    if (na.rm) sum(!is.na(x))
    else       length(x)
  }
  
  # This does the summary. For each group's data frame, return a vector with
  # N, mean, and sd
  datac <- ddply(data, groupvars, .drop=.drop,
                 .fun = function(xx, col) {
                   c(N    = length2(xx[[col]], na.rm=na.rm),
                     mean = mean   (xx[[col]], na.rm=na.rm),
                     sd   = sd     (xx[[col]], na.rm=na.rm)
                   )
                 },
                 measurevar
  )
  
  # Rename the "mean" column    
  
  datac$se <- datac$sd / sqrt(datac$N)  # Calculate standard error of the mean
  
  # Confidence interval multiplier for standard error
  # Calculate t-statistic for confidence interval: 
  # e.g., if conf.interval is .95, use .975 (above/below), and use df=N-1
  ciMult <- qt(conf.interval/2 + .5, datac$N-1)
  datac$ci <- datac$se * ciMult
  
  return(datac)
}


#############
# Load Data #
#############

# Specify columns and read in the data
cols = c("time","subj","controller","number","element","cond","item","wordnumber","option 1", "option2","side","correct","rt","fulltext","withredo")
data_exp1 = read.csv('exp1_data.csv', header = 0, sep = ',', comment.char = '#')
data_exp2 = read.csv('exp2_data.csv', header = 0, sep = ',', comment.char = '#')
data_exp3 = read.csv('exp3_data.csv', header = 0, sep = ',', comment.char = '#')
data_exp4 = read.csv('exp4_data.csv', header = 0, sep = ',', comment.char = '#')
colnames(data_exp1) <-cols
colnames(data_exp2) <-cols
colnames(data_exp3) <-cols
colnames(data_exp4) <-cols

#################
# Data Cleaning #
#################

data_exp1 <- data_exp1 %>%
  mutate(subj = paste(subj, time),
         subj = factor(subj, levels = unique(subj),
                       labels = 1:length(unique(subj))))

data_exp2 <- data_exp2 %>%
  mutate(subj = paste(subj, time),
         subj = factor(subj, levels = unique(subj),
                       labels = 1:length(unique(subj))))

data_exp3 <- data_exp3 %>%
  mutate(subj = paste(subj, time),
         subj = factor(subj, levels = unique(subj),
                       labels = 1:length(unique(subj))))

data_exp4 <- data_exp4 %>%
  mutate(subj = paste(subj, time),
         subj = factor(subj, levels = unique(subj),
                       labels = 1:length(unique(subj))))

length(unique(data_exp1$subj))
length(unique(data_exp2$subj))
length(unique(data_exp3$subj))
length(unique(data_exp4$subj))

data1.cleaned <- data_exp1 %>% 
  # Group by factors of interest
  group_by(cond, wordnumber)%>% 
  # Optional Line to Filter out Particular Subject
  filter(!(subj %in% c("")),
         # Sanity Check that All Items in Data are in the Tested Conditions
         cond %in% c("EIOcong", "EIOincong", 
                     "EDOcong", "EDOincong")) %>%
  # Add in Columns for Labeling
  mutate(only = ifelse(cond %in% c("EIOcong", "EDOincong"),"match","mismatch"),
         context = ifelse(cond %in% c("EIOcong", "EDOcong"),"match","mismatch"),
  )

data2.cleaned <- data_exp2 %>% 
  # Group by factors of interest
  group_by(cond, wordnumber)%>% 
  # Optional Line to Filter out Particular Subject
  filter(!(subj %in% c("")),
         # Sanity Check that All Items in Data are in the Tested Conditions
         cond %in% c("EIOcong", "EIOincong", 
                     "EDOcong", "EDOincong")) %>%
  # Add in Columns for Labeling
  mutate(only = ifelse(cond %in% c("EDOcong", "EIOincong"),"match","mismatch"),
         context = ifelse(cond %in% c("EIOcong", "EDOcong"),"match","mismatch"),
  )

data3.cleaned <- data_exp3 %>% 
  # Group by factors of interest
  group_by(cond, wordnumber)%>% 
  # Optional Line to Filter out Particular Subject
  filter(!(subj %in% c("")),
         # Sanity Check that All Items in Data are in the Tested Conditions
         cond %in% c("EIOcong", "EIOincong", 
                     "EDOcong", "EDOincong")) %>%
  # Add in Columns for Labeling
  mutate(syntax = ifelse(cond %in% c("EIOcong", "EDOincong"),"match","mismatch"),
         context = ifelse(cond %in% c("EIOcong", "EDOcong"),"match","mismatch"),
  )

data4.cleaned <- data_exp4 %>% 
  # Group by factors of interest
  group_by(cond, wordnumber)%>% 
  # Optional Line to Filter out Particular Subject
  filter(!(subj %in% c("")),
         # Sanity Check that All Items in Data are in the Tested Conditions
         cond %in% c("EIOcong", "EIOincong", 
                     "EDOcong", "EDOincong")) %>%
  # Add in Columns for Labeling
  mutate(syntax = ifelse(cond %in% c("EIOcong", "EDOincong"),"match","mismatch"),
         context = ifelse(cond %in% c("EIOcong", "EDOcong"),"match","mismatch"),
  )


data1.cleaned <- data1.cleaned %>%
  mutate(correct = ifelse(correct == "yes", 1,
                          ifelse(correct == "no", 0, NA)))
data1.cleaned <- subset(data1.cleaned, data1.cleaned$correct == 1)

data2.cleaned <- data2.cleaned %>%
  mutate(correct = ifelse(correct == "yes", 1,
                          ifelse(correct == "no", 0, NA)))
data2.cleaned <- subset(data2.cleaned, data2.cleaned$correct == 1)

data3.cleaned <- data3.cleaned %>%
  mutate(correct = ifelse(correct == "yes", 1,
                          ifelse(correct == "no", 0, NA)))
data3.cleaned <- subset(data3.cleaned, data3.cleaned$correct == 1)

data4.cleaned <- data4.cleaned %>%
  mutate(correct = ifelse(correct == "yes", 1,
                          ifelse(correct == "no", 0, NA)))
data4.cleaned <- subset(data4.cleaned, data4.cleaned$correct == 1)


data1.cleaned <- data1.cleaned %>% 
  filter(rt>100 & rt<10000)

data2.cleaned <- data2.cleaned %>% 
  filter(rt>100 & rt<10000)

data3.cleaned <- data3.cleaned %>% 
  filter(rt>100 & rt<10000)

data4.cleaned <- data4.cleaned %>% 
  filter(rt>100 & rt<10000)


data1.cleaned <- data1.cleaned %>%
  mutate(logRT = log(rt))
data2.cleaned <- data2.cleaned %>%
  mutate(logRT = log(rt))
data3.cleaned <- data3.cleaned %>%
  mutate(logRT = log(rt))
data4.cleaned <- data4.cleaned %>%
  mutate(logRT = log(rt))


data1.cleaned$wordnumber <- as.numeric(data1.cleaned$wordnumber)
data2.cleaned$wordnumber <- as.numeric(data2.cleaned$wordnumber)
data3.cleaned$wordnumber <- as.numeric(data3.cleaned$wordnumber)
data4.cleaned$wordnumber <- as.numeric(data4.cleaned$wordnumber)

##############
# Define SSE #
##############

# Summaries for both raw and log RTs
sse1 <- summarySE(data = data1.cleaned,
                 measurevar = "rt",
                 groupvars = c("only", "context","cond", "wordnumber"),
                 na.rm = TRUE)

sse2 <- summarySE(data = data2.cleaned,
                  measurevar = "rt",
                  groupvars = c("only", "context","cond", "wordnumber"),
                  na.rm = TRUE)

sse3 <- summarySE(data = data3.cleaned,
                  measurevar = "rt",
                  groupvars = c("syntax", "context","cond", "wordnumber"),
                  na.rm = TRUE)

sse4 <- summarySE(data = data4.cleaned,
                  measurevar = "rt",
                  groupvars = c("syntax", "context","cond", "wordnumber"),
                  na.rm = TRUE)


###############
# Descriptive #
###############

#Graphs for remnant region
remnant_exp1 <- subset(sse1, wordnumber ==21)

ggplot(remnant_exp1, aes(x=context, y=mean, color=only)) +
  geom_point(position=position_dodge(.9), stat="identity") + theme_bw() +
  geom_errorbar(aes(ymin=mean-se, ymax=mean+se),
                width=.2,                    # Width of the error bars
                position=position_dodge(.9)) + theme(panel.grid.major = element_blank(),
                                                     panel.grid.minor = element_blank())+
  scale_y_continuous(limits = c(1100, 1800),breaks = seq(1100, 1800, by = 100))+
  ylab("Response Time (ms)")+ scale_color_manual(values = plotPalette)


remnant_exp2 <- subset(sse2, wordnumber ==21)

ggplot(remnant_exp2, aes(x=context, y=mean, color=only)) +
  geom_point(position=position_dodge(.9), stat="identity") + theme_bw() +
  geom_errorbar(aes(ymin=mean-se, ymax=mean+se),
                width=.2,                    # Width of the error bars
                position=position_dodge(.9)) + theme(panel.grid.major = element_blank(),
                                                     panel.grid.minor = element_blank())+
  scale_y_continuous(limits = c(1100, 1800),breaks = seq(1100, 1800, by = 100))+
  ylab("Response Time (ms)")+ scale_color_manual(values = plotPalette)


remnant_exp3 <- subset(sse3, wordnumber ==23)

ggplot(remnant_exp3, aes(x=context, y=mean, color=syntax)) +
  geom_point(position=position_dodge(.9), stat="identity") + theme_bw() +
  geom_errorbar(aes(ymin=mean-se, ymax=mean+se),
                width=.2,                    # Width of the error bars
                position=position_dodge(.9)) + theme(panel.grid.major = element_blank(),
                                                     panel.grid.minor = element_blank())+
  scale_y_continuous(limits = c(1100, 1800),breaks = seq(1100, 1800, by = 100))+
  ylab("Response Time (ms)")+ scale_color_manual(values = plotPalette, name = "PVF")


remnant_exp4 <- subset(sse4, wordnumber ==24)

ggplot(remnant_exp4, aes(x=context, y=mean, color=syntax)) +
  geom_point(position=position_dodge(.9), stat="identity") + theme_bw() +
  geom_errorbar(aes(ymin=mean-se, ymax=mean+se),
                width=.2,                    # Width of the error bars
                position=position_dodge(.9)) + theme(panel.grid.major = element_blank(),
                                                     panel.grid.minor = element_blank())+
  scale_y_continuous(limits = c(1100, 1816),breaks = seq(1100, 1800, by = 100))+
  ylab("Response Time (ms)")+ scale_color_manual(values = plotPalette, name = "only+PVF")


#all four experiments' remnants in a single plot
remnant_all <- rbind(
  data.frame(experiment = "Exp. 1 (Eng, only)",     context = remnant_exp1$context,
             condition = as.character(remnant_exp1$only),
             mean = remnant_exp1$mean, se = remnant_exp1$se),
  data.frame(experiment = "Exp. 2 (Eng, only)",     context = remnant_exp2$context,
             condition = as.character(remnant_exp2$only),
             mean = remnant_exp2$mean, se = remnant_exp2$se),
  data.frame(experiment = "Exp. 3 (Hun, PVF)",      context = remnant_exp3$context,
             condition = as.character(remnant_exp3$syntax),
             mean = remnant_exp3$mean, se = remnant_exp3$se),
  data.frame(experiment = "Exp. 4 (Hun, only+PVF)", context = remnant_exp4$context,
             condition = as.character(remnant_exp4$syntax),
             mean = remnant_exp4$mean, se = remnant_exp4$se)
)


ggplot(remnant_all, aes(x = context, y = mean, color = condition)) +
  geom_point(position=position_dodge(.9), size = 1.8) +
  geom_errorbar(aes(ymin = mean - se, ymax = mean + se),
                width = .25, linewidth = .5, position=position_dodge(.9)) +
  facet_wrap(~ experiment, nrow = 1) +
  scale_y_continuous(breaks = seq(1200, 1800, by = 200)) +
  coord_cartesian(ylim = c(1100, 1816)) +
  scale_color_manual(values = plotPalette, name = "only/PVF/only+PVF") +
  labs(x = "Context", y = "Response Time (ms)") +
  theme_bw(base_size = 9) +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.spacing = unit(3, "pt"),
        strip.text = element_text(face = "bold"),
        legend.position = "inside",
        legend.position.inside = c(.01, .99),
        legend.justification = c(0, 1),
        legend.background = element_blank(),
        legend.key.size = unit(8, "pt"),
        plot.margin = margin(2, 2, 2, 2))


#Graphs for full sentences
ggplot(sse1, aes(x = wordnumber, y = mean, color = as.factor(only), shape = as.factor(context), group = cond)) +
  geom_errorbar(aes(ymin=mean-se, ymax=mean+se),width=.1, position = pd) +
  geom_line(position = pd, linewidth = .5) +
  geom_point(position = pd, size = 3) +
  scale_y_continuous() +
  scale_x_continuous(breaks=0:29*1,
                     labels = c("The","vendor", "wondered","who","the", "cashier",
                                "would", "pass", "the", "apples.",
                                "The", "cashier", "passed", "only","the","children","the","apples","but",
                                "not","the","grownups,", "because","they","did","not","want","them.","",""),
                     expand=c(0.05,0.5)) +
  scale_shape_manual(values=c(15,16)) +
  labs(x = " ",
       y = "Response Time (ms)"
  ) +
  theme_classic() +
  scale_color_manual(values = plotPalette) +
  guides(color=guide_legend(title="only"),shape=guide_legend(title="context"))+
  theme(axis.title.y=element_text(size=16),
        axis.text.y=element_text(size=14),
        axis.title.x=element_text(size=16),
        axis.text.x = element_text(size=12,angle=70,vjust=.5),
        legend.title = element_text(size=16),
        legend.text = element_text(size=14),
        title = element_text(size=16))

ggplot(sse2, aes(x = wordnumber, y = mean, color = as.factor(only), shape = as.factor(context), group = cond)) +
  geom_errorbar(aes(ymin=mean-se, ymax=mean+se),width=.1, position = pd) +
  geom_line(position = pd, linewidth = .5) +
  geom_point(position = pd, size = 3) +
  scale_y_continuous() +
  scale_x_continuous(breaks=0:29*1,
                     labels = c("The","vendor", "wondered","who","the", "cashier",
                                "would", "pass", "the", "apples.",
                                "The", "cashier", "passed", "the","children","only","the","apples","but",
                                "not","the","grownups,", "because","they","did","not","want","them.","",""),
                     expand=c(0.05,0.5)) +
  scale_shape_manual(values=c(15,16)) +
  labs(x = " ",
       y = "Response Time (ms)"
  ) +
  theme_classic() +
  scale_color_manual(values = plotPalette) +
  guides(color=guide_legend(title="only"),shape=guide_legend(title="context"))+
  theme(axis.title.y=element_text(size=16),
        axis.text.y=element_text(size=14),
        axis.title.x=element_text(size=16),
        axis.text.x = element_text(size=12,angle=70,vjust=.5),
        legend.title = element_text(size=16),
        legend.text = element_text(size=14),
        title = element_text(size=16))

ggplot(sse3, aes(x = wordnumber, y = mean, color = as.factor(syntax), shape = as.factor(context), group = cond)) +
  geom_errorbar(aes(ymin=mean-se, ymax=mean+se),width=.1, position = pd) +
  geom_line(position = pd, linewidth = .5) +
  geom_point(position = pd, size = 3) +
  scale_y_continuous() +
  scale_x_continuous(breaks=0:31*1,
                     labels = c("Az","eladó", "kíváncsi","volt,","hogy", "kinek",
                                "adja", "oda", "majd", "a","pénztáros","az","almákat.",
                                "A", "pénztáros", "a", "gyerekeknek","adta","oda","az","almákat,","nem",
                                "a","felnőtteknek,","mert", "nem","kérték.","","","","",""),
                     expand=c(0.05,0.5)) +
  scale_shape_manual(values=c(15,16)) +
  labs(x = " ",
       y = "Response Time (ms)"
  ) +
  theme_classic() +
  scale_color_manual(values = plotPalette) +
  guides(color=guide_legend(title="PVF"),shape=guide_legend(title="context"))+
  theme(axis.title.y=element_text(size=16),
        axis.text.y=element_text(size=14),
        axis.title.x=element_text(size=16),
        axis.text.x = element_text(size=12,angle=70,vjust=.5),
        legend.title = element_text(size=16),
        legend.text = element_text(size=14),
        title = element_text(size=16))

ggplot(sse4, aes(x = wordnumber, y = mean, color = as.factor(syntax), shape = as.factor(context), group = cond)) +
  geom_errorbar(aes(ymin=mean-se, ymax=mean+se),width=.1, position = pd) +
  geom_line(position = pd, linewidth = .5) +
  geom_point(position = pd, size = 3) +
  scale_y_continuous() +
  scale_x_continuous(breaks=0:32*1,
                     labels = c("Az","eladó", "kíváncsi","volt,","hogy", "kinek",
                                "adja", "oda", "majd", "a","pénztáros","az","almákat.",
                                "A", "pénztáros","csak", "a", "gyerekeknek","adta","oda","az","almákat,","nem",
                                "a","felnőtteknek,","mert", "nem","kérték.","","","","",""),
                     expand=c(0.05,0.5)) +
  scale_shape_manual(values=c(15,16)) +
  labs(x = " ",
       y = "Response Time (ms)"
  ) +
  theme_classic() +
  scale_color_manual(values = plotPalette) +
  guides(color=guide_legend(title="only+PVF"),shape=guide_legend(title="context"))+
  theme(axis.title.y=element_text(size=16),
        axis.text.y=element_text(size=14),
        axis.title.x=element_text(size=16),
        axis.text.x = element_text(size=12,angle=70,vjust=.5),
        legend.title = element_text(size=16),
        legend.text = element_text(size=14),
        title = element_text(size=16))

############
# Modeling #
############

#Experiment 1
exp1_remnantdata<-subset(data1.cleaned, wordnumber == 21)

exp1_remnantdata$context = as.factor(exp1_remnantdata$context)
exp1_remnantdata$only= as.factor(exp1_remnantdata$only)

contrasts(exp1_remnantdata$context) <- c(1/2, -1/2)
contrasts(exp1_remnantdata$only) <- c(1/2, -1/2)

model1 = brm(
  formula = logRT ~ context*only
  + (1 + context*only | subj)
  + (1 + context*only | item),
  data = exp1_remnantdata, family = gaussian(),
  prior = c(prior('normal(7,1)', class='Intercept'),
            set_prior('normal(0,1)', class='sigma'),
            set_prior('normal(0,1)', class='b'),
            set_prior('normal(0,1)', class='sd'),
            set_prior('lkj(2)', class='cor')),
  seed=111, warmup=2000, iter=10000, chains=4, cores = 4,
  control=list(adapt_delta=0.99, max_treedepth=12),
  file = "brm-exp1",
  file_refit = "on_change")

summary(model1)
posterior_exp1=as_draws_df(model1)
mean(posterior_exp1$b_context1 < 0)
mean(posterior_exp1$b_only1 < 0)
mean(posterior_exp1$`b_context1:only1` < 0)

#planned comparison for the two conditions that match only one cue (context stronger?)
print(hypothesis(model1, "0.5* context1 - 0.5 * only1 -0.25* context1:only1 
              < - 0.5* context1 + 0.5 * only1 - 0.25* context1:only1"),digits=5)


#Experiment 2
exp2_remnantdata<-subset(data2.cleaned, wordnumber == 21)

exp2_remnantdata$context = as.factor(exp2_remnantdata$context)
exp2_remnantdata$only= as.factor(exp2_remnantdata$only)

contrasts(exp2_remnantdata$context) <- c(1/2, -1/2)
contrasts(exp2_remnantdata$only) <- c(1/2, -1/2)

model2 = brm(
  formula = logRT ~ context*only
  + (1 + context*only | subj)
  + (1 + context*only | item),
  data = exp2_remnantdata, family = gaussian(),
  prior = c(prior('normal(7,1)', class='Intercept'),
            set_prior('normal(0,1)', class='sigma'),
            set_prior('normal(0,1)', class='b'),
            set_prior('normal(0,1)', class='sd'),
            set_prior('lkj(2)', class='cor')),
  seed=111, warmup=2000, iter=10000, chains=4, cores = 4,
  control=list(adapt_delta=0.99, max_treedepth=12),
  file = "brm-exp2",
  file_refit = "on_change")

summary(model2)
posterior_exp2=as_draws_df(model2)
mean(posterior_exp2$b_context1 < 0)
mean(posterior_exp2$b_only1 < 0)
mean(posterior_exp2$`b_context1:only1` > 0)

#planned comparison for the two conditions that match only one cue (context stronger?)
hypothesis(model2, "0.5* context1 - 0.5 * only1 -0.25* context1:only1 
              < - 0.5* context1 + 0.5 * only1 - 0.25* context1:only1")


#Experiment 3
exp3_remnantdata<-subset(data3.cleaned, wordnumber == 23)

exp3_remnantdata$context = as.factor(exp3_remnantdata$context)
exp3_remnantdata$syntax= as.factor(exp3_remnantdata$syntax)

contrasts(exp3_remnantdata$context) <- c(1/2, -1/2)
contrasts(exp3_remnantdata$syntax) <- c(1/2, -1/2)

model3 = brm(
  formula = logRT ~ context*syntax
  + (1 + context*syntax | subj)
  + (1 + context*syntax | item),
  data = exp3_remnantdata, family = gaussian(),
  prior = c(prior('normal(7,1)', class='Intercept'),
            set_prior('normal(0,1)', class='sigma'),
            set_prior('normal(0,1)', class='b'),
            set_prior('normal(0,1)', class='sd'),
            set_prior('lkj(2)', class='cor')),
  seed=111, warmup=2000, iter=10000, chains=4, cores = 4,
  control=list(adapt_delta=0.99, max_treedepth=12),
  file = "brm-exp3",
  file_refit = "on_change")

print(summary(model3),digits=5)
posterior_exp3=as_draws_df(model3)
mean(posterior_exp3$b_context1 < 0)
mean(posterior_exp3$b_syntax1 < 0)
mean(posterior_exp3$`b_context1:syntax1` > 0)

#planned comparison for the two conditions that match only one cue (PVF stronger?)
print(hypothesis(model3, "- 0.5* context1 + 0.5 * syntax1 - 0.25* context1:syntax1 
              < 0.5* context1 - 0.5 * syntax1 -0.25* context1:syntax1"),digits=5)


#post-hoc comparison for conditions that match PVF, testing simple effect of context
print(hypothesis(model3, "+ 0.5* context1 + 0.5 * syntax1 + 0.25* context1:syntax1 
              < - 0.5* context1 + 0.5 * syntax1 -0.25* context1:syntax1", alpha=0.025),digits=5)

#post-hoc comparison for conditions that mismatch PVF, testing simple effect of context
hypothesis(model3, "+ 0.5* context1 - 0.5 * syntax1 - 0.25* context1:syntax1 
              < - 0.5* context1 - 0.5 * syntax1 + 0.25* context1:syntax1", alpha=0.025)


#Experiment 4
exp4_remnantdata<-subset(data4.cleaned, wordnumber == 24)

exp4_remnantdata$context = as.factor(exp4_remnantdata$context)
exp4_remnantdata$syntax= as.factor(exp4_remnantdata$syntax)

contrasts(exp4_remnantdata$context) <- c(1/2, -1/2)
contrasts(exp4_remnantdata$syntax) <- c(1/2, -1/2)

model4 = brm(
  formula = logRT ~ context*syntax
  + (1 + context*syntax | subj)
  + (1 + context*syntax | item),
  data = exp4_remnantdata, family = gaussian(),
  prior = c(prior('normal(7,1)', class='Intercept'),
            set_prior('normal(0,1)', class='sigma'),
            set_prior('normal(0,1)', class='b'),
            set_prior('normal(0,1)', class='sd'),
            set_prior('lkj(2)', class='cor')),
  seed=111, warmup=2000, iter=10000, chains=4, cores = 4,
  control=list(adapt_delta=0.99, max_treedepth=12),
  file = "brm-exp4",
  file_refit = "on_change")

summary(model4)
posterior_exp4=as_draws_df(model4)
mean(posterior_exp4$b_context1 < 0)
mean(posterior_exp4$b_syntax1 < 0)
mean(posterior_exp4$`b_context1:syntax1` > 0)

#planned comparison for the two conditions that match only one cue (only+PVF stronger?)
hypothesis(model4, "- 0.5* context1 + 0.5 * syntax1 - 0.25* context1:syntax1 
              < 0.5* context1 - 0.5 * syntax1 -0.25* context1:syntax1")

#post-hoc comparison for conditions that match only+PVF, testing simple effect of context
hypothesis(model4, "+ 0.5* context1 + 0.5 * syntax1 + 0.25* context1:syntax1 
              < - 0.5* context1 + 0.5 * syntax1 -0.25* context1:syntax1", alpha=0.025)

#post-hoc comparison for conditions that mismatch only+PVF, testing simple effect of context
hypothesis(model4, "+ 0.5* context1 - 0.5 * syntax1 - 0.25* context1:syntax1 
              < - 0.5* context1 - 0.5 * syntax1 + 0.25* context1:syntax1", alpha=0.025)
