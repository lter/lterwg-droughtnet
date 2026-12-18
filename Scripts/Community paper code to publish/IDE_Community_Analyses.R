###Code to for how different control-treatment communities are with drought
###cody by Meghan Avolio, Feb 8, 2023
###March 21, 2023. Working to include all communities for the difference analysis.
###May 4th, 2023, updating analyses with updated data. Are looking at change
###update Oct 11, 2023, updating datasets
#####update Nov 28, 2023 updating dataset and deleting code i'm no longer using\
###Feb 2024 updating to include new dominance analyses
####Dec 2024, new data using 4 years now.
####Nov 2025, finalizing analyses - removed grass from multiple regression.
#####July 2026, UGH, redoing with most up to date dataset.
###Dec 2026, getting rarefied richness. 

library(tidyverse)
library(codyn)
library(lme4)
library(lmerTest)
library(vegan)
library(data.table)
library(gridExtra)
library(emmeans)
library(car)
library(ggpubr)
library(scales)

theme_set(theme_bw(12))

setwd("C:\\Users\\mavolio2\\Dropbox\\IDE (1)\\data_processed")


# reading in and getting data ---------------------------------------------
#was using 2024-12-19
dat<-read.csv("cover_ppt_2026-03-27.csv") %>% 
  mutate(replicate=paste(block, plot, subplot, sep="_")) |> 
  select(-cover_survey_comments)

#dropping datasets without pretreatment data
drop_no_pretrt<-dat %>% 
  select(site_code, n_treat_years) %>% 
  unique() %>% 
  filter(n_treat_years==0) %>% 
  select(-n_treat_years)

dat2<-dat %>% 
  right_join(drop_no_pretrt) %>% 
  mutate(rep=paste(site_code, replicate, sep=";")) %>% 
  filter(n_treat_years!=0.5&n_treat_years>-1)


#having problems with sherman.pa, eea.br, tian.cn because they only have year 0 data, kranz.de is a forest site with 50% cover of only 2 species for each year.
#brokenh.au didn't collect drought treatment data in years 2 and 3 so drop those years
dat3<-dat2 %>% 
  filter(site_code!="sherman.pa"&site_code!="eea.br"&site_code!='kranz.de'&site_code!='tian.cn') %>% 
  mutate(drop=ifelse(site_code=="brokenh.au"&n_treat_years==2|site_code=='brokenh.au'&n_treat_years==3, 1, 0)) %>% 
  filter(drop!=1) %>% 
  select(-drop)

sites<-dat3 %>%
select(site_code) %>%
  unique()
# write.csv(sites, "community_comp\\sitelistMarhc2024.csv")
unique(dat3$site_code) #97 datasets

nreps<-dat3 %>% 
  select(site_code, trt, replicate) %>% 
  unique() %>% 
  group_by(site_code, trt) %>% 
  summarise(n=length(replicate)) %>% 
  filter(trt!='Control')

hist(nreps$n)

#summarizing the data
drt1yr<-dat3 %>%
  filter(n_treat_years==1) %>%
  select(site_code) %>%
  unique() %>%
  mutate(p=1)
drt2yr<-dat3 %>%
  filter(n_treat_years==2) %>%
  select(site_code) %>%
  unique() %>%
  mutate(p2=1)
drt3yr<-dat3 %>%
  filter(n_treat_years==3) %>%
  select(site_code) %>%
  unique()%>%
  mutate(p3=1)
drt4yr<-dat3 %>%
  filter(n_treat_years==4) %>%
  select(site_code) %>%
  unique()%>%
  mutate(p4=1)
drtyears<-drt1yr %>% 
  full_join(drt2yr) %>% 
  full_join(drt3yr) %>% 
  full_join(drt4yr) %>% 
  mutate(totyrs=p+p2+p3+p4) %>% 
  filter(totyrs==4)

# #seven sites are not repeated over years, and only have one year of data.
# oneyr<-dat2 %>%
#   select(site_code, n_treat_years) %>%
#   unique() %>%
#   group_by(site_code) %>%
#   mutate(max=max(n_treat_years)) %>%
#   filter(max==1)


# Calculating drought severity and reading in other site metrics -------------------------------------------

#getting drought severity
drt<-dat3 %>% 
  filter(trt=="Drought") %>% 
  select(site_code, n_treat_years, trt, year, map, ppt.1, ppt.2, ppt.3, ppt.4) %>%   unique() %>% 
  mutate(drtseverity=(ppt.1-map)/map) %>% 
  select(-ppt.1, -ppt.2, -ppt.3, -ppt.4) %>% 
  filter(n_treat_years<5)

site_types<-read.csv("community_comp\\Prc_LifeHistory_Controls_July2026.csv")

precipcv<-read.csv("climate\\climate_mean_annual_by_site_v4.csv") %>% 
  mutate(MAT2=ifelse(site_code=="docker.au", 14, ifelse(site_code=='lygraold.no',7.4, ifelse(site_code=='lygraint.no', 7.4, MAT))))


#rarefied site richness
rich_0_site<-dat3 %>% 
  filter(n_treat_years==0) %>% 
  select(site_code, replicate) %>%
  unique() |> 
  group_by(site_code) |> 
  summarize(n=length(site_code))

minplots<-min(rich_0_site$n)

# rich_0_site_old<-dat3 %>% 
#   filter(n_treat_years==0) %>% 
#   group_by(site_code, Taxon) %>%
#   summarize(mcov=mean(max_cover))
# 
# siterichness<-community_structure(df=rich_0_site_old, abundance.var = 'mcov', replicate.var = 'site_code') 

sc<-unique(dat3$site_code)
rrich<-data.frame()

yr0<-dat3 |> 
 filter(n_treat_years==0) |> 
  mutate(present=ifelse(max_cover>0, 1, 0))

for (i in 1:length(sc)){
  
  subset<-yr0%>%
    filter(site_code==sc[i])
  
  wide<-subset %>% 
    select(site_code, replicate, Taxon, present)%>%
    pivot_wider(names_from = "Taxon", values_from = "present", values_fill=0)
  
  est<-specaccum(wide[,3:ncol(wide)])
  est2<-as.data.frame(est$rich) |> 
    rownames_to_column(var='plot') |> 
    rename(estrich=`est$rich`) |> 
    mutate(site_code=sc[i])
  
  rrich<-rrich |> 
    bind_rows(est2)
}

#the min number of plots is 4
siterichness<-rrich |> 
  filter(plot==4) |> 
  rename(richness=estrich) |> 
  select(-plot)

# Calculating DCi to identify dominant species ----------------------------

## 1) Need to add in zeros


datfilled<-data.frame()

for (i in 1:length(sc)){
  
  subset<-dat3%>%
    filter(site_code==sc[i])
  
  addzero<-subset %>% 
    select(site_code, year, n_treat_years, trt, replicate, Taxon, max_cover)%>%
    pivot_wider(names_from = "Taxon", values_from = "max_cover", values_fill=0)
  
  datfill<-addzero %>% 
    pivot_longer(6:ncol(addzero), names_to = "Taxon", values_to = "max_cover")
  
  datfilled<-datfilled%>%
    bind_rows(datfill)
}

###get relative cover of each species
totcov<-datfilled %>%
  ungroup() %>% 
  filter(n_treat_years==0) %>% 
  group_by(site_code, replicate) %>% 
  summarise(totcov=sum(max_cover))

relave<-datfilled%>%
  filter(n_treat_years==0) %>% 
  left_join(totcov) %>% 
  mutate(relcov=max_cover/totcov) %>% 
  group_by(site_code, Taxon) %>% 
  summarize(mean=mean(relcov)) %>% 
  filter(mean!=0)

#to get relative frequency, determine number of control plots
nplots<-datfilled%>%
  filter(n_treat_years==0) %>% 
  select(site_code, replicate)%>%
  unique()%>%
  group_by(site_code)%>%
  summarize(totplots=length(replicate))

#to get relative frequency, determine number of control plots a species is found in, merge in total number of plots and calculate relative frequency. By taking this from all dat there are no options for zero and thus all using n to calcualte length will work.
relfreq<-datfilled%>%
  filter(max_cover!=0, n_treat_years==0) %>% 
  select(site_code, Taxon, replicate)%>%
  unique()%>%
  group_by(site_code, Taxon)%>%
  summarize(nplots=length(replicate))%>%
  left_join(nplots)%>%
  mutate(freq=nplots/totplots)

#calculate DCi
DCi<-relave%>%
  left_join(relfreq)%>%
  mutate(DCi=(mean+freq)/2)%>%
  group_by(site_code) %>% 
  mutate(max=max(DCi)) %>% 
  filter(DCi==max)

# Getting measures of community composition change ----------------------------------------------

###looping through site for changes with pre-treatment as a reference year

sc<-unique(datfilled$site_code)

deltaracs<-data.frame()
deltadom<-data.frame()
deltamult<-data.frame()

for (i in 1:length(sc)){

  subset<-datfilled%>%
    filter(site_code==sc[i])
  
  pretrt<-unique(filter(subset, n_treat_years==0)$year)
  scode<-unique(subset$site_code)
  
  treats<-subset %>% 
    select(replicate, site_code, trt) %>% 
    unique()
  
  nyear<-subset %>% 
    select(year, n_treat_years) %>% 
    unique() %>% 
    rename(year2=year)

  change_ranks<-RAC_change(df=subset, time.var="year", species.var = "Taxon", abundance.var = "max_cover", replicate.var="replicate", reference.time = as.integer(pretrt)) %>% 
    left_join(treats) %>% 
    left_join(nyear) %>% 
    select(-year) %>% 
    rename(year=year2)
  
    deltaracs<-deltaracs %>% 
    bind_rows(change_ranks)
    
    change_mult<-multivariate_change(df=subset, time.var="year", species.var = "Taxon", abundance.var = "max_cover", replicate.var="replicate", treatment.var="trt", reference.time =  as.integer(pretrt)) %>% 
      select(-year) %>% 
      left_join(nyear) %>% 
      rename(year=year2) %>% 
      mutate(site_code=scode)
    
    deltamult<-deltamult %>% 
      bind_rows(change_mult)
  
  domsp<-filter(DCi, site_code==sc[i])
  domsp<-domsp$Taxon
    
  subset2<-subset %>% 
    filter(Taxon %in% domsp)
  
  dom_abund<-abundance_change(df=subset2, time.var='year', species.var = 'Taxon', abundance.var = 'max_cover', replicate.var = 'replicate', reference.time = as.integer(pretrt)) %>% 
    left_join(treats) %>% 
    left_join(nyear) %>% 
    select(-year) %>% 
    rename(year=year2)
  
  deltadom<-deltadom %>%   
    bind_rows(dom_abund)
  
  
}




# doing stats on change ---------------------------------------------------

#Are C-T rates of change different from one-another and do they differ over time
#Export data to SAS to run models

deltarac4yrs<-deltaracs %>% 
  left_join(deltadom) %>% 
  left_join(deltamult)
  filter(n_treat_years<5) 

uniquereps<-deltarac4yrs %>%
  select(site_code, replicate) %>%
  unique() %>%
  group_by(site_code) %>%
  mutate(rep=rank(replicate))

# test<-uniquereps %>%
#   group_by(site_code, rep) %>%
#   summarize(n=length(rep))

deltarac4yrs2<-deltarac4yrs %>%
  left_join(uniquereps) %>%
  mutate(rep2=paste(site_code, rep, sep=''))

#why are gains so different from stats?
ggplot(data=deltarac4yrs2, aes(x=as.factor(n_treat_years), y=gains, color=trt))+
  geom_boxplot()+
  geom_hline(yintercept=0.23)

#there are NAs for change in abundnace of the dominant species. This occurs when the species was not in the plot in the pre-treatment year, and not in the plot in the treatment year, there is 0 change in abundance, but the speices just wasn't there, so really it is not applicable. Keep as NA

unique(deltarac4yrs2$site_code) #97 datasets

ggplot(data=deltarac4yrs2, aes(x=rank_change))+
  geom_histogram()

detlarac4yrs_allyears<-deltarac4yrs2 %>% 
  right_join(drtyears)
unique(detlarac4yrs_allyears$site_code)




#write.csv(deltarac4yrs2, "C:\\Users\\mavolio2\\Dropbox\\IDE (1)\\papers\\Community-comp_change\\Analyses in SAS\\CommunityData_DrtbyTime_forSAS_withdom2_Dec26.csv", row.names=F)
#write.csv(detlarac4yrs_allyears, "C:\\Users\\mavolio2\\Dropbox\\IDE (1)\\papers\\Community-comp_change\\Analyses in SAS\\CommunityData_DrtbyTime_forSAS_withdom2_Dec26_allyears.csv", row.names=F)


#adjust P-values for treat effect
#these values are from SAS
#updated Jan 15 2025
pvalsTRT=data.frame(measure=c('richness_change', 'evenness_change', 'rank_change', 'gains', 'losses', 'deltaabund'), pvalue=c(0.0001, 0.2216,  0.0134, 0.0040, 0.0001, 0.0002)) %>%
  mutate(padj=p.adjust(pvalue, method="BY"))

pvalsYR=data.frame(measure=c('rich', 'even', 'rank', 'gain', 'loss', 'abund'), pvalue=c(0.0265, 0.0001, 0.0001, 0.0001, 0.0001, 0.0001)) %>% 
  mutate(padj=p.adjust(pvalue, method="BY", 6))

pvalsTRTYR=data.frame(measure=c('rich', 'even', 'rank', 'gain', 'loss', 'abund'), pvalue=c(0.9342, 0.1771, 0.0014, 0.9780, 0.9128, 0.0019)) %>%
  mutate(padj=p.adjust(pvalue, method="BY"))

p.adjust(0.001, method="fdr", 6)

p.adjust(c(0.0395, 0.001, 0.0001, 0.0001, 0.0001, 0.0001), method="BH", 6)#what is going on here?


### Figure 2: Magnitude of effects over time ----
#Overall change averaged over all years
MeanCI<-deltarac4yrs %>%
  select(site_code, replicate, year, trt, n_treat_years, richness_change, evenness_change, rank_change, gains, losses, change) %>% 
  pivot_longer(richness_change:change, names_to = "measure", values_to = "value") %>% 
  group_by(site_code, trt, measure) %>% 
  summarise(value=mean(value, na.rm=T)) %>% 
  group_by(trt, measure) %>% 
  summarize(mean=mean(value, na.rm=T), n=length(value), sd=sd(value, na.rm=T)) %>% 
  mutate(se=sd/sqrt(n), CI=se*1.96) %>% 
  mutate(n_treat_years=5)

# Change for each year of the experiment
deltaracs_long_by_year <-deltarac4yrs %>%
  select(site_code, replicate, year, trt, n_treat_years, richness_change, evenness_change, rank_change, gains, losses, change) %>% 
  pivot_longer(richness_change:change, names_to = "measure", values_to = "value") %>% 
  group_by(site_code, n_treat_years, trt, measure) %>% 
  summarise(value=mean(value, na.rm=T)) %>% 
  group_by(n_treat_years, trt, measure) %>% 
  summarise(mean = mean(value, na.rm = TRUE), sd = sd(value, na.rm = TRUE),
            n = length(value)) %>% 
  mutate(se=sd/sqrt(n), CI=se*1.96) %>% 
  bind_rows(MeanCI)

# deltaracs_long_by_year$measure <- factor(deltaracs_long_by_year$measure,
#                                          levels = c("gains",
#                                                     "losses",
#                                                     "richness_change",
#                                                     "evenness_change",
#                                                     "rank_change", 
#                                                     'change'))
labs=c(gains="Sp. Gains", losses='Species Losses', richness_change="Richness Change", evenness_change='Evenness Chg.', rank_change= 'Reordering', change="Dom. Abund. Chg.")

# Fig2 <- ggplot(data = deltaracs_long_by_year, aes(x=as.factor(n_treat_years), y=mean, color = trt, label=sig))+
#   scale_color_manual(values=c("darkgreen","darkorange")) + 
#   facet_wrap(~measure, scales = "free_y", nrow = 2, labeller = labeller(measure=labs)) + 
#   geom_text(color='black', size=3)+
#   geom_point(aes(color = trt), size = 3, position = position_dodge(width = 0.9)) +
#   geom_errorbar(aes(ymin=mean-se, ymax=mean+se, color = trt),
#                 width = 0, linewidth = 1, position = position_dodge(width = 0.9)) +
#   labs(y = "Change from pre-treatment", x = "Years of treatment", color = "Treatment")+
#   theme(panel.grid.major=element_blank(), panel.grid.minor=element_blank(), legend.position = "top")+
#   geom_vline(xintercept = 4.5)+
#   scale_x_discrete(labels=c('1', '2', '3', '4', 'Overall'))

pgains<-
ggplot(data = subset(deltaracs_long_by_year, measure=='gains'), aes(x=as.factor(n_treat_years), y=mean, color = trt))+
  scale_color_manual(values=c("darkgreen","darkorange"), name='Treatment') + 
  annotate("text", x=1, y=0.273, color='black', size=3, label="C")+
  annotate("text", x=2, y=0.29, color='black', size=3, label="B")+
  annotate("text", x=3, y=0.315, color='black', size=3, label="A")+
  annotate("text", x=4, y=0.29, color='black', size=3, label="A")+
  annotate("text", x=5, y=Inf, color='black', size=8, vjust=1.5, label="*")+
  geom_point(aes(color = trt), size = 3, position = position_dodge(width = 0.3)) +
  geom_errorbar(aes(ymin=mean-se, ymax=mean+se, color = trt),
                width = 0, linewidth = 1, position = position_dodge(width = 0.3)) +
  theme(panel.grid.major=element_blank(), panel.grid.minor=element_blank(), plot.title = element_text(size=12))+
  geom_vline(xintercept = 4.5)+
  scale_x_discrete(labels=c('1', '2', '3', '4', 'Overall'))+
  labs(x=NULL, y=NULL)+
  ggtitle('A) Species Gains')
pgains

plosses<-
  ggplot(data = subset(deltaracs_long_by_year, measure=='losses'), aes(x=as.factor(n_treat_years), y=mean, color = trt))+
  scale_color_manual(values=c("darkgreen","darkorange"), name='Treatment') + 
  annotate("text", x=1, y=0.31, color='black', size=3, label="C")+
  annotate("text", x=2, y=0.33, color='black', size=3, label="B")+
  annotate("text", x=3, y=0.35, color='black', size=3, label="B")+
  annotate("text", x=4, y=0.37, color='black', size=3, label="A")+
  annotate("text", x=5, y=Inf, color='black', size=8, vjust=1.5, label="*")+
  geom_point(aes(color = trt), size = 3, position = position_dodge(width = 0.3)) +
  geom_errorbar(aes(ymin=mean-se, ymax=mean+se, color = trt),
                width = 0, linewidth = 1, position = position_dodge(width = 0.3)) +
  theme(panel.grid.major=element_blank(), panel.grid.minor=element_blank(), plot.title = element_text(size=12))+
  geom_vline(xintercept = 4.5)+
  scale_x_discrete(labels=c('1', '2', '3', '4', 'Overall'))+
  labs(x=NULL, y=NULL)+
  ggtitle('B) Species Losses')
plosses

prichness<-
  ggplot(data = subset(deltaracs_long_by_year, measure=='richness_change'), aes(x=as.factor(n_treat_years), y=mean, color = trt))+
  scale_color_manual(values=c("darkgreen","darkorange"), name='Treatment') + 
  annotate("text", x=5, y=Inf, color='black', size=8, vjust=1.2, label="*")+
  geom_point(aes(color = trt), size = 3, position = position_dodge(width = 0.3)) +
  geom_errorbar(aes(ymin=mean-se, ymax=mean+se, color = trt),
                width = 0, linewidth = 1, position = position_dodge(width = 0.3)) +
  theme(panel.grid.major=element_blank(), panel.grid.minor=element_blank(), plot.title = element_text(size=12))+
  geom_vline(xintercept = 4.5)+
  scale_x_discrete(labels=c('1', '2', '3', '4', 'Overall'))+
  labs(x=NULL, y=NULL)+
  ggtitle('C) Change in Richness')
prichness

peven<-
  ggplot(data = subset(deltaracs_long_by_year, measure=='evenness_change'), aes(x=as.factor(n_treat_years), y=mean, color = trt))+
  scale_color_manual(values=c("darkgreen","darkorange"), name='Treatment') + 
  annotate("text", x=1, y=0.04, color='black', size=3, label="B")+
  annotate("text", x=2, y=0.07, color='black', size=3, label="A")+
  annotate("text", x=3, y=0.03, color='black', size=3, label="B")+
  annotate("text", x=4, y=0.03, color='black', size=3, label="B")+
  geom_point(aes(color = trt), size = 3, position = position_dodge(width = 0.3)) +
  geom_errorbar(aes(ymin=mean-se, ymax=mean+se, color = trt),
                width = 0, linewidth = 1, position = position_dodge(width = 0.3)) +
  theme(panel.grid.major=element_blank(), panel.grid.minor=element_blank(),plot.title = element_text(size=12) )+
  geom_vline(xintercept = 4.5)+
  scale_x_discrete(labels=c('1', '2', '3', '4', 'Overall'))+
  labs(x=NULL, y=NULL)+
  ggtitle('D) Change in Evenness')
peven

preorder<-
  ggplot(data = subset(deltaracs_long_by_year, measure=='rank_change'), aes(x=as.factor(n_treat_years), y=mean, color = trt))+
  scale_color_manual(values=c("darkgreen","darkorange"), name='Teatment') + 
  annotate("text", x=0.9, y=0.21, color='black', size=3, label="d")+
  annotate("text", x=1.1, y=0.21, color='black', size=3, label="d")+
  annotate("text", x=1.9, y=0.225, color='black', size=3, label="c")+
  annotate("text", x=2.1, y=0.225, color='black', size=3, label="c")+
  annotate("text", x=2.9, y=0.24, color='black', size=3, label="c")+
  annotate("text", x=3.1, y=0.245, color='black', size=3, label="b")+
  annotate("text", x=3.9, y=0.235, color='black', size=3, label="c")+
  annotate("text", x=4.1, y=0.25, color='black', size=3, label="a")+
  annotate("text", x=5, y=Inf, color='black', size=8, vjust=1.5, label="*")+
  geom_point(aes(color = trt), size = 3, position = position_dodge(width = 0.3)) +
  geom_errorbar(aes(ymin=mean-se, ymax=mean+se, color = trt),
                width = 0, linewidth = 1, position = position_dodge(width = 0.3)) +
  theme(panel.grid.major=element_blank(), panel.grid.minor=element_blank(), plot.title = element_text(size=12))+
  geom_vline(xintercept = 4.5)+
  scale_x_discrete(labels=c('1', '2', '3', '4', 'Overall'))+
  labs(x=NULL, y=NULL)+
  ggtitle('E) Species Reordering')
preorder

pdom<-
  ggplot(data = subset(deltaracs_long_by_year, measure=='change'), aes(x=as.factor(n_treat_years), y=mean, color = trt))+
  scale_color_manual(values=c("darkgreen","darkorange"), name='Treatment') + 
  annotate("text", x=0.9, y=-4, color='black', size=3, label="a")+
  annotate("text", x=1.1, y=-5.7, color='black', size=3, label="ab")+
  annotate("text", x=1.9, y=-5, color='black', size=3, label="b")+
  annotate("text", x=2.1, y=-7, color='black', size=3, label="c")+
  annotate("text", x=2.9, y=-4.5, color='black', size=3, label="a")+
  annotate("text", x=3.1, y=-10, color='black', size=3, label="d")+
  annotate("text", x=3.9, y=-4.5, color='black', size=3, label="ab")+
  annotate("text", x=4.1, y=-10, color='black', size=3, label="cd")+
  annotate("text", x=5, y=Inf, color='black', size=8, vjust=1.5, label="*")+
  geom_point(aes(color = trt), size = 3, position = position_dodge(width = 0.3)) +
  geom_errorbar(aes(ymin=mean-se, ymax=mean+se, color = trt),
                width = 0, linewidth = 1, position = position_dodge(width = 0.3)) +
  theme(panel.grid.major=element_blank(), panel.grid.minor=element_blank(),plot.title = element_text(size=12) )+
  geom_vline(xintercept = 4.5)+
  scale_x_discrete(labels=c('1', '2', '3', '4', 'Overall'))+
  labs(x=NULL, y=NULL)+
  ggtitle('F) Change in Dom. Abund.')
pdom


# Combine into one figure
combined_grob_1 <- 
  ggarrange(
    pgains, plosses, prichness,
    peven, preorder, pdom,
    ncol = 3, nrow = 2,
    common.legend = TRUE,      # <-- one shared legend
    legend = "right" )  


# Add common axis labels using annotate_figure

Fig2<-
  annotate_figure(combined_grob_1,
                  left = text_grob("Change from Pre-Treatment", rot = 90, size = 14),
                  bottom = text_grob("Years of Treatment", size = 14))

Fig2

ggsave("C:\\Users\\mavolio2\\Dropbox\\IDE (1)\\Papers\\Community-comp_change\\Fig2_July26.jpg", plot=Fig2, units = "in", width=9, height=5)

###comparison graph with only sites that have all four years of data
#Overall change averaged over all years
MeanCIall<-detlarac4yrs_allyears %>%
  select(site_code, replicate, year, trt, n_treat_years, richness_change, evenness_change, rank_change, gains, losses, change) %>% 
  pivot_longer(richness_change:change, names_to = "measure", values_to = "value") %>% 
  group_by(trt, measure) %>% 
  summarize(mean=mean(value, na.rm=T), n=length(value), sd=sd(value, na.rm=T)) %>% 
  mutate(se=sd/sqrt(n), CI=se*1.96) %>% 
  mutate(n_treat_years=5)

# Change for each year of the experiment
deltaracs_long_by_year_all <-detlarac4yrs_allyears %>%
  select(site_code, replicate, year, trt, n_treat_years, richness_change, evenness_change, rank_change, gains, losses, change) %>% 
  pivot_longer(richness_change:change, names_to = "measure", values_to = "value") %>% 
  group_by(n_treat_years, trt, measure) %>% 
  summarise(mean = mean(value, na.rm = TRUE), sd = sd(value, na.rm = TRUE),
            n = length(value)) %>% 
  mutate(se=sd/sqrt(n), CI=se*1.96) %>% 
  bind_rows(MeanCIall)

deltaracs_long_by_year_all$measure <- factor(deltaracs_long_by_year_all$measure,
                                         levels = c("gains",
                                                    "losses",
                                                    "richness_change",
                                                    "evenness_change",
                                                    "rank_change", 
                                                    'change'))
labs=c(gains="Sp. Gains", losses='Sp. Losses', richness_change="Richness Chg.", evenness_change='Evenness Chg.', rank_change= 'Reordering', change="Dom. Abund. Chg.")

Fig_Supplement <- ggplot(data = deltaracs_long_by_year_all, aes(x=as.factor(n_treat_years), y=mean, color = trt))+
  scale_color_manual(values=c("darkgreen","darkorange")) + 
  facet_wrap(~measure, scales = "free_y", nrow = 2, labeller = labeller(measure=labs)) +
  geom_point(aes(color = trt), size = 3, position = position_dodge(width = 0.3)) +
  geom_errorbar(aes(ymin=mean-se, ymax=mean+se, color = trt),
                width = 0, linewidth = 1, position = position_dodge(width = 0.3)) +
  labs(y = "Change from pre-treatment", x = "Years of treatment", color = "Treatment")+
  theme(panel.grid.major=element_blank(), panel.grid.minor=element_blank(), legend.position = "top")+
  geom_vline(xintercept = 4.5)+
  scale_x_discrete(labels=c('1', '2', '3', '4', 'Overall'))

Fig_Supplement


# Control treatment differences statistics for drt severity --------

#doing responses. Because all outputs are bound between 0 and 1. We are just doing T-C. negative value means drought had lower values than control. positive values means drought had higher values than control

#Does the severity of the drought affect the magnitude of drought responsiveness
RRRac<-deltaracs %>% 
  pivot_longer(names_to="measure", values_to = "value", richness_change:losses) %>% 
  group_by(site_code, year, n_treat_years, trt, measure) %>% 
  summarise(value=mean(value)) %>% 
  pivot_wider(names_from = "trt", values_from = "value") %>% 
  mutate(RR=(Drought-Control)) %>% 
  select(-Drought, -Control, n_treat_years)

RRall<-RRRac%>% 
  left_join(drt) %>% 
  filter(n_treat_years<5)


length(unique(RRall$site_code))
ggplot(data=RRall, aes(x=RR))+
  geom_histogram()+
  facet_wrap(~measure)


###
##dom change by site. 
sitedomchange<-deltadom %>% 
  group_by(site_code) %>% 
  summarise(deltaabund=mean(change, rm.na=T))

RR2<-RRall %>%
  left_join(site_types) %>% 
  #na.omit() %>% 
  left_join(precipcv, by="site_code") %>% 
  left_join(siterichness) %>% 
  left_join(sitedomchange) %>% 
  select(site_code, year, n_treat_years, measure, RR, trt, map, drtseverity, PctAnnual, MAP, cv_ppt_inter, seasonality_index, MAT2, richness, deltaabund) %>% 
  na.omit()

length(unique(RR2$site_code))

#write.csv(RR2, 'C:\\Users\\mavolio2\\Dropbox\\IDE (1)\\papers\\Community-comp_change\\Analyses in SAS\\communityData_DrtSeverity_forSAS_withDom_July26.csv', row.names=F)
str(RR2)

####doing this is SAS now

Drtsevfig<-ggplot(data=subset(RR2, measure=='losses'), aes(x=drtseverity, y=RR))+
  geom_point()+
  geom_smooth(method='lm', color='black')+
  xlab('Drought Severity')+
  geom_hline(yintercept = 0)+
  scale_y_continuous(labels = label_number(accuracy = 0.1))+
  theme(panel.grid = element_blank(), axis.title.y = element_blank())+
  ggtitle("A)")+
  facet_wrap(~measure, labeller=labeller(measure=labs))

Drtsevfig

# ###going for each year
# summary(lm(RR~drtseverity, data=subset(RR2, n_treat_years==1&measure=="losses")))
# summary(lm(RR~drtseverity, data=subset(RR2, n_treat_years==2&measure=="losses")))
# summary(lm(RR~drtseverity, data=subset(RR2, n_treat_years==3&measure=="losses")))
# summary(lm(RR~drtseverity, data=subset(RR2, n_treat_years==4&measure=="losses")))
# 
# summary(lm(RR~drtseverity, data=subset(RR2, n_treat_years==1&measure=="gains")))
# summary(lm(RR~drtseverity, data=subset(RR2, n_treat_years==2&measure=="gains")))
# summary(lm(RR~drtseverity, data=subset(RR2, n_treat_years==3&measure=="gains")))
# summary(lm(RR~drtseverity, data=subset(RR2, n_treat_years==4&measure=="gains")))
# 
# summary(lm(RR~drtseverity, data=subset(RR2, n_treat_years==1&measure=="richness_change")))
# summary(lm(RR~drtseverity, data=subset(RR2, n_treat_years==2&measure=="richness_change")))
# summary(lm(RR~drtseverity, data=subset(RR2, n_treat_years==3&measure=="richness_change")))
# summary(lm(RR~drtseverity, data=subset(RR2, n_treat_years==4&measure=="richness_change")))
# 
# summary(lm(RR~drtseverity, data=subset(RR2, n_treat_years==1&measure=="rank_change")))
# summary(lm(RR~drtseverity, data=subset(RR2, n_treat_years==2&measure=="rank_change")))
# summary(lm(RR~drtseverity, data=subset(RR2, n_treat_years==3&measure=="rank_change")))
# summary(lm(RR~drtseverity, data=subset(RR2, n_treat_years==4&measure=="rank_change")))
# 
# summary(lm(RR~drtseverity, data=subset(RR2, n_treat_years==1&measure=="evenness_change")))
# summary(lm(RR~drtseverity, data=subset(RR2, n_treat_years==2&measure=="evenness_change")))
# summary(lm(RR~drtseverity, data=subset(RR2, n_treat_years==3&measure=="evenness_change")))
# summary(lm(RR~drtseverity, data=subset(RR2, n_treat_years==4&measure=="evenness_change")))


pvalsDrtSev=data.frame(measure=c('rich', 'even', 'rank', 'gain', 'loss'), pvalue=c(0.1405, 0.2350, 0.1872, 0.8031, 0.0012)) %>% 
  mutate(padj=p.adjust(pvalue, method="BY"))


# Multiple regression analysis --------------------------------------------


###looking at regional drivers. take the average change measure for each site averaging overall years
#get control treatment difference and join site descriptor variables

RRRac_average<-deltaracs %>% 
  pivot_longer(names_to="measure", values_to = "value", richness_change:losses) %>%   filter(n_treat_years<5) %>% 
  group_by(site_code, year, n_treat_years, trt, measure) %>% 
   summarise(value=mean(value, na.rm=T)) %>% 
  group_by(site_code, trt, measure) %>% 
  summarise(value=mean(value, na.rm=T)) %>% 
  pivot_wider(names_from = "trt", values_from = "value") %>% 
  mutate(RR=(Drought-Control)) %>% 
  left_join(site_types) %>% 
  left_join(precipcv, by="site_code") %>% 
  left_join(sitedomchange) %>% 
  left_join(siterichness) %>% 
  dplyr::select(site_code, measure, RR, PctAnnual, PctGrass, MAP, MAT2, seasonality_index, cv_ppt_inter, deltaabund, richness)

length(unique(RRRac_average$site_code))


#load importance package here to not interfere with other code
#library(relaimpo)
#library(MASS)

####Okay, seasonality and cv_ppt_inter are very strongly correlated, and also correlated with MAP. I am not going to use either. End of discussion

#stepwise multiple regression models
mrich2<-stepAIC(lm(RR~MAP+MAT2+PctAnnual+richness+deltaabund, data=subset(RRRac_average, measure=="richness_change")))
summary(mrich2)
calc.relimp(mrich2)

meven2<-stepAIC(lm(RR~MAP+MAT2+PctAnnual+richness+deltaabund, data=subset(RRRac_average, measure=="evenness_change")))
summary(meven2)
calc.relimp(meven2)

mrank2<-stepAIC(lm(RR~MAP+MAT2+PctAnnual+richness+deltaabund, data=subset(RRRac_average, measure=="rank_change")))
summary(mrank2)
calc.relimp(mrank2)

mgain2<-stepAIC(lm(RR~MAP+MAT2+PctAnnual+richness+deltaabund, data=subset(RRRac_average, measure=="gains")))
summary(mgain2)
calc.relimp(mgain2)

mloss2<-stepAIC(lm(RR~MAP+MAT2+PctAnnual+richness+deltaabund, data=subset(RRRac_average, measure=="losses")))
summary(mloss2)
calc.relimp(mloss2)


### Figure 3 of MAP and richness and losses ---------------------------------


toplotlm<-RRRac_average %>% 
  filter(measure %in% c("losses", "richness_change"))

plotlm<-ggplot(data=toplotlm, aes(x=MAP, y=RR))+
  geom_point()+
  geom_smooth(method="lm", color="black", alpha=0.1)+
  geom_hline(yintercept = 0)+
  xlab('MAP (mm)')+
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(), axis.title.y = element_blank())+
  facet_wrap(~measure, scales='free', labeller = labeller(measure=labs), nrow=2)+
  ggtitle("B)")

plotlm

combined_grob_2<-ggarrange(Drtsevfig, plotlm, ncol=1, heights = c(1.2,1.8))

Fig3<-
annotate_figure(combined_grob_2,
                left = text_grob("Drought-Control Differences", rot = 90, size = 14))

Fig3
ggsave("C:\\Users\\mavolio2\\Dropbox\\IDE (1)\\Papers\\Community-comp_change\\Fig3.jpg", plot=Fig3, units="in", width=3, height=6)


# Analysis of trait and abundance based losses ----------------------------

####Filling in missing data
MissingDat<-dat3%>% #
  mutate(rep=paste(site_code, replicate, sep=";")) %>%
  filter(max_cover!=0&Family!="NULL") %>%
  # standardizing lifeform and lifespan information
  mutate(functional_group = ifelse(functional_group %in% c("GRAMINOID","Grass", 'GRASS'),"Grass",
  ifelse(functional_group%in% c("VINE","TREE","WOODY","SHRUB","SUBSHRUB"),"Woody",
 ifelse(functional_group %in% c("BRYOPHYTE","MOSS","CLUBMOSS","LICHEN","FUNGI"),"NONVASCULAR",
  ifelse(functional_group %in% c("FORB", "LEGUME"), "Forb", functional_group)))),
  local_lifespan = ifelse(local_lifespan %in% c("BIENNIAL","PERENNIAL"), "Perennial",ifelse(local_lifespan == "UNK","NULL",local_lifespan))) %>% # local_lifeform consolidation
  filter(functional_group != "FERN") %>%
  #filter(functional_group != "SUCCULENT") %>%
  #filter(functional_group != "CACTUS"&local_lifeform!='NONVASCULAR') %>%
  filter(functional_group == "NULL",
         local_lifespan == "NULL") %>%
  dplyr::select(site_code, Family, Taxon, functional_group, local_lifespan, ps_path, N.fixer) %>%
  unique
# 
# # write.csv(MissingDat, "C:\\Users\\mavolio2\\Dropbox\\IDE (1)\\data_processed\\community_comp\\missingtraitdata.csv", row.names=F)

#Notes - drop datasets with missing years, need full 3 (2 years drought), 4 (3 years drought), or 5 (4 years drought) years of data.
#do calculations seperately for each duration to be sure losses are being calcualted correctly.

##Dropping rare categories and merging in missing data
datCat<-dat3%>% # 
  dplyr::select(site_code, year, trt, block, plot, subplot, Family, Taxon, local_provenance, local_lifespan, functional_group, N.fixer, ps_path, max_cover, n_treat_years, replicate) %>% 
  mutate(rep=paste(site_code, replicate, sep=";")) %>% 
  filter(max_cover!=0&Family!="NULL") %>% 
  # standardizing lifeform and lifespan information
  mutate(functional_group = ifelse(functional_group %in% c("GRAMINOID",'GRASS'),"Grass", ifelse(functional_group%in% c("VINE","TREE","WOODY","SHRUB","SUBSHRUB"),"Woody",ifelse(functional_group %in% c("BRYOPHYTE","MOSS","CLUBMOSS","LICHEN","FUNGI"),"NONVASCULAR", ifelse(functional_group %in% c("FORB", "LEGUME"), "Forb", functional_group)))),#lifeform clean up
         local_lifespan = ifelse(local_lifespan %in% c("BIENNIAL","PERENNIAL"), "Perennial",ifelse(local_lifespan == "UNK","NULL", ifelse(local_lifespan=="ANNUAL", 'Annual', local_lifespan)))) %>% # lifespan consolidation
  filter(functional_group != "FERN") %>%
 filter(functional_group != "CACTUS"&functional_group!='NONVASCULAR')%>%
  filter(functional_group != "NULL",
         local_lifespan != "NULL",
         local_lifespan!="INDETERMINATE",
         ps_path != "NULL",
         ps_path!='C3-C4 INTERMEDIATE') %>%
  mutate(N.fixer = ifelse(N.fixer == 0, "Non-N-fixer",
                          ifelse(N.fixer == 1, "N-fixer",NA))) %>% 
  dplyr::select(site_code, trt, block, plot, subplot, Taxon, functional_group, local_lifespan, N.fixer, ps_path, n_treat_years, max_cover) %>% 
  filter(n_treat_years<5& n_treat_years>-1) 


length(unique(datCat$site_code)) 

#pretreat cover
pretrt_cover<-dat3 %>% 
  filter(n_treat_years==0) %>% 
  dplyr::select(site_code, trt, block, plot, subplot, Taxon, max_cover) %>% 
  rename(pretrt=max_cover)


#what years of data do sites have? getting rid of sites with missing years of data
yrsdata<-datCat %>% 
  dplyr::select(site_code, n_treat_years) %>%
  unique() %>% 
  filter(n_treat_years!=0) %>% 
  group_by(site_code) %>% 
  mutate(n=length(n_treat_years), max=max(n_treat_years)) %>% 
  filter(n==max) %>% 
  dplyr::select(site_code, max) %>% 
  filter(max>1) %>% 
  unique()

two.years<-yrsdata %>%
  filter(max==2)
three.years<-yrsdata %>%
  filter(max==3)
four.years<-yrsdata %>%
  filter(max==4)

##do for 3, and 4 year droughts separately and then together.


# datblip2_two<-datCat %>% 
#   right_join(two.years) %>% 
#   pivot_wider(names_from = n_treat_years, names_prefix = "y", values_from = max_cover, values_fill = 0) %>% 
#   mutate(outcome=ifelse(y0>0&y1==0&y2==0|y0>0&y1>0&y2==0, "loss", 'other')) %>% 
#   mutate(loss=ifelse(outcome=='loss', 1, 0)) %>% 
#   left_join(pretrt_cover) %>% 
#   filter(!is.na(pretrt)) %>% 
#   select(site_code, trt, block, plot, subplot, Taxon, local_lifeform, local_lifespan, N.fixer, ps_path, loss, pretrt)

###determining loss, we are only looking at losses.
datblip2_three<-datCat %>% 
  right_join(three.years) %>% 
  pivot_wider(names_from = n_treat_years, names_prefix = "y", values_from = max_cover, values_fill = 0) %>% 
  mutate(outcome=ifelse(y0>0&y1==0&y2==0&y3==0|y0>0&y1>0&y2==0&y3==0, "loss", 'other')) %>% 
  mutate(loss=ifelse(outcome=='loss', 1, 0)) %>% 
  left_join(pretrt_cover) %>% 
  filter(!is.na(pretrt)) %>% 
  dplyr::select(site_code, trt, block, plot, subplot, Taxon, functional_group, local_lifespan, N.fixer, ps_path, loss, pretrt)

datblip2_four<-datCat %>%
  right_join(four.years) %>% 
  pivot_wider(names_from = n_treat_years, names_prefix = "y", values_from = max_cover, values_fill = 0) %>% 
  mutate(outcome=ifelse(y0>0&y1==0&y2==0&y3==0&y4==0|y0>0&y1>0&y2==0&y3==0&y4==0|y0>0&y1>0&y2>0&y3==0&y4==0, "loss",'other')) %>% 
  mutate(loss=ifelse(outcome=='loss', 1, 0)) %>% 
  left_join(pretrt_cover) %>% 
  filter(!is.na(pretrt)) %>% 
  dplyr::select(site_code, trt, block, plot, subplot, Taxon, functional_group, local_lifespan, N.fixer, ps_path, loss, pretrt)

datLoss<-datblip2_three %>% 
  bind_rows(datblip2_four)


length(unique(datLoss$site_code))
  

# ###thinking about groupings
#c3/c4 with functional type
group3<-datLoss %>%
  group_by(functional_group, ps_path) %>%
  summarize(n=length(pretrt))

#n-fixer lifeform
group2<-datLoss %>%
  filter(outcome=='gain') %>%
  group_by(local_lifeform, N.fixer, ps_path, local_lifespan) %>%
  summarise(n=length(pretrt))



#Using binomial logistic regression to look for the effect of pre-treatment abundance, drought treatment and functional trait

####LOSSES
#lifeform
loss_lifeform <- glmer(loss ~ functional_group*pretrt + (1|site_code), family = binomial(), data = subset(datLoss, trt=='Drought'))
Anova(loss_lifeform)

loss_lifeform <- glmer(loss ~ trt*functional_group*pretrt + (1|site_code), family = binomial(), data = datLoss)
Anova(loss_lifeform)

plotlifeform<-datLoss %>% 
  mutate(loss2=ifelse(functional_group=="Forb"&loss==0, 0.04, ifelse(functional_group=='Grass'&loss==0, 0.02, ifelse(functional_group=="Grass"&loss==1, 0.98, ifelse(functional_group=="Woody"&loss==1, 0.96, loss)))))

#lifespan
loss_lifespan <- glmer(loss ~ trt*local_lifespan*pretrt + (1|site_code), family = binomial(), data = subset(datLoss))
Anova(loss_lifespan)

loss_lifespan <- glmer(loss ~ local_lifespan*pretrt + (1|site_code), family = binomial(), data = subset(datLoss, trt=='Drought'))
Anova(loss_lifespan)

plotlifespan<-datLoss %>% 
  mutate(loss2=ifelse(local_lifespan=="Annual"&loss==0, 0.02, ifelse(local_lifespan=='Perennial'&loss==1, 0.98, loss)))

#nfixation
loss_Nfix <- glmer(loss ~ trt*N.fixer*pretrt + (1|site_code), family = binomial(), data = subset(datLoss, functional_group=="Forb"))
Anova(loss_Nfix)

loss_Nfix <- glmer(loss ~ N.fixer*pretrt + (1|site_code), family = binomial(), data = subset(datLoss, functional_group=="Forb"&trt=='Drought'))
Anova(loss_Nfix)

plotnfix<-datLoss %>% 
  mutate(loss2=ifelse(N.fixer=="Non-N-fixer"&loss==0, 0.02, ifelse(N.fixer=='N-fixer'&loss==1, 0.98, loss)))

#photosynthetic pathway

loss_ps <- glmer(loss ~ trt*ps_path*pretrt + (1|site_code), family = binomial(), data = subset(datLoss, functional_group=="Grass"))
Anova(loss_ps)

loss_ps <- glmer(loss ~ ps_path*pretrt + (1|site_code), family = binomial(), data = subset(datLoss, functional_group=="Grass"&trt=='Drought'))
Anova(loss_ps)

plotps<-datLoss %>% 
  mutate(loss2=ifelse(ps_path=="C3"&loss==0, 0.02, ifelse(ps_path=='C4'&loss==1, 0.98, loss)))

# ####looking at broad fucntional categories. The model for all categories didn't converge, so I am focusing on annuals only.
# datLoss2<-datLoss %>% 
#   mutate(cat=ifelse(local_lifeform=='Forb'&local_lifespan=='Annual', 'Ann. Forb',
#                     ifelse(local_lifeform=='Forb'&local_lifespan=='Perennial'&N.fixer=='N-fixer', 'N-fix. Forb',
#                            ifelse(local_lifeform=='Forb'&local_lifespan=='Perennial'&N.fixer=='Non-N-fixer', 'Non-N-fix. Forb',
#                                   ifelse(local_lifeform=='Grass'&local_lifespan=='Annual', 'Ann. Grass',
#                                          ifelse(local_lifeform=='Grass'&local_lifespan=='Perennial'&ps_path=='C3', 'C3 Grass',
#                                                 ifelse(local_lifeform=='Grass'&local_lifespan=='Perennial'&ps_path=='C4', 'C4 Grass',
#                                                        ifelse(local_lifeform=='Woody', 'Woody', 'ZZZ'))))))))
# 
# # doing lifefrom/lifespan comparison
# datLoss3<-datLoss %>%
#   mutate(cat=ifelse(functional_group=='Forb'&local_lifespan=='Annual', 'Ann. Forb',
#                     ifelse(functional_group=='Forb'&local_lifespan=='Perennial', 'Peren. Forb',
#                     ifelse(functional_group=='Grass'&local_lifespan=='Annual', 'Ann. Grass',
#                    ifelse(functional_group=='Grass'&local_lifespan=='Perennial', 'Peren. Grass','ZZZ')))))
# #
# 
# loss_cat <- glmer(loss ~ trt*cat*pretrt + (1|site_code), family = binomial(), data = subset(datLoss2))
# Anova(loss_cat)
# 
# loss_cat2 <- glmer(loss ~ cat*pretrt + (1|site_code), family = binomial(), data = subset(datLoss3, trt=='Drought'&functional_group!='Woody'))
# Anova(loss_cat2)
# 
# loss_Acat <- glmer(loss ~ cat*pretrt + (1|site_code), family = binomial(), data = subset(datLoss2, local_lifespan=='Annual'&local_lifeform!='Woody'&trt=='Drought'))
# #summary(loss_Acat)
# Anova(loss_Acat)
# 
# plotcat<-datLoss2 %>%
#   mutate(loss2=ifelse(cat=="Ann. Forb"&loss==0, 0.12,
#                ifelse(cat=='C3 Grass'&loss==0, 0.08,
#                ifelse(cat=='C3 Grass'&loss==1, 0.96,
#                ifelse(cat=='C4 Grass'&loss==1, 0.94,
#                ifelse(cat=='C4 Grass'&loss==0, 0.06,
#                ifelse(cat=='N-fix. Forb'&loss==0, 0.04,
#                ifelse(cat=='N-fix. Forb'&loss==1, 0.92,
#                ifelse(cat=='Non-N-fix. Forb'&loss==0, 0.02,
#                ifelse(cat=='Non-N-fix. Forb'&loss==1, 0.90,
#                ifelse(cat=='Woody'&loss==1, 0.88,
#                ifelse(cat=='Ann. Grass'&loss==1, 0.98,
#                ifelse(cat=='Ann. Grass'&loss==0, 0.10,loss)))))))))))))

###checking pvalues

pvalsTraits=data.frame(measure=c('form', 'span', 'N', 'PS'), pvalue=c(0.00001, 0.00011, 0.2723 , 0.15187)) %>%
  mutate(padj=p.adjust(pvalue, method="BY"))

pvalsAbund=data.frame(measure=c('form', 'span', 'N', 'PS'), pvalue=c(0.00001, 0.000001, 0.00001, 0.00001)) %>%
  mutate(padj=p.adjust(pvalue, method="BY"))

pvalsTraitAbund=data.frame(measure=c('form', 'span', 'N', 'PS'), pvalue=c(0.8183, 0.4774, 0.005815, 0.06607)) %>%
  mutate(padj=p.adjust(pvalue, method="BY"))

###Figure 4 for loss probabilities-------------
LF.Loss<-
  ggplot(data=subset(plotlifeform, trt=='Drought'), aes(x=pretrt, y=loss2, color=functional_group))+
  geom_point()+
  scale_color_manual(name='', values=c('#E69F00','#56B4E9', '#000000'))+
  geom_smooth(aes(y=loss), method = 'glm', method.args=list(family='binomial'), alpha = 0.1)+
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(), legend.position = 'top', plot.title = element_text(size=12))+
  ggtitle('A) Lifeform')+
  #xlab("Pre-treatment Abundance")+
  #ylab("Loss Probability")+
  labs(x=NULL, y=NULL)+
  annotate('text', y=0.8, x= Inf, label='Trait *\nAbund *\nTr. x Ab. ns', size=3, hjust=1.2)
LF.Loss

LS.loss<-
  ggplot(data=subset(plotlifespan, functional_group!='Woody'&trt=='Drought'), aes(x=pretrt, y=loss2, color=local_lifespan))+
  geom_point()+
  scale_color_manual(name='', values=c('#009E73', '#F0C2E0'),labels=c('Annual', 'Perennial'))+
  ggtitle('B) Lifespan')+
  geom_smooth(aes(y=loss), method = 'glm', method.args=list(family='binomial'), alpha=0.1)+
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(), legend.position = 'top', plot.title = element_text(size=12))+
  #xlab("Pre-treatment Abundance")+
  #ylab("Loss Probability")+
  labs(x=NULL, y=NULL)+
  annotate('text', y=0.8, x= Inf, label='Trait *\nAbund *\nTr. x Ab. ns', size=3, hjust=1.2)
LS.loss

NFix.Loss<-
  ggplot(data=subset(plotnfix, functional_group=='Forb'&trt=='Drought'), aes(x=pretrt, y=loss2, color=N.fixer))+
  geom_point()+
  scale_color_manual(name='', values=c('#0072B2', '#CC79A7'))+
  geom_smooth(aes(y=loss), method = 'glm', method.args=list(family='binomial'), alpha=0.1)+
  ggtitle('C) Forb Nitrogen Fixation')+
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(), legend.position = 'top', plot.title = element_text(size=12))+
  #xlab("Pre-treatment Abundance")+
  #ylab("Loss Probability")+
  labs(x=NULL, y=NULL)+
  annotate('text', y=0.8, x= Inf, label='Trait ns\nAbund *\nTr. x Ab. *', size=3, hjust=1.2)
NFix.Loss
# 
ps.Loss<-
  ggplot(data=subset(plotps, functional_group=="Grass"&trt=='Drought'), aes(x=pretrt, y=loss2, color=ps_path))+
  geom_point()+
  scale_color_manual(name='', values=c('#D55E00', '#999999'))+
  ggtitle('D) Grass Photosynthetic Pathway')+
  geom_smooth(aes(y=loss), method = 'glm', method.args=list(family='binomial'), alpha=0.1)+
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(), legend.position = 'top',plot.title = element_text(size=12))+
  #xlab("Pre-treatment Abundance")+
  #ylab("Loss Probability")+
  labs(x=NULL, y=NULL)+
  annotate('text', y=0.8, x= Inf, label='Trait ns\nAbund *\nTr. x Ab. ns', size=3, hjust=1.2)
ps.Loss
# 
# Acat.loss<-
#   ggplot(data=subset(plotcat, local_lifespan=='Annual'&local_lifeform!='Woody'), aes(x=pretrt, y=loss2, color=cat, linetype=trt))+
#   geom_point()+
#   scale_color_manual(name='Lifeform', values=c('black','darkgray'))+
#   geom_smooth(aes(y=loss), method = 'glm', method.args=list(family='binomial'), alpha = 0.1)+
#   theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank())+
#   xlab("Pre-treatment Abundance")+
#   ylab("Loss Probability")+
#   guides(linetype=guide_legend(override.aes = list(color='black')))+
#   scale_linetype_manual(name='Treatment', values=c(1,4))
# Acat.loss
# 
# Acat.loss<-
#   ggplot(data=subset(plotcat, trt=='Drought'), aes(x=pretrt, y=loss2, color=cat))+
#   geom_point()+
#   scale_color_manual(name='Plant\nFunctional Type', values=c('magenta','chartreuse', 'darkolivegreen', 'forestgreen', 'purple', 'darkorchid4', 'black'))+
#   geom_smooth(aes(y=loss), method = 'glm', method.args=list(family='binomial'), alpha = 0.1)+
#   theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank())+
#   xlab("Pre-treatment Abundance")+
#   ylab("Loss Probability")+
#   guides(linetype=guide_legend(override.aes = list(color='black')))
#   #scale_linetype_manual(name='Treatment', values=c(1,4))
# Acat.loss

###put all figs together

# Combine into one grob
combined_grob <- ggarrange(LF.Loss, LS.loss, NFix.Loss, ps.Loss, ncol = 4,nrow = 1)


# Add common axis labels using annotate_figure

lossfig<-
  annotate_figure(combined_grob,
                  left = text_grob("Loss Probability", rot = 90, size = 14),
                  bottom = text_grob("Pre-Drought Abundance", size = 14))

lossfig


ggsave("C:\\Users\\mavolio2\\Dropbox\\IDE (1)\\Papers\\Community-comp_change\\lossfigJuly26.jpg", plot=lossfig, units="in", width=11.8, height=4)

# Appendix Figures 2 and 3 ---------------------------
###pairs funtion to make panels
panel.cor <- function(x, y, cex.cor = 1, method = "pearson", ...) {
  options(warn = -1)                   # Turn of warnings (e.g. tied ranks)
  usr <- par("usr"); on.exit(par(usr)) # Saves current "usr" and resets on exit
  par(usr = c(0, 1, 0, 1))             # Set plot size to 1 x 1
  r <- cor(x, y, method = method, use = "pair")               # correlation coef
  p <- cor.test(x, y, method = method)$p.val                  # p-value
  n <- sum(complete.cases(x, y))                              # How many data pairs
  txt <- format(r, digits = 3)                                # Format r-value
  txt1 <- format(p, digits = 3)                                 # Format p-value
  txt2 <- paste0("r = ", txt, '\n', "p = ", txt1, '\n', 'n = ', n) # Make panel text
  text(0.5, 0.5, txt2, cex = cex.cor, ...)                      # Place panel text
  options(warn = 0)                                             # Reset warning
}

pairsplot<-RRRac_average %>% 
  rename(PrecipCV=cv_ppt_inter, MAT=MAT2, SiteRichness=richness, DomSpChange=deltaabund, Season=seasonality_index) %>% 
  dplyr::select(site_code, MAP, MAT, PctAnnual, SiteRichness, DomSpChange) %>% 
  unique()

pair<-pairs(pairsplot[,2:6], lower.panel = panel.cor, cex.cor=1)
pair

comchangeplot<-RRRac_average %>% 
  dplyr::select(site_code, measure, RR, deltaabund) %>% 
  pivot_wider(names_from = measure, values_from = RR, values_fill = NA) %>% 
  rename(DomSpChange=deltaabund, SpGains=gains, SpLosses=losses, RichnessChg=richness_change, EvennessChg=evenness_change, ReOrdering=rank_change) %>% 
  dplyr::select(SpGains, SpLosses, RichnessChg, EvennessChg, ReOrdering, DomSpChange)
pair2<-pairs(comchangeplot[,2:7], lower.panel = panel.cor, cex.cor=1)

#this export isn't working. Probably b/c it isn't a ggolot. UGH.
# ggsave("C:\\Users\\mavolio2\\Dropbox\\IDE (1)\\Papers\\Community-comp_change\\pairs.jpg", plot=pair, units="in", width=3, height=3)
# 
# ggsave("C:\\Users\\mavolio2\\Dropbox\\IDE (1)\\Papers\\Community-comp_change\\pairs_measures.jpg", plot=pair2, units="in", width=3, height=3)

###histogram for talk
hist<-RRRac_average %>% 
  select(site_code, PctAnnual, PctGrass, MAP, MAT2, deltaabund, richness) %>% 
  unique() %>% 
  pivot_longer(PctAnnual:richness, names_to = 'attribute', values_to = 'value') %>% 
  mutate(attribute2=factor(attribute, levels=c('PctAnnual', 'PctGrass', 'deltaabund', 'richness', 'MAP', 'MAT2')))

labs1=c(MAT2="Mean Annual Temp.", deltaabund='Dom Sp. Chg.', MAP='Mean Annual Precip.', richness="Site Richness", PctAnnual='Pct. Annual Cover', PctGrass= 'Pct. Grass Cover')

theme_set(theme_bw(16))
ggplot(dat=hist, aes(x=value, fill=attribute2))+
  geom_histogram(bins=10)+
  scale_fill_manual(values=c( 'darkgreen',  'green3', 'lightgreen', 'gray','cornflowerblue','blue'))+
  facet_wrap(~attribute2, scales='free', labeller = labeller(attribute2=labs1), ncol=6)+
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(), legend.position = 'none')+
  xlab("")+
  ylab("")



# Figure 1: Map of sites + covariate distribution -------------------------
library(rnaturalearth)
library(rnaturalearthdata)
library(ggspatial)
library(paletteer)
# Load world map 
world <- ne_countries(scale = "medium", returnclass = "sf")
class(world)

latlong<-read.csv("Site_Elev-Disturb.csv")
sites2<-sites %>% 
  left_join(latlong)

# Map sites in each continent
map <- ggplot() + 
  geom_sf(data = world, fill = "antiquewhite") + 
  #geom_sf(data = oz_states, colour = "black", fill = NA) + 
  geom_point(data = sites2, mapping = aes(x = longitud, y = latitud),
             pch = 21, 
             color = "black", 
             size = 1.5, 
             fill='black') + 
  scale_fill_paletteer_d(`"dutchmasters::milkmaid"`) +
  geom_jitter(position = "jitter") +
  theme_bw(base_size = 16) +
  labs(x = "Latitude", y = "Longitude") + 
  annotation_north_arrow(location = "bl", which_north = "true", 
                         pad_x = unit(0.25, "in"), pad_y = unit(0.5, "in"),
                         style = north_arrow_fancy_orienteering) + 
  theme(panel.grid.major = element_blank(), 
        panel.background = element_rect(fill = "aliceblue")) + 
  coord_sf(ylim = c(-80, 80), expand = FALSE)#+
#ggtitle('IDE Sites (n = 83)')
map

sitemap<-dat3 %>% 
  dplyr::select(site_code, map) %>% 
  unique()

# Make histograms of covariates
hist1 <- ggplot() +
  geom_histogram(data = sitemap, binwidth = 10, mapping = aes(x = map/10), fill = "darkblue", color = "antiquewhite") +
  theme_bw(base_size = 12) +
  ylim(0, 20) +
  scale_x_continuous(breaks = c(0, 100, 200))+
  labs(x = "MAP (cm)", y = "Site Count")+
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank())
hist1

hist2 <- ggplot() +
  geom_histogram(data = siterichness, binwidth = 5, mapping = aes(x = richness), fill = "darkgreen", color = "antiquewhite") +
  theme_bw(base_size = 12) +
  ylim(0, 20) +
  labs(x = "Richness", y = "")+
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank())
hist2

hist3 <- ggplot() +
  geom_histogram(data = site_types, binwidth = 10, mapping = aes(x = PctAnnual), fill = "brown", color = "antiquewhite") +
  theme_bw(base_size = 12) +
  ylim(0, 20) +
  labs(x = "Annuals (percent)", y = "")+
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank())
hist3

drtsev<-drt %>% 
  filter(0<n_treat_years&n_treat_years<5)

hist4 <- ggplot() +
  geom_histogram(data = drtsev, binwidth = 0.1, mapping = aes(x = drtseverity), fill = "black", color = "antiquewhite") +
  theme_bw(base_size = 12) +
  ylim(0, 80) +
  labs(x = "Drought Severity", y = "")+
  scale_x_continuous(breaks = c(0, -0.5, -1))+
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank())
hist4

ggplot(data = drtsev, aes(x = drtseverity))+
  geom_histogram(binwidth = 0.1)

mean(drtsev$drtseverity, na.rm=T)

# Combine into one figure
Fig1<- grid.arrange(map, hist1, hist2, hist3, hist4, nrow = 2, 
                    layout_matrix = rbind(c(1,1, 1,1), c(1,1,1,1), c(2,3,4,5)))

Fig1

ggsave("C:\\Users\\mavolio2\\Dropbox\\IDE (1)\\Papers\\Community-comp_change\\MAP.jpeg", plot=Fig1, units="in", width=7, height=4.5)



# Appendix Figure 1 - stitcher plots ----------------------------------

RRRich<- as.data.table(RRall)[measure == "richness_change", ]
RRLoss <- as.data.table(RRall)[measure == "losses", ]
RRgains <- as.data.table(RRall)[measure == "gains", ]
habitat <- dat |> 
  select(site_code, habitat.type) |> 
  unique() |> 
  mutate(habitat=ifelse(habitat.type %in% c('Forest', 'Forest understory'), 'Shrubland', habitat.type))

# Separately for losses, gains and richness change

# Losses
stitches_loss <- RRLoss %>%
  group_by(site_code) %>%
  summarise(mean = mean(RR, na.rm = TRUE), sd = sd(RR, na.rm = TRUE),
            n = length(RR)) %>%
  mutate(se=sd/sqrt(n), CI=se*1.96) %>%
  ungroup() %>%
  arrange(mean)
stitches_loss$Sig<-with(stitches_loss, mean + CI <= 0 | mean - CI >= 0)
#stitches_loss <- merge(stitches_loss, drt, by = "site_code")
stitches_loss <- merge(stitches_loss, habitat, by = "site_code")
site_order <- reorder(stitches_loss$site_code, -(stitches_loss$mean))
site_list_order <- levels(site_order)

Fig.stitch.loss <-ggplot(stitches_loss, aes(x = mean,y=reorder(site_code, -mean))) +
  geom_vline(xintercept=0,size=0.5,lty=2)+
  geom_segment(aes(x=mean-CI,y=reorder(site_code, -mean),
                   xend=mean+CI,yend=reorder(site_code, -mean), color = habitat,
                   linetype = reorder(Sig, mean)),linewidth = 1, size=0.25)+
  geom_point(aes(color = habitat), size = 2) +
  scale_color_manual(name="IDE Sites (n=88)",
                     values=c("mediumseagreen","rosybrown4"))+
  labs(x = "Species Losses (Drought - Control)", y="",
       linetype = "Significant")+
  theme_bw(base_size = 12)

Fig.stitch.loss

# Gains
stitches_gains <- RRgains %>%
  group_by(site_code) %>%
  summarise(mean = mean(RR, na.rm = TRUE), sd = sd(RR, na.rm = TRUE),
            n = length(RR)) %>%
  mutate(se=sd/sqrt(n), CI=se*1.96) %>%
  ungroup() %>%
  arrange(mean)
stitches_gains$Sig<-with(stitches_gains, mean + CI <= 0 | mean - CI >= 0)
#stitches_gains <- merge(stitches_gains, drt, by = "site_code")
stitches_gains <- merge(stitches_gains, habitat, by = "site_code")

Fig.stitch.gains <-ggplot(stitches_gains, aes(x = mean,y=reorder(site_code, -mean))) +
  geom_vline(xintercept=0,size=0.5,lty=2)+
  geom_segment(aes(x=mean-CI,y=reorder(site_code, -mean),
                   xend=mean+CI,yend=reorder(site_code, -mean), color = habitat,
                   linetype = reorder(Sig, mean)),linewidth = 1, size=0.25)+
  geom_point(aes(color = habitat), size = 2) +
  scale_color_manual(name="IDE Sites (n=77)",
                     values=c("mediumseagreen","rosybrown4"))+
  labs(x = "Species gainses (Drought - Control)", y="",
       linetype = "Significant")+
  theme_bw(base_size = 12)

Fig.stitch.gains

# Richness
stitches_Rich <- RRRich %>%
  group_by(site_code) %>%
  summarise(mean = mean(RR, na.rm = TRUE), sd = sd(RR, na.rm = TRUE),
            n = length(RR)) %>%
  mutate(se=sd/sqrt(n), CI=se*1.96) %>%
  ungroup() %>%
  arrange(mean)
stitches_Rich$Sig<-with(stitches_Rich, mean + CI <= 0 | mean - CI >= 0)
#stitches_Rich <- merge(stitches_Rich, drt, by = "site_code")
stitches_Rich <- merge(stitches_Rich, habitat, by = "site_code")

Fig.stitch.Rich <-ggplot(stitches_Rich, aes(x = mean,y=reorder(site_code, -mean))) +
  geom_vline(xintercept=0,size=0.5,lty=2)+
  geom_segment(aes(x=mean-CI,y=reorder(site_code, -mean),
                   xend=mean+CI,yend=reorder(site_code, -mean), color = habitat,
                   linetype = reorder(Sig, mean)),linewidth = 1, size=0.25)+
  geom_point(aes(color = habitat), size = 2) +
  scale_color_manual(name="IDE Sites (n=77)",
                     values=c("mediumseagreen","rosybrown4"))+
  labs(x = "Species Riches (Drought - Control)", y="",
       linetype = "Significant")+
  theme_bw(base_size = 12)

Fig.stitch.Rich

# One figure with shared y-axis!

stitches_Rich$metric <- "Richness Change"
stitches_gains$metric <- "Species Gains"
stitches_loss$metric <- "Species Losses"
stitches_all <- rbind(stitches_Rich, stitches_gains)
stitches_all <- rbind(stitches_all, stitches_loss)

order<-stitches_Rich |> 
  select(site_code, mean) |> 
  rename(richmean=mean)
stitches_sites <- stitches_all |> 
  left_join(order)
  
# stitches_sites <- stitches_sites %>%
#   group_by(site_code) %>%
#   summarise(mean_sev = mean(drtseverity.x), across()) %>%
#   ungroup() %>%
#   group_by(metric.x) %>%
#   distinct(site_code, .keep_all = TRUE)

stitches_sites$Sig[is.na(stitches_sites$Sig)] <- "FALSE"

SuppFig2 <-ggplot(stitches_sites, aes(x = mean, y=reorder(site_code, -richmean))) +
  facet_grid(~metric) +
  geom_point(aes(color = habitat), size = 2) +
  geom_vline(xintercept=0,size=0.5,lty=2)+
  geom_segment(aes(x=mean-CI,y=reorder(site_code, -mean),
                   xend=mean+CI,yend=reorder(site_code, -mean), color = habitat,
                   linetype = reorder(Sig, mean)),linewidth = 1, size=0.25)+
  
  scale_color_manual(name="IDE Sites (n=88)",
                     values=c("mediumseagreen","rosybrown4"))+
  labs(x = "Difference (Drought - Control)", y="",
       linetype = "Significant")+
  theme_bw(base_size = 12)

SuppFig2

ggsave("C:\\Users\\mavolio2\\Dropbox\\IDE (1)\\Papers\\Community-comp_change\\Stitcher_July26.jpeg", plot=SuppFig2, units="in", width=9, height=10.5)

####getting numbers for poster
trt<-dat3 %>% 
  select(rep, trt) %>% 
  unique()

rich<-community_structure(df = dat3, abundance.var ="max_cover", replicate.var = "rep", time.var = "n_treat_years") %>% 
  select(-Evar) 

#get the average loss of species per plots. 
rich2<-rich %>% 
  separate(rep, into=c("site_code", "plot"), sep=";",remove=F) %>% 
  group_by(site_code) %>% 
  filter(n_treat_years<5) %>% 
  mutate(max=max(n_treat_years)) %>% 
  filter(n_treat_years==0|n_treat_years==max) %>% 
  pivot_wider(names_from=n_treat_years, names_prefix = "y", values_from = richness) %>% 
  mutate(sp_change= case_when(
    max == 1 ~ y1-y0,
    max == 2 ~ y2-y0,
    max == 3 ~ y3-y0,
    max == 4 ~ y4-y0, 
    .default = 999)) %>% 
  left_join(trt) %>% 
  group_by(site_code, trt) %>% 
  summarise(mean=mean(sp_change, na.rm=T)) %>% 
  filter(trt!="Control") %>% 
  drop_na() %>% 
  right_join(sites)

mean(rich2$mean)
sd(rich2$mean)/sqrt(97)
median(rich2$mean)
Mode <- function(x) {
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}
Mode(rich2$mean)

hist<-ggplot(data=rich2, aes(x=mean))+
  geom_histogram()+
  ylab('Count')+
  xlab('Change in Richness\n(last year of drought - pre drought)')+
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank())+
  annotate('text', x=Inf, y=Inf, vjust=1.2, hjust=1.2, label='mean = -0.44\nmedian = -0.33\nmode = 0  ')

ggsave("C:\\Users\\mavolio2\\Dropbox\\IDE (1)\\Papers\\Community-comp_change\\rich_histogram_july26.jpeg", plot=hist, units="in", width=5, height=4)

#stuff for an appendix
# Calculate plot richness in year 0
rich_0 <- dat3 %>%
  filter(n_treat_years == 0) %>% 
  mutate(rep=paste(site_code, replicate, sep='::'))

plotrichness<-community_structure(df=rich_0, abundance.var = 'max_cover', replicate.var = 'rep') %>% 
  separate(rep, into=c('site_code', 'replicate'), sep='::') %>% 
  group_by(site_code) %>% 
  summarize(mrich=mean(richness))
# Table for trajectory analyses -------------------------------------------

# #table of trajectory analyes
# yr1<-read.csv('C:\\Users\\mavolio2\\Dropbox\\IDE (1)\\papers\\Community-comp_change\\pre_vs_year_1_post_trajectory_summary.csv') %>% 
#   mutate(yr=1)
# yr2<-read.csv('C:\\Users\\mavolio2\\Dropbox\\IDE (1)\\papers\\Community-comp_change\\pre_vs_year_2_post_trajectory_summary.csv') %>% 
#   mutate(yr=2)
# yr3<-read.csv('C:\\Users\\mavolio2\\Dropbox\\IDE (1)\\papers\\Community-comp_change\\pre_vs_year_3_post_trajectory_summary.csv') %>% 
#   mutate(yr=3)
# yr4<-read.csv('C:\\Users\\mavolio2\\Dropbox\\IDE (1)\\papers\\Community-comp_change\\pre_vs_year_4_post_trajectory_summary.csv') %>% 
#   mutate(yr=4)
# 
# fortable<-yr1 %>% 
#   bind_rows(yr2, yr3, yr4) %>% 
#   group_by(site) %>% 
#   mutate(max=max(yr)) %>% 
#   filter(yr==max) %>% 
#   ungroup() %>% 
#   mutate(padj=p.adjust(P_Value, method="BY")) %>% 
#   dplyr::select(site, analysis_period, diff, Z_Score, P_Value,padj, analysis_period) %>% 
#   mutate(ZScore=round(Z_Score, 3), 
#          PVAdj=round(padj, 3))
# 
# missing<-sites %>% 
#   left_join(fortable, join_by('site_code'=="site")) %>% 
#   left_join(sites2) %>% 
#   select(site_code, site_name, continent, country, analysis_period, diff, ZScore, P_Value, PVAdj)
# 
# write.csv(missing, 'C:\\Users\\mavolio2\\Dropbox\\IDE (1)\\data_processed\\community_comp\\trajectory\\March 2024\\table for paper_July26.csv', row.names = F)


#####doing permanova analyses
##pull out last year for each dataset

dat4<-dat3 %>% 
  filter(n_treat_years<5) %>% 
  group_by(site_code) %>% 
  mutate(max=max(n_treat_years)) %>% 
  filter(n_treat_years==max)


sc<-unique(dat4$site_code)

permanova<-data.frame()

for (i in 1:length(sc)){
  
  subset<-dat4%>%
    filter(site_code==sc[i])
  
  wide<-subset %>% 
    select(site_code, n_treat_years, year, trt, replicate, Taxon, max_cover)%>%
    pivot_wider(names_from = "Taxon", values_from = "max_cover", values_fill=0)
  
  out<-adonis2(wide[6:ncol(wide)]~trt, data=wide)
  
  output<-out[1,4:5] %>% 
    mutate(n_treat_year=unique(subset$n_treat_years), site_code=unique(subset$site_code))
    
  
  permanova<-permanova%>%
    bind_rows(output)
}

permanova<-permanova %>% 
  rename(pval="Pr(>F)") %>% 
  mutate(pajd=p.adjust(pval, method = 'BY'))

export<-permanova |> 
  left_join(sites2) |> 
  select(site_code, site_name, continent, country, n_treat_year, `F`, pval, pajd)

write.csv(export, 'C:\\Users\\mavolio2\\Dropbox\\IDE (1)\\data_processed\\community_comp\\trajectory\\March 2024\\table for paper_July26_permanova.csv', row.names = F)

#what are happenning at these 10 sites that have change, in terms of these metrics
#make fig 2 for the 10 sites.

MeanCI_subset<-deltarac4yrs %>%
  filter(site_code %in% c('sgsdrt.us', 'yanchi.cn', 'gmgranite.us', 'jrnchi.us', 'sevmixed.us', 'urat.cn', 'sevblack.us', 'nplatte.us','baddrt.de', 'sevblue.us')) %>% 
  select(site_code, replicate, year, trt, n_treat_years, richness_change, evenness_change, rank_change, gains, losses, change) %>% 
  pivot_longer(richness_change:change, names_to = "measure", values_to = "value") %>% 
  group_by(site_code, trt, measure) %>% 
  summarize(mean=mean(value, na.rm=T), n=length(value), sd=sd(value, na.rm=T)) %>% 
  mutate(se=sd/sqrt(n), CI=se*1.96) %>% 
  mutate(n_treat_years=5)

# Change for each year of the experiment
deltaracs_long_by_year_subset <-deltarac4yrs %>%
  filter(site_code %in% c('sgsdrt.us', 'yanchi.cn', 'gmgranite.us', 'jrnchi.us', 'sevmixed.us', 'urat.cn', 'sevblack.us', 'nplatte.us','baddrt.de', 'sevblue.us')) %>% 
  select(site_code, replicate, year, trt, n_treat_years, richness_change, evenness_change, rank_change, gains, losses, change) %>% 
  pivot_longer(richness_change:change, names_to = "measure", values_to = "value") %>% 
  group_by(site_code, n_treat_years, trt, measure) %>% 
  summarise(mean = mean(value, na.rm = TRUE), sd = sd(value, na.rm = TRUE),
            n = length(value)) %>% 
  mutate(se=sd/sqrt(n), CI=se*1.96) %>% 
  bind_rows(MeanCI_subset)

deltaracs_long_by_year_subset$measure <- factor(deltaracs_long_by_year_subset$measure,
                                         levels = c("gains",
                                                    "losses",
                                                    "richness_change",
                                                    "evenness_change",
                                                    "rank_change", 
                                                    'change'))
labs=c(gains="Sp. Gains", losses='Sp. Losses', richness_change="Richness Chg.", evenness_change='Evenness Chg.', rank_change= 'Reordering', change="Dom. Abund. Chg.")

Fig2_subset <- ggplot(data = deltaracs_long_by_year_subset, aes(x=as.factor(n_treat_years), y=mean, color = trt))+
  scale_color_manual(values=c("darkgreen","darkorange")) + 
  facet_grid(measure~site_code, scales = "free", labeller = labeller(measure=labs)) +
  geom_point(aes(color = trt), size = 3, position = position_dodge(width = 0.3)) +
  geom_errorbar(aes(ymin=mean-se, ymax=mean+se, color = trt),
                width = 0, linewidth = 1, position = position_dodge(width = 0.3)) +
  labs(y = "Change from pre-treatment", x = "Years of treatment", color = "Treatment")+
  theme(panel.grid.major=element_blank(), panel.grid.minor=element_blank(), legend.position = "top")+
  geom_vline(xintercept = 4.5)+
  scale_x_discrete(labels=c('1', '2', '3', '4', 'Overall'))

Fig2_subset

subsetyrs<-deltaracs_long_by_year_subset %>% 
  ungroup() %>% 
  select(site_code, n_treat_years) %>% 
  unique()

nreps<-dat3 %>% 
  filter(trt=="Control") %>% 
  select(site_code, block, plot, subplot) %>% 
  unique() %>% 
  group_by(site_code) %>% 
  summarize(n=length(subplot)) %>% 
  filter(n>3)

nyears<-dat3 %>% 
  group_by(site_code) %>% 
  mutate(max=max(n_treat_years)) %>% 
  select(site_code, max) %>% 
  unique() %>% 
  filter(max>2)

nreps_years<-nreps %>% 
  right_join(nyears) %>% 
  na.omit()
