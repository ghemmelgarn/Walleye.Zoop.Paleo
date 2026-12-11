#This script calculates metrics with the measurements of the sediments zoops to use as potential inputs to the transfer function


#packages
library(tidyverse)
library(ggplot2)
library(lme4)
library(lmerTest)
library(GGally)


#Read in data----
mes_data <- read.csv("Q:/Shared drives/Hansen Lab/RESEARCH PROJECTS/Walleye paleolimnology and zooplankton/Data/Processed Data/Sediment Zoop Processed Data/All_Measured_Remains2026-12-08.csv")


#make simpler names for the measurement columns and isolate columns you need for this script
mes_data_rename <- mes_data %>% 
  rename(car_len_um = Carapace.Length.µm,
         muc_len_um = Mucro.Length.µm,
         muc_seg = Mucro.Segments,
         ant_len_um = Antennule.Length.µm,
         ant_seg = Antennule.Segments,
         claw_len_um = Postabdominal.Claw.Length) %>% 
  select(LakeName, IDed.by, ID.Date, Remain.Number, Remain.Type, Taxa, car_len_um, muc_len_um, muc_seg, ant_len_um, ant_seg, claw_len_um, Notes) %>% 
  #calculate the mucro divided by the carapace - useful to filter out mucros that are longer than carapace which is impossible
  mutate(m_div_c = muc_len_um / car_len_um) %>% 
  #make the lake name the same for all 3 lake of the woods sites
  mutate(LakeName = case_when(
    LakeName == "Low BT3" | LakeName == "LOW BT4" | LakeName == "LOW Muskey" ~ "Lake of the Woods",
    TRUE ~ LakeName
  )) %>% 
  #format dates properly (with AI help for how to do this easily)
  mutate(ID.Date = as.Date(sub("/(\\d{2})$", "/20\\1", ID.Date), format = "%m/%d/%Y"))


#test for measurements that may be assigned to the wrong structure/taxa
check <- mes_data_rename %>% 
  filter((!is.na(car_len_um) & Remain.Type != "Carapace" & Remain.Type != "Ephippium") |
         (!is.na(muc_len_um) & ((Remain.Type != "Carapace" & Remain.Type != "Ephippium") | Taxa != "Bosmina longirostris")) |
         (!is.na(muc_seg) & ((Remain.Type != "Carapace" & Remain.Type != "Ephippium") | Taxa != "Bosmina longirostris")) |
         (!is.na(ant_len_um) & ((Remain.Type != "Headshield" & Remain.Type != "Antennal Segment") | (Taxa != "Bosmina longirostris" & Taxa != "Eubosmina coregoni" & Taxa != "Bosminid"))) |
         (!is.na(ant_seg) & ((Remain.Type != "Headshield" & Remain.Type != "Antennal Segment") | (Taxa != "Bosmina longirostris" & Taxa != "Eubosmina coregoni" & Taxa != "Bosminid"))) |
         (!is.na(claw_len_um) & (Remain.Type != "Postabdominal Claw" | (Taxa != "Daphnia longispina complex" & Taxa != "Daphnia pulex complex" & Taxa != "Daphnia sp." & Taxa != "Ceriodaphnia sp.")))
         )
    
    
#put some measurements in the correct place because they are in the wrong column
#Owasso_1_235 mucro length was in the antennule length column 
#Medicine_1_74 has carapace AND antennule measurements, based on remain type and the fact that a headshield in the same sample has the same ant measurements, just deleting the ant measurements
mes_data_rename_corrected <- mes_data_rename %>% 
  mutate(muc_len_um = case_when(Remain.Number == "Owasso_1_235" ~ 45,
         TRUE ~ muc_len_um)) %>% 
  mutate(ant_len_um = case_when(Remain.Number == "Owasso_1_235" ~ NA,
                                 Remain.Number == "Medicine_1_74" ~ NA,
                                 TRUE ~ ant_len_um)) %>% 
  mutate(ant_seg = case_when(Remain.Number == "Medicine_1_74" ~ NA,
                                 TRUE ~ ant_seg))
    


#quick plot of antennule lengths vs. segments for bosmina AND eubosmina
#first isolate the data you want to plot and put it in order so eubosmina draws on top of the other points in the plot
plot_data <- mes_data_rename_corrected %>% 
  filter(!is.na(ant_len_um) & !is.na(ant_seg) & ant_seg < 100 & (Taxa == "Bosminid" | Taxa == "Bosmina longirostris" | Taxa == "Eubosmina coregoni")) %>% 
  mutate(Taxa = factor(Taxa, levels = c("Bosminid", "Bosmina longirostris", "Eubosmina coregoni"))) %>% 
  arrange(Taxa)


  
ant_len_seg_all_bosminids <- ggplot(data = plot_data, aes(x = ant_len_um, y = ant_seg, color = Taxa))+
  geom_point(alpha = 0.8)+
  #geom_smooth(method = "lm")+
  theme_classic()+
  scale_color_manual(values = c("gray", "mediumpurple", "darkorange"))
ant_len_seg_all_bosminids
#ggsave(filename = "Antennule_length_v_segments_ALL_BOSMINIDS.png", plot = ant_len_seg_all_bosminids, width = 10, height = 6, units = "in", dpi = 600)

ant_len_seg_all_bosminids_bylake <- ggplot(data = plot_data, aes(x = ant_len_um, y = ant_seg, color = Taxa))+
  geom_point(alpha = 0.8)+
  #geom_smooth(method = "lm")+
  theme_classic()+
  facet_wrap(vars(LakeName))+
  scale_color_manual(values = c("gray", "mediumpurple", "darkorange"))
ant_len_seg_all_bosminids_bylake
#ggsave(filename = "Ant_length_v_segments_by_lake_ALL_BOSMINIDS.png", plot = ant_len_seg_all_bosminids_bylake, width = 13, height = 8, units = "in", dpi = 600)

#boxplot
ant_len_all_bosminids <- ggplot(data = plot_data, aes(y = ant_len_um, x = Taxa, color = Taxa))+
  geom_boxplot()+
  #geom_smooth(method = "lm")+
  theme_classic()+
  scale_color_manual(values = c("gray", "mediumpurple", "darkorange"))
ant_len_all_bosminids
#ggsave(filename = "Antennule_length_boxplot_ALL_BOSMINIDS.png", plot = ant_len_all_bosminids, width = 10, height = 6, units = "in", dpi = 600)


#look at ID over time, for each group separately and excluding "Bosminid"
ant_len_time <- ggplot(data = subset(plot_data, Taxa != "Bosminid"), aes(x = ant_len_um, y = ant_seg, color = ID.Date))+
  geom_point(alpha = 0.8)+
  #geom_smooth(method = "lm")+
  theme_classic()+
  facet_wrap(vars(Taxa))+
  scale_color_viridis_c(trans = "date")
ant_len_time
#ggsave(filename = "Ant_length_v_segments_by_date.png", plot = ant_len_time, width = 13, height = 8, units = "in", dpi = 600)


#look at ID over time, for each lake separately, only Bosmina longirostris
ant_len_time_bosONLY <- ggplot(data = subset(plot_data, Taxa == "Bosmina longirostris"), aes(x = ant_len_um, y = ant_seg, color = ID.Date))+
  geom_point(alpha = 0.8)+
  #geom_smooth(method = "lm")+
  theme_classic()+
  facet_wrap(vars(LakeName))+
  scale_color_viridis_c(trans = "date")
ant_len_time_bosONLY
#ggsave(filename = "Ant_length_v_segments_by_date_lake_BOSonly.png", plot = ant_len_time_bosONLY, width = 13, height = 8, units = "in", dpi = 600)




#pivot longer
mes_data_long <- mes_data_rename_corrected %>% 
  pivot_longer(cols = c(car_len_um, muc_len_um, muc_seg, ant_len_um, ant_seg, claw_len_um, m_div_c), names_to = "Structure", values_to = "Measurement") %>% 
  filter(!is.na(Measurement))





#Which measurements can we use?---------
#WE CAN ONLY USE MEASUREMENTS WHERE WE HAVE DATA FOR ALL LAKES:
#what do we have data from all lakes for:
lake_count_by_structure_taxa <- mes_data_long %>% 
  group_by(Structure, Taxa) %>% 
  summarize(lake_count = length(unique(LakeName)),
            .groups = "drop")
#37 total lakes
#data for all lakes for all Bosmina longirostris metrics
#All but Sand Point and Namakan for chydorus brevilabris
#Will lose anything called "Bosminid" but that's ok because we can't be sure which species of bosminid it is
#Focus on these measurements, ignore all the others

#isolate these measurements we will actually use
mes_long_complete <- mes_data_long %>% 
  filter(Taxa == "Bosmina longirostris" | Taxa == "Chydorus brevilabris") %>% 
  #rename carapace length structure names to ID which species by the structure name
  mutate(Structure = case_when(
    Taxa == "Bosmina longirostris" & Structure == "car_len_um" ~ "bos_car_len_um",
    Taxa == "Chydorus brevilabris" & Structure == "car_len_um" ~ "chy_car_len_um",
    TRUE ~ Structure
  ))

#make boxplots of these - don't save this one because it is before corrections!
length_boxplots <- ggplot(data = mes_long_complete, aes(x = LakeName, y = Measurement))+
  geom_boxplot()+
  facet_wrap(vars(Structure), scales = "free")+
  theme_classic()+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
length_boxplots




#QAQC----

#histograms of each structure to look for outliers
ggplot(data = mes_long_complete, aes(x = Measurement, fill = IDed.by))+
  facet_wrap(vars(Structure), scales = "free")+
  geom_histogram()+
  theme_classic()

#histograms of each structure by lake
hist_by_lake <- list()

for (i in unique(mes_long_complete$Structure)){
  plot_data <- mes_long_complete %>% 
    filter(Structure == i)
  
  hist_by_lake[[i]] <- ggplot(data = plot_data, aes(x = Measurement, fill = IDed.by))+
    facet_wrap(vars(LakeName))+
    geom_histogram()+
    theme_classic()+
    labs(title = i)
}

#are there any mucros that are recorded as longer than carapaces? - not possible
MC_test <- mes_long_complete %>%
  pivot_wider(names_from = Structure, values_from = Measurement) %>% 
  filter(muc_len_um > bos_car_len_um)
#this lines up with the fact these are the only ones with an m_div_c greater than 1 - should have just checked for that


#problems:
#definitely need to fix
  #Josephine_1_231 both mucro length and segment count listed as 33 - change segment count to NA
  #Silver_1_38 carap length = 43 and mucro length = 319 - need to switch there
  #silver_1_65 the mucro is so much shorter than the carapace and there's a note saying not sure if its actually a mucro - delete this one
  #Leech_1_47, Leech_1_157, and Silver_1_38 have mucros longer than carapaces - just switch these measurements and they make sense

#maybe fix depending on outlier analysis
  #There are 6 Leech mucros that are VERY long, some as long or longer than carapace length... may be a case of selecting wrong objective lens in microscope software

#Make changes that need to happen for sure:
mes_long_complete_rev <- mes_long_complete %>% 
  mutate(Measurement = case_when(
      Remain.Number == "Josephine_1_231" & Structure  ==  "muc_seg" ~ NA,
      Remain.Number == "Silver_1_65" & Structure  ==  "muc_seg" ~ NA,
      Remain.Number == "Silver_1_65" & Structure  ==  "muc_len_um" ~ NA,
      Remain.Number == "Silver_1_38" & Structure  ==  "muc_len_um" ~ 43,
      Remain.Number == "Silver_1_38" & Structure  ==  "bos_car_len_um" ~ 319,
      Remain.Number == "Leech_1_47" & Structure  ==  "muc_len_um" ~ 41,
      Remain.Number == "Leech_1_47" & Structure  ==  "bos_car_len_um" ~ 71,
      Remain.Number == "Leech_1_157" & Structure  ==  "muc_len_um" ~ 92,
      Remain.Number == "Leech_1_157" & Structure  ==  "bos_car_len_um" ~ 179,
      #also need to fix the m_div_c calculated from these
      Remain.Number == "Silver_1_38" & Structure  ==  "m_div_c" ~ 43/319,
      Remain.Number == "Silver_1_65" & Structure  ==  "m_div_c" ~ NA,
      Remain.Number == "Leech_1_47" & Structure  ==  "m_div_c" ~ 41/71,
      Remain.Number == "Leech_1_157" & Structure  ==  "m_div_c" ~ 92/179,
      TRUE ~ Measurement),
  ) %>% 
  #remove the NA values I just created
  filter(!is.na(Measurement))


#histograms of each structure to look for outliers
ggplot(data = mes_long_complete_rev, aes(x = Measurement, fill = IDed.by))+
  facet_wrap(vars(Structure), scales = "free")+
  geom_histogram()+
  theme_classic()
#looking better


#to be considered an outlier, it has to be outside the 1.5IQR limits for the data across all lakes AND outside the lake-specific 1.5IQR
#this would let a skewed or generally large/small lake-specific distribution "save" points that are not odd for that specific lake
#Then individually look at each one designated to drop because Adam said to be careful and only drop things that are truly outrageous and MUST be measurement errors - generally err on the side of keep things in
#EXCEPT - using general (all lakes combined) 1.5 IQR cutoff (192.5 um) for all antennule lengths - we spent a lot of time considering this and decided longer than this is an ID mistake

#calculate interquartile ranges by structure across all lakes
n <- length(unique(mes_long_complete_rev$Structure))

IQR_by_structure <- data.frame(
  Structure = character(n),
  Q1.general = numeric(n),
  Q3.general = numeric(n),
  IQR.general = numeric(n),
  lower_limit.general = numeric(n),
  upper_limit.general = numeric(n)
)

j <- 1

for (i in unique(mes_long_complete_rev$Structure)){
  #isolate structure
  IQR_data <- mes_long_complete_rev %>% 
    filter(Structure == i)
  
  #calculations
  Q1 <- quantile(IQR_data$Measurement, probs = 0.25, na.rm = TRUE)
  Q3 <- quantile(IQR_data$Measurement, probs = 0.75, na.rm = TRUE)
  IQR <- Q3-Q1
  lower <- Q1 - (1.5*IQR)
  upper <- Q3 + (1.5*IQR)
  
  #fill in data frame
    IQR_by_structure$Structure[j] <- i
    IQR_by_structure$Q1.general[j] <- Q1
    IQR_by_structure$Q3.general[j] <- Q3
    IQR_by_structure$IQR.general[j] <- IQR
    IQR_by_structure$lower_limit.general[j] <- lower
    IQR_by_structure$upper_limit.general[j] <- upper
  
  j <- j+1

}

#calculate interquartile ranges by structure by lake
n <- length(unique(mes_long_complete_rev$Structure)) * length(unique(mes_long_complete_rev$LakeName))

IQR_by_structure_lake <- data.frame(
  LakeName = character(n),
  Structure = character(n),
  Q1.lake = numeric(n),
  Q3.lake = numeric(n),
  IQR.lake = numeric(n),
  lower_limit.lake = numeric(n),
  upper_limit.lake = numeric(n)
)

j <- 1

for (k in unique(mes_long_complete_rev$LakeName)){
  
  IQR_lake <- mes_long_complete_rev %>%
    filter(LakeName == k)
  
  for (i in unique(IQR_lake$Structure)){
    #isolate structure
    IQR_data <- IQR_lake %>%
      filter(Structure == i)
    
    #calculations
    Q1 <- quantile(IQR_data$Measurement, probs = 0.25, na.rm = TRUE)
    Q3 <- quantile(IQR_data$Measurement, probs = 0.75, na.rm = TRUE)
    IQR <- Q3-Q1
    lower <- Q1 - (1.5*IQR)
    upper <- Q3 + (1.5*IQR)
    
    #fill in data frame
    IQR_by_structure_lake$LakeName[j] <- k
    IQR_by_structure_lake$Structure[j] <- i
    IQR_by_structure_lake$Q1.lake[j] <- Q1
    IQR_by_structure_lake$Q3.lake[j] <- Q3
    IQR_by_structure_lake$IQR.lake[j] <- IQR
    IQR_by_structure_lake$lower_limit.lake[j] <- lower
    IQR_by_structure_lake$upper_limit.lake[j] <- upper
    
    j <- j+1
    
  }
}

#join these calculations to the measurement data and create a categorical metric for dropping or not
mes_long_complete_rev_IQR_temp <- left_join(mes_long_complete_rev, IQR_by_structure, by = "Structure") %>% 
  mutate(drop.general = ifelse(Measurement < upper_limit.general & Measurement > lower_limit.general, "no", "yes"))

mes_long_complete_rev_IQR <- left_join(mes_long_complete_rev_IQR_temp, IQR_by_structure_lake, by = c("LakeName", "Structure")) %>%
  mutate(drop.lake = ifelse(Measurement < upper_limit.lake & Measurement > lower_limit.lake, "no", "yes")) %>% 
  mutate(drop.both = case_when(
    drop.lake == "yes" & drop.general == "yes" ~ "yes",
    drop.lake == "yes" & drop.general == "no" ~ "lake only",
    drop.lake == "no" & drop.general == "yes" ~ "gen only",
    drop.lake == "no" & drop.general == "no" ~ "no")
  )
    
#plot this and color by the drop type
ggplot(data = mes_long_complete_rev_IQR, aes(x = Measurement, fill = drop.both))+
  facet_wrap(vars(Structure), scales = "free")+
  geom_histogram()+
  geom_vline(aes(xintercept = Q1.general), color = "blue")+
  geom_vline(aes(xintercept = Q3.general), color = "blue")+
  geom_vline(aes(xintercept = upper_limit.general), color = "red")+
  geom_vline(aes(xintercept = lower_limit.general), color = "red")+
  theme_classic()

#histograms of each structure by lake
hist_by_lake2 <- list()

for (i in unique(mes_long_complete_rev_IQR$Structure)){
  plot_data <- mes_long_complete_rev_IQR %>% 
    filter(Structure == i)
  
  hist_by_lake2[[i]] <- ggplot(data = plot_data, aes(x = Measurement, fill = drop.both))+
    facet_wrap(vars(LakeName))+
    geom_histogram()+
    theme_classic()+
    geom_vline(aes(xintercept = Q1.general), color = "blue")+
    geom_vline(aes(xintercept = Q3.general), color = "blue")+
    geom_vline(aes(xintercept = upper_limit.general), color = "red")+
    geom_vline(aes(xintercept = lower_limit.general), color = "red")+
    geom_vline(aes(xintercept = Q1.lake), color = "purple")+
    geom_vline(aes(xintercept = Q3.lake), color = "purple")+
    geom_vline(aes(xintercept = upper_limit.lake), color = "orange")+
    geom_vline(aes(xintercept = lower_limit.lake), color = "orange")+
    labs(title = i)
}


#great, now go through the ones it wants to drop and make sure it looks really far away from the rest of the data

#manually reassign where needed:
#changing them most back to don't drop because nothing was super egregious and no doubt it was wrong, there are some outliers but they are plausible so leaving them in
mes_long_complete_rev_IQR2 <- mes_long_complete_rev_IQR %>% 
  mutate(drop.final = case_when(
  Structure == "chy_car_len_um" ~ "no", #all chydorid carapaces okay
  Structure == "bos_car_len_um" ~ "no", #all bosminid carapaces okay
  Structure == "muc_len_um" & LakeName != "Leech" & LakeName != "Josephine" ~ "no", #The leech and josephine mucros have to be a mistake, but for other lakes they are close enough to leave
  Structure == "ant_len_um" & drop.general == "yes" ~ "yes", #using general (all lakes combined) 1.5 IQR cutoff (192.5 um) for all antennule lengths - we spent a lot of time considering this and decided longer than this is an ID mistake
  Structure == "ant_seg" ~ "no", #nothing outrageous here  
  TRUE ~ drop.both))
#note: no mucro segments flagged, not going to revise the flagged m_div_c ratios
#make sure to flag the mucro/carapace ratios for the mucro lengths we are dropping
#also make sure to flag the mucro lengths and carapace lengths (not mucro segments becuase that shouldn't be affected by a measurement mistake) for the mucro/carapace ratios we are dropping
#and the ant segment counts of the same structures as the ant lengths we are dropping because they are likely misIDed Eubosmina
#get a list of those remain numbers, separated by type to target what other measurements need to be dropped
muc_drop <- mes_long_complete_rev_IQR2 %>% 
  filter(drop.final == "yes" & Structure == "muc_len_um") %>% 
  distinct(Remain.Number)
ant_drop <- mes_long_complete_rev_IQR2 %>% 
  filter(drop.final == "yes" & Structure == "ant_len_um") %>% 
  distinct(Remain.Number)
#get another list specific to the mucro-carapace ratios to target carapaces to drop
MCdrop <- mes_long_complete_rev_IQR2 %>% 
  filter(drop.final == "yes" & Structure == "m_div_c") %>% 
  distinct(Remain.Number)
#apply to the carapace/mucro ratios, mucro measurements, and ant segments
mes_long_complete_rev_IQR3 <- mes_long_complete_rev_IQR2 %>% 
  mutate(drop.final = case_when(
  Structure == "m_div_c" & Remain.Number %in% muc_drop$Remain.Number ~ "yes",
  Structure == "ant_seg" & Remain.Number %in% ant_drop$Remain.Number ~ "yes",
  Structure == "muc_len_um" & Remain.Number %in% MCdrop$Remain.Number ~ "yes",
  Structure == "bos_car_len_um" & Remain.Number %in% MCdrop$Remain.Number ~ "yes",
  TRUE ~ drop.final))
#went through this by hand and made sure it did exactly what I wanted - it did

#notes on dropping Leech and Josephine long mucros: - 
#dividing those measurements by 2 puts them in exactly the range of the rest of the mucro measurements for their lake, which suggests the incorrect objective was selected (eg. 40x instead of 20x)
#they are also all in similar remain number range so it happened consecutively

#notes on dropping long antennules
#They were comfortably in the range of Eubosmina antennule length, most of them happened early in the ID process when we were learning, and they only appear in lakes that also have Eubosmina in them

#notes on long mucros
#the ones where I have notes like "yes, the mucro is really that long" only had ratios of ~0.3... so longer than that is probably a mistake
#the general 1.5 IQR limit is 0.4, and the lakes with a lake-specific 1.5 IQR limit I remember having long mucros
#going to just let the process filter these out and trust that
#also going to drop the mucro measurements and carapace measurements associated with improbable M:C ratios (don't know which is the mistake)
#but not dropping assoicated mucro segment counts because a length measurement error should not affect that

#drop the measurements where needed, get rid of all the extra columns
mes_data_long_clean <- mes_long_complete_rev_IQR3 %>% 
  filter(drop.final != "yes") %>% 
  select(LakeName, IDed.by, Remain.Number, Remain.Type, Taxa, Notes, Structure, Measurement)

#pivot wider for where that's useful
mes_data_wide_clean <- mes_data_long_clean %>% 
  pivot_wider(names_from = Structure, values_from = Measurement)

#double check we only have carapace/mucro ratios where we have nonNA carapace and mucro measurements
test <- mes_data_wide_clean %>% 
  filter(!is.na(m_div_c) & (is.na(bos_car_len_um) | is.na(muc_len_um)))
#good

#remove all the datasets getting up to this point and just keep cleaned data
rm(test, IQR_by_structure, hist_by_lake, hist_by_lake2, IQR_by_structure_lake, IQR_data, IQR_lake, mes_data, mes_data_long, mes_data_rename, mes_data_rename_corrected, lake_count_by_structure_taxa,
   mes_long_complete, mes_long_complete_rev, mes_long_complete_rev_IQR, mes_long_complete_rev_IQR2, mes_long_complete_rev_IQR3, 
   mes_long_complete_rev_IQR_temp, muc_drop, ant_drop, MCdrop, plot_data, i, IQR, j, k, lower, upper, n, Q1, Q3)


#Exploratory plots and correlations------------------------

#make new boxplots with the cleaned data - save this one!
length_boxplots_no_ouliers <- ggplot(data = mes_data_long_clean, aes(x = LakeName, y = Measurement))+
  geom_boxplot()+
  facet_wrap(vars(Structure), scales = "free")+
  theme_classic()+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
length_boxplots_no_ouliers 
#ggsave(filename = "Structure_Length_Boxplots_postQAQC.png", plot = length_boxplots_no_outliers, width = 12, height = 8, units = "in", dpi = 600)


length_boxplots_no_ouliers_lakesgrouped <- ggplot(data = mes_data_long_clean, aes(x = Structure, y = Measurement))+
  geom_boxplot()+
  theme_classic()+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
length_boxplots_no_ouliers_lakesgrouped 


#try plotting length vs segments for antennules and mucros
mucro_len_seg <- ggplot(data = mes_data_wide_clean, aes(x = muc_len_um, y = muc_seg))+
  geom_point()+
  geom_smooth(method = "lm")+
  theme_classic()
mucro_len_seg
#there is a relationship between mucro length and segments but so much variation it would be hard to use/predict
#how correlated are they?
cor(mes_data_wide_clean$muc_len_um, mes_data_wide_clean$muc_seg, use = "complete.obs")
#cor = 0.78 - so they are correlated, might be confounding and should choose one
#what would the R2 be for a linear model (how much variation in segments does the length explain?)
mucro_lm <- lm(muc_seg ~ muc_len_um, data = mes_data_wide_clean)
summary(mucro_lm)
#R2 = 0.61 - so explains quite a bit of variation too
#save plot
#ggsave(filename = "Mucro_length_v_segments.png", plot = mucro_len_seg, width = 8, height = 6, units = "in", dpi = 600)


#model and plot mucros by lake
mucro_len_seg_lake <- ggplot(data = mes_data_wide_clean, aes(x = muc_len_um, y = muc_seg))+
  geom_point()+
  facet_wrap(vars(LakeName))+
  geom_smooth(method = "lm")+
  theme_classic()
mucro_len_seg_lake
#ggsave(filename = "Mucro_length_v_segments_by_lake.png", plot = mucro_len_seg_lake, width = 12, height = 8, units = "in", dpi = 600)
mucro_lm_lake <- lm(muc_seg ~ muc_len_um * LakeName, data = mes_data_wide_clean)
summary(mucro_lm_lake)
#adjusted R2 = 0.67 - slight improvement but not much


#antennules
ant_len_seg <- ggplot(data = subset(mes_data_wide_clean, !is.na(ant_len_um) & !is.na(ant_seg)), aes(x = ant_len_um, y = ant_seg))+
  geom_point()+
  geom_smooth(method = "lm")+
  theme_classic()
ant_len_seg
#gets to a point where longer antennules don't have have more segments
#outliers definitely pull the bosmina line - I wonder if this is an ID issue for the super long bos ants?
#how correlated are they?
cor(mes_data_wide_clean$ant_len_um, mes_data_wide_clean$ant_seg, use = "complete.obs")
#cor = 0.73 - so they are correlated, might be confounding and should choose one
ant_lm <- lm(ant_seg ~ ant_len_um, data = mes_data_wide_clean)
summary(ant_lm)
#R2 = 0.53 - so explains not a ton of variation
#save plot
#ggsave(filename = "Antennule_length_v_segments.png", plot = ant_len_seg, width = 8, height = 6, units = "in", dpi = 600)


#model and plot ants by lake
ant_len_seg_lake <- ggplot(data = subset(mes_data_wide_clean, !is.na(ant_len_um) & !is.na(ant_seg)), aes(x = ant_len_um, y = ant_seg))+
  geom_point()+
  geom_smooth(method = "lm")+
  facet_wrap(vars(LakeName))+
  theme_classic()
ant_len_seg_lake
#ggsave(filename = "Ant_length_v_segments_by_lake.png", plot = ant_len_seg_lake, width = 12, height = 8, units = "in", dpi = 600)
ant_lm_lake <- lm(ant_seg ~ ant_len_um * LakeName, data = mes_data_wide_clean)
summary(ant_lm_lake)
#adjusted R2 = 0.63








#Means + top 25% means by structure----
#do some basic calculations for each measured structure
#top 25% (75th percentile and above) accounts for the fact that they shed while they grow, so looks at how big they can get

mean_strucutre <- mes_data_long_clean %>% 
  group_by(LakeName, Structure) %>% 
  summarize(
    mean = mean(Measurement, na.rm = TRUE),
    mean_n = n(),
    .groups = "drop"
  )

top25_mean_structure <- mes_data_long_clean %>% 
  group_by(LakeName, Structure) %>% 
  summarize(
    #calculate value of 75th percentile
    q75 = quantile(Measurement, probs = 0.75),
    top25_mean = mean(Measurement[Measurement >= q75]),
    top25_mean_n = sum(Measurement >= q75),
    .groups = "drop"
  )

lake_structure_means <- full_join(mean_strucutre, top25_mean_structure, by = c("LakeName", "Structure"))

#how much does it vary by lake?
ggplot(data = lake_structure_means, aes(x = LakeName, y = mean))+
  geom_col()+
  geom_text(aes(label = mean_n), vjust = -0.5, size = 3.5)+
  facet_wrap(vars(Structure), scales = "free")+
  labs(title = "Mean")+
  theme_classic()+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
#really the same info that is in the boxplot above

#top25 will be different
ggplot(data = lake_structure_means, aes(x = LakeName, y = top25_mean))+
  geom_col()+
  geom_text(aes(label = top25_mean_n), vjust = -0.5, size = 3.5)+
  facet_wrap(vars(Structure), scales = "free")+
  labs(title = "Top 25% Mean")+
  theme_classic()+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#compare mean to top_25 mean
mean_v_quart_mean <- ggplot(data = lake_structure_means, aes(x = mean, y = top25_mean))+
  geom_point()+
  facet_wrap(vars(Structure), scales = "free")+
  labs(title = "Mean vs. Top 25% Mean with 1:1 reference line")+
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "red")+ #1:1 line for reference
  geom_smooth(method = "lm")+
  theme_classic()
mean_v_quart_mean
#this is pretty linear actually
#ggsave(filename = "Measurement_mean_v_75thQuart_mean.png", plot = mean_v_quart_mean, width = 12, height = 8, units = "in", dpi = 600)


#format the structure length means in a way that makes sense to join other metrics too
#used AI to help me make this complicated pivot code, then double checked it worked as intended
metrics1 <- lake_structure_means %>% 
  select(-q75) %>% 
  rename_with(~ paste0(.x, "_value"), c(mean, top25_mean)) %>% 
  pivot_longer(cols = starts_with(c("mean", "top25_mean")), names_to = c("metric", ".value"), names_pattern = "^(.*)_(value|n)$")


#SAMPLE SIZES-------------

#make a plot of how much data we have (Korosi et al. 2013 suggest at least 35 per interval)
n_plots <- ggplot(data = lake_structure_means, aes(x = LakeName, y = mean_n))+
  geom_col()+
  facet_wrap(vars(Structure))+
  labs(y = "Sample Size")+
  theme_classic()+
  geom_hline(yintercept = 35, color = "red")+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
n_plots
#ggsave(filename = "Structure_Length_Sample_Sizes.png", plot = n_plots, width = 12, height = 8, units = "in", dpi = 600)




#Bosmina mucro manipulations-----------------------------------------

#a little exploration of mucro and carapace length relationships

#scale carapace length
mes_data_wide_clean$bos_car_len_um_scale <- as.numeric(scale(mes_data_wide_clean$bos_car_len_um))

#first regress mucro length on carapace length and get a correlation
cor(mes_data_wide_clean$bos_car_len_um_scale, mes_data_wide_clean$muc_len_um, use = "complete.obs")
#correlation = 0.37 - so not that correlated
mucro_lm <- lm(muc_len_um ~ bos_car_len_um_scale, data = mes_data_wide_clean)
summary(mucro_lm)
#R2 = 0.13 - very little variation explained

#also visualize
mucro_carap <- ggplot(data = mes_data_wide_clean, aes(x = bos_car_len_um, y = muc_len_um))+
  geom_point()+
  geom_smooth(method = "lm")+
  theme_classic()
mucro_carap
#ggsave(filename = "Carapace_v_mucro_length.png", plot = mucro_carap, width = 12, height = 8, units = "in", dpi = 600)

#try this again by lake
mucro_lm_lake <- lm(muc_len_um ~ bos_car_len_um_scale + LakeName, data = mes_data_wide_clean)
summary(mucro_lm_lake)
#R2 = 0.58
#so relationships within a lake are more similar that lumping them all

#let lake interact with carapace length
mucro_lm_lake_fixed_interaction <- lm(muc_len_um ~ bos_car_len_um_scale * LakeName, data = mes_data_wide_clean)
summary(mucro_lm_lake_fixed_interaction)
#adjusted R2 = 0.59 - only a modest improvement
#so biggest difference is in intercepts, not slopes


#do this with a random intercept structure by lake
mucro_lm_lake_rand_int <- lmer(muc_len_um ~ bos_car_len_um_scale + (1|LakeName), data = mes_data_wide_clean)
summary(mucro_lm_lake_rand_int)

#do this with a random intercept AND slope structure by lake
mucro_lm_lake_rand_int_slope <- lmer(muc_len_um ~ bos_car_len_um_scale + (1 + bos_car_len_um_scale|LakeName), data = mes_data_wide_clean)
summary(mucro_lm_lake_rand_int_slope)

#compare the three models
anova(mucro_lm_lake_rand_int_slope, mucro_lm_lake_rand_int, mucro_lm_lake_fixed_interaction, mucro_lm_lake, mucro_lm)
#okay so best model based on AIC is using lake as fixed effect but I really should have it as a random effect
#random slope and intercept best for AIC but random intercpet best for BIC
#doesn't really matter, the big thing here is including lake CONSISTENTLY RESULTS IN A HUGE IMPROVEMENT

#visualize relationship by lake
mucro_carap_lake <- ggplot(data = mes_data_wide_clean, aes(x = bos_car_len_um, y = muc_len_um, color = LakeName))+
  geom_point()+
  geom_smooth(method = "lm", se = FALSE)+ #no SE contours so I can see lines
  theme_classic()+
  theme(legend.position = "none")+
  labs(title = "B. longirostris carapace length vs. mucro length, colored by lake")
mucro_carap_lake
#ggsave(filename = "Carapace_v_mucro_length_by_lake_color.png", plot = mucro_carap_lake, width = 12, height = 8, units = "in", dpi = 600)

#again by lake but facet wrap it
mucro_carap_lake_facet <- ggplot(data = mes_data_wide_clean, aes(x = bos_car_len_um, y = muc_len_um))+
  geom_point()+
  geom_smooth(method = "lm")+ 
  facet_wrap(vars(LakeName))+
  theme_classic()+
  theme(legend.position = "none")+
  labs(title = "B. longirostris carapace length vs. mucro length")
mucro_carap_lake_facet
#ggsave(filename = "Carapace_v_mucro_length_by_lake_facet.png", plot = mucro_carap_lake_facet, width = 12, height = 8, units = "in", dpi = 600)


##ARMSTRONG et al. 2025 method -----
#"We present a simple statistical approach to  improve the use of measurements from sedimentary Bosmina spp. remains by adjusting for the confounding influence of carapace length (as a proxy for body size)."
#they mention they had two lakes where mucro lengths decreased with carapace size - two of mine also do that (Medicine and Tenmile)
#"For each sediment core, modelling mucro length as a function of carapace length and sample interval explained significantly more variation than modelling either of the predictors individually."
#"To improve visualization of temporal trends, we modelled mucro lengths and 95% confidence intervals for each sediment-core interval while holding carapace length constant."

#note that when they do this for long cores, they build a core-specific ancova model for each lake, and the categorical variable is the depth section
#does this mean I should do a separate linear model for each lake here instead of replacing depth with lakename?

#prepare my data for their code:
mdat <- mes_data_wide_clean %>% 
  rename(Mucro = muc_len_um,
         Carapace = bos_car_len_um) %>% 
  mutate(LakeName = as.factor(LakeName)) %>% 
  filter(!is.na(Mucro) & !is.na(Carapace))

#they log-transformed, I want to visualize log transforming my data:
mucro_carap_lake_facet_log <- ggplot(data = mes_data_wide_clean, aes(x = log(bos_car_len_um), y = log(muc_len_um)))+
  geom_point()+
  geom_smooth(method = "lm")+ 
  facet_wrap(vars(LakeName))+
  theme_classic()+
  theme(legend.position = "none")+
  labs(title = "B. longirostris carapace length vs. mucro length (log log transform)")
mucro_carap_lake_facet_log
#doesn't seem to make a big difference visually but probably good to stick to their methods


#use their code (slightly modified - used LakeName instead of Depth because not doing a long core and did an interaction linear model instead of ancova)

##Script written by Isaac Armstrong and Abbie Jones## 

## Packages ##

library(ggeffects) #needed for ggpredict to get marginal means

## Load-in Data ##

#Your data here should be a data frame that has columns titled "Mucro", "Depth", and "Carapace"
#with all datapoints collected for all intervals.
#Mucro and carapace data should be paired, i.e., measured on the same individual

## Modelling ##

#Grace changed this to an interaction to let each lake have it's own slope and intercept, since we are doing one model for 36 lakes and I know the slopes vary
#example was set up to do one ancova per long core, but that's not what I am doing here
mod <- lm(log(Mucro)~log(Carapace)*LakeName, data=mdat)
summary(mod) #Keep in mind we aren't necessarily looking to assess significance of terms, but to better visualize them 
#my adjusted R2 is 0.58, theirs for each core were mostly between 0.07 and 0.32 with an outlier of 0.72

#Predicting marginal means for each depth interval
m.predict <- ggpredict(mod, terms=c("LakeName")) #This uses the model above to predict mucro length for each depth with carapace size held constant.
pred.mucro <- m.predict$predicted
#what carapace length is this predicting for? 
attr(m.predict, "constant.values") 
#229 um - this is the mean across all the data and works because it is within range for all the lakes. Works fine

#Now, collates the predicted values into a data frame:
mod.pred <- as.data.frame(pred.mucro)
mod.pred$lowCI <- m.predict$conf.low #Append low 95% confidence interval.
mod.pred$highCI <- m.predict$conf.high #Append high 95% confidence interval.
mod.pred$LakeName <- m.predict$x #Append x-value (Depth).
#Mod.pred is now a data frame with marginal effect mean (modeled mucro lengths) and confidence intervals.


## OPTIONAL: The following code calculates the sample size of each interval ##

loopdat <- data.frame(LakeName=as.numeric(0), SampleSize=as.numeric(0))

for (value in unique(mdat$LakeName)) 
{
  func.data <- mdat[mdat$LakeName == value,]
  f.data.m <- nrow(func.data)
  looprow <- c(value, f.data.m)
  loopdat <- rbind(loopdat, looprow) 
}

sample.size <- as.data.frame(loopdat[-1,])

mod.pred$samplesize <- sample.size$SampleSize

mod.pred$`Sample n` <- if_else(sample.size$SampleSize >= 35, ">= 35 ","< 35") #change accordingly to what your minimum is, so you can show intervals that did not meet minimum counts.



## OPTIONAL: ploting  the data ##
#Grace modified this plot because I have separate lakes, not a long core right now


ggplot(mod.pred, aes(y = pred.mucro, x = reorder(LakeName, -pred.mucro)))+
  geom_point(aes(shape = `Sample n`), size = 3)+
  geom_errorbar(aes(ymin = lowCI, ymax = highCI), width = 0.5)+
  scale_shape_manual(values = c(1,16))+
  labs(y = "Modelled mucro length (um)", x ="Lake Name")+
  theme_classic()+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

  
#Now visualize how the data would look the standard way (just taking the means and standard deviations of raw mucro data)

#Grace using her own method to calculate means and stabdard deviations of the mucro lengths without considering carapace length
#different from what I calculated in previous sections because only using mucro lengths that have paired carapace length data to match the data that went into the model

mean_mucro_by_lake <- mdat %>% 
  group_by(LakeName) %>% 
  summarize(
    mean = mean(Mucro),
    sd = sd(Mucro),
    #calcualte 95% CIs to compare to the confidence intervals for the modeled data
    n = sum(!is.na(Mucro)),
    se = sd/sqrt(n),
    upCI_lim = mean + (1.96*se),
    lowCI_lim = mean - (1.96*se),
    .groups = "drop"
  )
  
#join to the predicted dataset
mod.pred.raw <- left_join(mod.pred, mean_mucro_by_lake, by = "LakeName")

#plot predicted and raw means together for comparison
mucro_pred_v_raw <- ggplot(mod.pred.raw, aes(x = reorder(LakeName, -pred.mucro)))+
  geom_point(aes(y = pred.mucro, shape = `Sample n`, color = "Modeled"), size = 3)+
  geom_errorbar(aes(ymin = lowCI, ymax = highCI, color = "Modeled"), width = 0.8)+
  geom_point(aes(y = mean, shape = `Sample n`, color = "Observed"), size = 3, position = position_nudge(x = -0.15))+
  geom_errorbar(aes(ymin = lowCI_lim, ymax = upCI_lim, color = "Observed"), width = 0.8, position = position_nudge(x = -0.15))+
  scale_shape_manual(values = c(1,16))+
  scale_color_manual(name = "Estimate Type", values = c("Modeled" = "black", "Observed" = "#D55E00")) +
  labs(y = "Modelled mucro length (um)", x ="Lake Name")+
  theme_classic()+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
mucro_pred_v_raw
#ggsave(filename = "Mucro_pred_v_raw.png", plot = mucro_pred_v_raw, width = 8, height = 6, units = "in", dpi = 600)

#Okay this doesn't actually give me very different results, BUT in my actual raw mean data I also have mucros that don't have paired carapace lengths
#this does make a difference for lakes where most of the mucros were either bigger or smaller than 229 um (eg. Cass, Owasso, East Verm) - so it does make a better comparison


#format the same as other metric calculations for join
mod.pred.join <- mod.pred %>% 
  mutate(Structure = "muc_len_um",
         metric = "mod_pred_carap_adjusted") %>% 
  select(LakeName, Structure, metric, pred.mucro, samplesize) %>% 
  rename(value = pred.mucro,
         n = samplesize)


#rowbind predicted value to the overall metric dataset
metrics2 <- rbind(metrics1, mod.pred.join)





##OTHER ALLOMETRY---------------------------





#COMPARE METRICS TO WALLEYE CPUE-----------------------

#read in fish data 
fish <- read.csv("Data/Input/Sed_Lake_Fish_CPUE.csv")

#select the most recent fish data year for each lake
fish.recent <- fish %>% 
  filter(lake_name != "Vermilion") %>% #this is just early data where I could not separate East/West
  group_by(lake_name) %>% 
  slice_max(order_by = year, n = 1) %>% 
  ungroup()

#rename lakes to match fish
metrics2_rename <- metrics2 %>% 
  mutate(lake_name = case_when(
    LakeName == "BearHead" ~ "Bear Head",
    LakeName == "BigCarn" ~ "Big Cormorant",
    LakeName == "VermilionE" ~ "East Vermilion",
    LakeName == "MilleLacs" ~ "Mille Lacs",
    LakeName == "RedL" ~ "Red (Lower Red)",
    LakeName == "RedU" ~ "Red (Upper Red)",
    LakeName == "SandPoint" ~ "Sand Point",
    LakeName == "Tenmile" ~ "Ten Mile",
    LakeName == "VermilionW" ~ "West Vermilion",
    LakeName == "WhiteBear" ~ "White Bear",
    LakeName == "Winni" ~ "Winnibigoshish",
    TRUE ~ LakeName
  )) %>% 
  relocate(lake_name, .after = LakeName) %>% 
  select(-LakeName)
#reformat the metrics to wide format
metrics_wide <- metrics2_rename %>% 
  mutate(full_metric = paste0(Structure, "_", metric)) %>% 
  select(-n, -Structure, -metric) %>% 
  pivot_wider(names_from = full_metric, values_from = value) 


#look at pairwise comparisons of these
mes_pairs <- ggpairs(select(metrics_wide, -lake_name))
mes_pairs
#ggsave(filename = "Measurements_Pairwise_Comparisons.png", plot = mes_pairs, width = 12, height = 12, units = "in", dpi = 600)
#there are DEFINITELY SOME correlations in here - ask Adam if I should get rid of those

#join the fish and the measurement data
mes_fish <- full_join(metrics_wide, fish.recent, by = "lake_name")



#do a multiple regression on walleye cpue
wae.lm <- lm(walleye ~ ant_len_um_mean + ant_len_um_top25_mean + ant_seg_mean + ant_seg_top25_mean + 
               bos_car_len_um_mean + bos_car_len_um_top25_mean + m_div_c_mean +  
               chy_car_len_um_mean + chy_car_len_um_top25_mean + muc_len_um_mean + muc_len_um_top25_mean + 
               muc_len_um_mod_pred_carap_adjusted + muc_seg_mean + muc_seg_top25_mean,
             data = mes_fish)
summary(wae.lm)

#just segments
wae.lm.segs <- lm(walleye ~ ant_seg_mean + ant_seg_top25_mean,
             data = mes_fish)
summary(wae.lm.segs)

#do one without the top25 means
wae.lm.means.only <- lm(walleye ~ ant_len_um_mean + ant_seg_mean + bos_car_len_um_mean + m_div_c_mean + chy_car_len_um_mean + 
                          muc_len_um_mean +  muc_len_um_mod_pred_carap_adjusted + muc_seg_mean,
                        data = mes_fish)
summary(wae.lm.means.only)

#do one with only the top25 means
wae.lm.top25 <- lm(walleye ~ ant_len_um_top25_mean + ant_seg_top25_mean + bos_car_len_um_top25_mean + 
                     chy_car_len_um_top25_mean + muc_len_um_top25_mean + muc_seg_top25_mean,
             data = mes_fish)
summary(wae.lm.top25)

#visualize - easiest way to do this will be with long format data for the metrics but wide for fish
mes_fish_long <- left_join(metrics2_rename, fish.recent, by = "lake_name") %>% 
  mutate(full_metric = paste0(Structure, "_", metric)) %>% 
  select(-n, -Structure, -metric) %>% 
  relocate(full_metric, .after = lake_name)

metrics_wae_plots <- ggplot(data = mes_fish_long, aes(x = walleye, y = value))+
  geom_point()+
  geom_smooth(method = "lm")+ 
  facet_wrap(vars(full_metric), scales = "free")+
  theme_classic()+
  theme(legend.position = "none")+
  labs(title = "Walleye CPUE vs. measurement metrics")
metrics_wae_plots
#ggsave(filename = "Metrics_v_walleye.png", plot = metrics_wae_plots, width = 12, height = 8, units = "in", dpi = 600)


#visualize and an everything lm for yellow perch
#do a multiple regression on yep cpue
metrics_yep_plots <- ggplot(data = mes_fish_long, aes(x = yellow_perch, y = value))+
  geom_point()+
  geom_smooth(method = "lm")+ 
  facet_wrap(vars(full_metric), scales = "free")+
  theme_classic()+
  theme(legend.position = "none")+
  labs(title = "Yellow Perch CPUE vs. measurement metrics")
metrics_yep_plots
#ggsave(filename = "Metrics_v_yep.png", plot = metrics_yep_plots, width = 12, height = 8, units = "in", dpi = 600)

yep.lm <- lm(yellow_perch ~ ant_len_um_mean + ant_len_um_top25_mean + ant_seg_mean + ant_seg_top25_mean + 
               bos_car_len_um_mean + bos_car_len_um_top25_mean + m_div_c_mean +  
               chy_car_len_um_mean + chy_car_len_um_top25_mean + muc_len_um_mean + muc_len_um_top25_mean + 
               muc_len_um_mod_pred_carap_adjusted + muc_seg_mean + muc_seg_top25_mean,
             data = mes_fish)
summary(yep.lm)














#OLD CODE FOR QAQC FROM BEFORE I ISOLATED JUST THE MEASUREMENTS WE CAN USE----------------
#saved here in case I want to reuse pieces of this or investigate measurements of other structures
#Never totally finished the outlier checks here because I realized it was mostly irrelevant

#histograms of each structure to look for outliers
ggplot(data = mes_data_long, aes(x = Measurement, fill = IDed.by))+
  facet_wrap(vars(Structure), scales = "free")+
  geom_histogram()+
  theme_classic()

#histograms of each structure by lake
hist_by_lake <- list()

for (i in unique(mes_data_long$Structure)){
  plot_data <- mes_data_long %>% 
    filter(Structure == i)
  
  hist_by_lake[[i]] <- ggplot(data = plot_data, aes(x = Measurement, fill = IDed.by))+
    facet_wrap(vars(LakeName), scales = "free")+
    geom_histogram()+
    theme_classic()+
    labs(title = i)
}

#problems:
#definitely need to fix
#LOWMuskty_1_42 Antennule segment = 137, ant length = 14 - need to switch these
#Tenmile_1_176 Antennule segment = 67, no ant length - move 67 to ant.length 
#Josephine_1_231 both mucro length and segment count listed as 33 - change segment count to NA
#Silver_1_38 carap length = 43 and mucro length = 319 - need to switch there
#silver_1_65 the mucro is so much shorter than the carapace and there's a note saying not sure if its actually a mucro - delete this one

#maybe fix depending on outlier analysis
#There are 6 Leech mucros that are VERY long, some as long or longer than carapace length... lets delete these because they look like outliers and all happened around the same remain number - Adele probably forgot to select correct objective in microscope software
#lets say the carapace has to be at least 1.5x times longer than the carapace to be considered actual data - there is a breakpoint in the data here, and mucro definitely can't be longer than carapace

#checked and okay
#RedL_1_069 is very large carapace but its real, Erin left a note
#other big carapaces also look okay, they are species that are known to be large
#very small carapaces are also okay, they are all small species
#claw lengths all look okay

#Make changes that need to happen for sure:
mes_data_rename_rev1 <- mes_data_rename %>% 
  mutate(ant_len_um = case_when(
    Remain.Number == "LOWMuskey_1_42" ~ 137,
    Remain.Number == "Tenmile_1_176" ~ 67,
    TRUE ~ ant_len_um),
    
    ant_seg = case_when(
      Remain.Number == "LOWMuskey_1_42" ~ 14,
      Remain.Number == "Tenmile_1_176" ~ NA,
      TRUE ~ ant_seg),
    
    muc_seg = case_when(
      Remain.Number == "Josephine_1_231" ~ NA,
      Remain.Number == "silver_1_65" ~ NA,
      TRUE ~ muc_seg),
    
    muc_len_um = case_when(
      Remain.Number == "Silver_1_38" ~ 43,
      Remain.Number == "silver_1_65" ~ NA,
      TRUE ~ muc_len_um),
    
    car_len_um = case_when(
      Remain.Number == "Silver_1_38" ~ 319,
      TRUE ~ car_len_um),
  )


#pivot longer with the corrections in it
mes_data_long_rev1 <- mes_data_rename_rev1 %>% 
  pivot_longer(cols = c(car_len_um, muc_len_um, muc_seg, ant_len_um, ant_seg, claw_len_um, carap.div.mucro), names_to = "Structure", values_to = "Measurement") %>% 
  filter(!is.na(Measurement))


#histograms of each structure to look for outliers
ggplot(data = mes_data_long_rev1, aes(x = Measurement, fill = IDed.by))+
  facet_wrap(vars(Structure), scales = "free")+
  geom_histogram()+
  theme_classic()
#looking better


#if we pull out outliers with the interquartile range method from each structure distribution
#remove points that are 1.5IQR below Q1 or 1.5IQR above Q3

#calculate interquartile ranges by structure
n <- length(unique(mes_data_long_rev1$Structure))

IQR_by_structure <- data.frame(
  Structure = character(n),
  Q1.general = numeric(n),
  Q3.general = numeric(n),
  IQR.general = numeric(n),
  lower_limit.general = numeric(n),
  upper_limit.general = numeric(n)
)

j <- 1

for (i in unique(mes_data_long_rev1$Structure)){
  #isolate structure
  IQR_data <- mes_data_long %>% 
    filter(Structure == i)
  
  #calculations
  Q1 <- quantile(IQR_data$Measurement, probs = 0.25, na.rm = TRUE)
  Q3 <- quantile(IQR_data$Measurement, probs = 0.75, na.rm = TRUE)
  IQR <- Q3-Q1
  lower <- Q1 - (1.5*IQR)
  upper <- Q3 + (1.5*IQR)
  
  #fill in data frame
  IQR_by_structure$Structure[j] <- i
  IQR_by_structure$Q1.general[j] <- Q1
  IQR_by_structure$Q3.general[j] <- Q3
  IQR_by_structure$IQR.general[j] <- IQR
  IQR_by_structure$lower_limit.general[j] <- lower
  IQR_by_structure$upper_limit.general[j] <- upper
  
  j <- j+1
  
}

#join these calculations to the measurement data and create a categorical metric for dropping or not
mes_data_long_rev1_IQR <- left_join(mes_data_long_rev1, IQR_by_structure, by = "Structure") %>% 
  mutate(drop.general = ifelse(Measurement < upper_limit.general & Measurement > lower_limit.general, "no", "yes"))

#plot with vertical lines and colors for dropping
ggplot(data = mes_data_long_rev1_IQR, aes(x = Measurement, fill = drop.general))+
  facet_wrap(vars(Structure), scales = "free")+
  geom_histogram()+
  geom_vline(aes(xintercept = Q1.general), color = "blue")+
  geom_vline(aes(xintercept = Q3.general), color = "blue")+
  geom_vline(aes(xintercept = upper_limit.general), color = "red")+
  geom_vline(aes(xintercept = lower_limit.general), color = "red")+
  theme_classic()

#histograms of each structure by lake
hist_by_lake2 <- list()

for (i in unique(mes_data_long_rev1_IQR$Structure)){
  plot_data <- mes_data_long_rev1_IQR %>% 
    filter(Structure == i)
  
  hist_by_lake2[[i]] <- ggplot(data = plot_data, aes(x = Measurement, fill = drop.general))+
    facet_wrap(vars(LakeName), scales = "free")+
    geom_histogram()+
    theme_classic()+
    geom_vline(aes(xintercept = Q1.general), color = "blue")+
    geom_vline(aes(xintercept = Q3.general), color = "blue")+
    geom_vline(aes(xintercept = upper_limit.general), color = "red")+
    geom_vline(aes(xintercept = lower_limit.general), color = "red")+
    labs(title = i)
}


#All these really need to be done by lake
#quartiles are not representative of all lakes... so telling me to drop things that are outliers on the whole but just on edge of distribution for that lake

#calculate interquartile ranges by structure by lake
n <- length(unique(mes_data_long_rev1$Structure)) * length(unique(mes_data_long_rev1$LakeName))

IQR_by_structure_lake <- data.frame(
  LakeName = character(n),
  Structure = character(n),
  Q1.lake = numeric(n),
  Q3.lake = numeric(n),
  IQR.lake = numeric(n),
  lower_limit.lake = numeric(n),
  upper_limit.lake = numeric(n)
)

j <- 1

for (k in unique(mes_data_long_rev1$LakeName)){
  
  IQR_lake <- mes_data_long_rev1 %>%
    filter(LakeName == k)
  
  for (i in unique(IQR_lake$Structure)){
    #isolate structure
    IQR_data <- IQR_lake %>%
      filter(Structure == i)
    
    #calculations
    Q1 <- quantile(IQR_data$Measurement, probs = 0.25, na.rm = TRUE)
    Q3 <- quantile(IQR_data$Measurement, probs = 0.75, na.rm = TRUE)
    IQR <- Q3-Q1
    lower <- Q1 - (1.5*IQR)
    upper <- Q3 + (1.5*IQR)
    
    #fill in data frame
    IQR_by_structure_lake$LakeName[j] <- k
    IQR_by_structure_lake$Structure[j] <- i
    IQR_by_structure_lake$Q1.lake[j] <- Q1
    IQR_by_structure_lake$Q3.lake[j] <- Q3
    IQR_by_structure_lake$IQR.lake[j] <- IQR
    IQR_by_structure_lake$lower_limit.lake[j] <- lower
    IQR_by_structure_lake$upper_limit.lake[j] <- upper
    
    j <- j+1
    
  }
}


#join these calculations to the measurement data and create a categorical metric for dropping or not
mes_data_long_rev1_IQR_lake <- left_join(mes_data_long_rev1, IQR_by_structure_lake, by = c("LakeName", "Structure")) %>%
  mutate(drop.lake = ifelse(Measurement < upper_limit.lake & Measurement > lower_limit.lake, "no", "yes"))

#plot with vertical lines and colors for dropping - this is uninterpretable with all the different quartiles
ggplot(data = mes_data_long_rev1_IQR_lake, aes(x = Measurement, fill = drop.lake))+
  facet_wrap(vars(Structure), scales = "free")+
  geom_histogram()+
  geom_vline(aes(xintercept = Q1.lake), color = "blue")+
  geom_vline(aes(xintercept = Q3.lake), color = "blue")+
  geom_vline(aes(xintercept = upper_limit.lake), color = "red")+
  geom_vline(aes(xintercept = lower_limit.lake), color = "red")+
  theme_classic()

#histograms of each structure by lake
hist_by_lake3 <- list()

for (i in unique(mes_data_long_rev1_IQR_lake$Structure)){
  plot_data <- mes_data_long_rev1_IQR_lake %>%
    filter(Structure == i)
  
  hist_by_lake3[[i]] <- ggplot(data = plot_data, aes(x = Measurement, fill = drop.lake))+
    facet_wrap(vars(LakeName), scales = "free")+
    geom_histogram()+
    theme_classic()+
    geom_vline(aes(xintercept = Q1.lake), color = "blue")+
    geom_vline(aes(xintercept = Q3.lake), color = "blue")+
    geom_vline(aes(xintercept = upper_limit.lake), color = "red")+
    geom_vline(aes(xintercept = lower_limit.lake), color = "red")+
    labs(title = i)
}


#okay actually now doing this I feel like it's too restrictive
#telling me to drop too much, maybe including species would make it make more sense but doesn't feel necessary and hard to deal with rare species because not enough data
#I know from counting there are really big and really small remains in the samples, and I'm targeting measurement error, not the true biological outliers
#Therefore, I am looking to filter out the biological impossibilities, so going back to the aggregated cutoffs
#I will hand-evaluate each one to make sure it's not a large species or a skewed but plausible distribution for a specific lake that should actually be kept, also checking notes

#HERE'S AN IDEA:
#to be considered an outlier, it has to be outside the 1.5IQR limits for the data across all lakes AND outside the lake-specific 1.5IQR
#this would let a skewed or generally large/small lake-specific distribution "save" points that are not odd for that specific lake
#Then individually look at each one designated to drop because Adam said to be careful and only drop things that are truly outrageous and MUST be measurement errors - generally err on the side of keep things in

#combine the info on both ranges together
mes_data_long_rev1_IQR_all <- left_join(mes_data_long_rev1_IQR, IQR_by_structure_lake, by = c("LakeName", "Structure"))%>%
  mutate(drop.lake = ifelse(Measurement < upper_limit.lake & Measurement > lower_limit.lake, "no", "yes")) %>% 
  mutate(drop.both = case_when(
    drop.lake == "yes" & drop.general == "yes" ~ "yes",
    drop.lake == "yes" & drop.general == "no" ~ "lake only",
    drop.lake == "no" & drop.general == "yes" ~ "gen only",
    drop.lake == "no" & drop.general == "no" ~ "no")
  )

#plot this and color by the drop type
ggplot(data = mes_data_long_rev1_IQR_all, aes(x = Measurement, fill = drop.both))+
  facet_wrap(vars(Structure), scales = "free")+
  geom_histogram()+
  geom_vline(aes(xintercept = Q1.general), color = "blue")+
  geom_vline(aes(xintercept = Q3.general), color = "blue")+
  geom_vline(aes(xintercept = upper_limit.general), color = "red")+
  geom_vline(aes(xintercept = lower_limit.general), color = "red")+
  theme_classic()

#histograms of each structure by lake
hist_by_lake4 <- list()

for (i in unique(mes_data_long_rev1_IQR_all$Structure)){
  plot_data <- mes_data_long_rev1_IQR_all %>% 
    filter(Structure == i)
  
  hist_by_lake4[[i]] <- ggplot(data = plot_data, aes(x = Measurement, fill = Taxa))+
    facet_wrap(vars(LakeName), scales = "free")+
    geom_histogram()+
    theme_classic()+
    geom_vline(aes(xintercept = Q1.general), color = "blue")+
    geom_vline(aes(xintercept = Q3.general), color = "blue")+
    geom_vline(aes(xintercept = upper_limit.general), color = "red")+
    geom_vline(aes(xintercept = lower_limit.general), color = "red")+
    geom_vline(aes(xintercept = Q1.lake), color = "purple")+
    geom_vline(aes(xintercept = Q3.lake), color = "purple")+
    geom_vline(aes(xintercept = upper_limit.lake), color = "orange")+
    geom_vline(aes(xintercept = lower_limit.lake), color = "orange")+
    labs(title = i)
}


#great, now go through the ones it wants to drop and make sure it isn't just a large, rare species and check for any notes


#a filter script to look at carapaces easier:
carap_test <- mes_data_long_rev1_IQR_all %>% 
  filter(drop.both == "yes" & Structure == "car_len_um" & (Taxa == "Chydorus brevilabris" | Taxa == "Eubosmina coregoni" | Taxa == "Bosmina longirostris"))

#manually reassign where needed:
mes_data_long_rev1_IQR_all$drop.final <- case_when(
  mes_data_long_rev1_IQR_all$Structure == "ant_len_um" ~ "no",  #don't drop any of the super long antennules - I know there are times when there were a few ants much longer than the others and none of them are outside the realm of possibility, just a skewed distribution
  mes_data_long_rev1_IQR_all$Remain.Number == "Belle_1_266" ~ "no", #just a skewed but continuous distribution at lake level
  mes_data_long_rev1_IQR_all$Structure == "muc_len_um" ~ "no", #only totally outrageous mucro lengths are in Leech - and maybe Josephine, will return to this compared to their carap lengths
  mes_data_long_rev1_IQR_all$Structure == "car_len_um" ~ "no", #I looked at all flagged carapaces and they are all plausible for their species and their lake. Nothing so obvious I feel comfortable dropping it
  mes_data_long_rev1_IQR_all$Structure == "carap.div.mucro" ~ "no", #not using the carap to mucro ratio to decide anything since the carapaces and mucros seem mostly in reasonable ranges
  TRUE ~ mes_data_long_rev1_IQR_all$drop.both)
#note: no mucro segments flagged

#drop the measurements where needed, get rid of all the extra columns
mes_data_long_clean <- mes_data_long_rev1_IQR_all %>% 
  filter(drop.final != "yes") %>% 
  filter(Structure != "carap.div.mucro") %>% 
  select(LakeName, IDed.by, Remain.Number, Remain.Type, Taxa, Notes, Structure, Measurement)
