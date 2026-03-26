installed.packages("dplyr")
library(dplyr)
installed.packages("ggplot2")
library(ggplot2)
install.packages("forcats")
library(forcats)
setwd("C:/Users/catso/OneDrive/Documents/Catherine/College/Agr 333")

#1. what is the common attribute used for merging the two datasets? Code and sppcode
u2 = read.csv("U2_2017data.csv.")
u2_data = subset(u2, DBH != "" & Code != "" & Class == "O")
#read species code data
SppCode = read.csv("Species_Codes.csv")
#merge datasets
trees_merge = merge.data.frame(u2_data, SppCode, by.x = "Code", by.y = "SppCode", all.x = TRUE)

#2. what is the value of ef? Round to the nearest whole number. EF = 4
trees = trees_merge[c("Plot", "Code", "Genus", "Common.name", "DBH", "Chojnacky_Code")]
EF = round(1/((pi*58.5^2)/43560))
trees$Expansion_Factor = EF
trees$dia_ft = as.numeric(trees$DBH)/12
trees$BA = pi*as.numeric(trees$dia_ft/2)^2
trees$BA_pa = trees$BA * trees$Expansion_Factor
trees$TPA = 1*trees$Expansion_Factor

sum_u2_TPA = aggregate(trees$TPA, by = list(trees$Plot), FUN = sum)
names(sum_u2_TPA) = c("Plot", "TPA")
sum_u2_TPA$Plot = trees$Group.1

sum_u2_BA = aggregate(trees$BA_pa, by = list(trees$Plot), FUN = sum)
names(sum_u2_BA) = c("Plot", "BA")

sum_u2 = merge(sum_u2_BA, sum_u2_TPA)

#3. which plot has the maximum basal area? E3

Bm_equa = read.csv("Biomass Equation.csv")
Bm_equa = Bm_equa[c('b0', 'b1', 'Chojnacky_Code')]

trees = merge.data.frame(trees, Bm_equa, by = "Chojnacky_Code", all.x = TRUE)
trees$biomass = exp(trees$b0 + trees $b1*log(trees$DBH*2.54))
trees = subset(trees, b0 != 0 & b1 != 0)
sum_u2_bm = aggregate(biomass ~ Plot, data = trees, sum)
sum_u2_bm$bm_pa = sum_u2_bm$biomass * unique(trees$Expansion_Factor)
sum_u2 = merge(sum_u2, sum_u2_bm, by = "Plot")

#4. which plot has the higest amount of biomass? J6

tree_cnt = trees %>% group_by(Plot, Code) %>% tally()
dom_cnt = tree_cnt %>% group_by(Plot) %>% filter(n == max(n))

#5. does dom count have the same number of rows as sum u2? If not what caused the diff?
#does not have same number of rows. Diff caused because we filtered through each plot to get the highest count.
#this means that 2 plots with diff codes can show up twice in the dom count.

tree_total = aggregate(tree_cnt$n, by = list(tree_cnt$Plot), FUN = sum)
names(tree_total) = c("Plot", "Ttl_Trees")
dom_cnt = merge(dom_cnt, tree_total, by = "Plot")
tree_cnt$Species = 1
richness = aggregate(Species ~ Plot, data = tree_cnt, FUN = sum)
names(richness) = c("Plot", "richness")

#6. what is the most abundant species at plot D5? chestnut oak

dom_cnt$rel_abd = (dom_cnt$n / dom_cnt$Ttl_Trees) * 100
dom_cnt$rel_abd = round(dom_cnt$rel_abd, 1)

#7. how many trees are there at plot A5? 24
#8. how many diff tree species are there at plot D1? 10

sum_u2 = merge(sum_u2, dom_cnt, by = "Plot")
sum_u2 = merge(sum_u2, richness, by = "Plot")
sum_u2 = merge.data.frame(sum_u2,
                           SppCode[,c('SppCode','Common.name')], by.x='Code', by.y='SppCode',
                           all.x=T)
names(sum_u2)[names(sum_u2) == "Code"] <- "Dom_species"
names(sum_u2)[names(sum_u2) == "n"] <- "Abundance"
# add tons per acre (convert biomass from kilograms per acre to tons per acre)
sum_u2$bm_tonpa = sum_u2$bm_pa/1000

#apply dominance threshold
sum_u2$Dom_species = ifelse(sum_u2$rel_abd > 50,
                             sum_u2$Dom_species, "Mixed")
sum_u2$Common.name = ifelse(sum_u2$rel_abd > 50,
                             sum_u2$Common.name, "Mixed")
sum_u2 = distinct(sum_u2)

#9. whats the dom species at plot D5? It used to be chestnut oak but now it is mixed

write.csv(sum_u2, "sum_u2.csv")

#histograms
ggplot(sum_u2, aes(TPA)) + geom_histogram() + labs(title = "TPA Distribution")
ggplot(sum_u2, aes(BA)) + geom_histogram() + labs(title = "BA Distribution")
ggplot(sum_u2, aes(biomass)) + geom_histogram() + labs(title = "Biomass Distribution")

ggplot(sum_u2[sum_u2$Common.name!='Mixed',],
       aes(fct_infreq(Common.name))) + geom_bar() + labs(title = "Dominant
Species by Plot")

#11. how many plots are dominated by sugar maple? 12 plots



