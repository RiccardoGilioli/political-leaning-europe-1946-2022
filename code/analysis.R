library(here)
library(readr)
library(data.table)
library(lubridate)
library(ggplot2)
library(gridExtra)
library(ggpubr)
library(tinytex)


#dataset about elections 
view_election0 <- read_csv(file=here("data/view_election.csv"))
view_election <- as.data.table(view_election0) #OECD countries (Germany is West Germany)
#weighted mean left_right
view_election[, tot_leaning_party := .(seats*left_right)]
view_election[, tot_leaning_election := sum(tot_leaning_party, na.rm = TRUE), by = .(election_id)]
view_election[, wAVG_leaning := .(tot_leaning_election/seats_total)]
names(view_election)
head(view_election)
#last election italy
head(view_election[election_id==1113, .(wAVG_leaning, left_right,seats, party_name, election_date)])

#add party families
view_party <- read_csv(file= here("data/view_party.csv"))
view_party <- as.data.table(view_party)
names(view_party)
view_party <- view_party[, .(party_id, country_name, party_name, state_market, liberty_authority, eu_anti_pro  )]
view_party

#merge
party_family<- merge.data.table(view_election, view_party, by.x = "party_id", 
                                by.y = "party_id", allow.cartesian = T)
#check ID mismatch
setdiff(view_election$party_id, view_party$party_id)
#no ID mismatches

#set key on election
setkey(party_family, election_id)

#weighted mean election  other indicators 

#state_market
party_family[, tot_state_market_party := .(seats*state_market)][]
party_family[, tot_state_market_election := sum(tot_state_market_party, na.rm = TRUE), by = .(election_id)][]
party_family[, wAVG_state_market := .(tot_state_market_election /seats_total)][]
names(party_family)
#delete not needed column
party_family[, c("tot_state_market_election", "tot_state_market_party", "previous_parliament_election_id", 
                 "previous_cabinet_id", "tot_leaning_party", "tot_leaning_election", "country_name.y",
                 "party_name.y"):= NULL]

#liberty_authority
party_family[, tot_liberty_authority_party := .(seats*liberty_authority)][]
party_family[, tot_liberty_authority_election := sum(tot_liberty_authority_party, na.rm = TRUE), by = .(election_id)][]
party_family[, wAVG_liberty_authority:= .(tot_liberty_authority_election/seats_total)][]
##delete not needed column
party_family[, c("tot_liberty_authority_party","tot_liberty_authority_election"):= NULL][]

#eu_anti_pro

party_family[, tot_eu_anti_pro_party := .(seats*eu_anti_pro)][]
party_family[, tot_eu_anti_pro_election := sum(tot_eu_anti_pro_party, na.rm = T), by = .(election_id)][]
party_family[, wAVG_eu_anti_pro:= .(tot_eu_anti_pro_election/seats_total)][]
##delete not needed column
names(party_family)
party_family[, c("tot_eu_anti_pro_party","tot_eu_anti_pro_election", "left_right", "state_market",
                 "liberty_authority", "eu_anti_pro", "party_name.x", "party_name_short", "vote_share"):= NULL][]

#order columns
names(party_family)
setcolorder(party_family, c("country_name_short","country_name.x", "country_id", "election_date", "election_type", "election_id",
                            "party_name_english", "party_id", "seats", "seats_total", "wAVG_leaning", "wAVG_state_market",
                            "wAVG_liberty_authority", "wAVG_eu_anti_pro"))
names(party_family)

unique_view_election <- unique(party_family, 
                                by = c("election_type", "country_name.x", "election_date", "election_id", "wAVG_leaning", 
                                       "wAVG_state_market","wAVG_liberty_authority", "wAVG_eu_anti_pro"))
unique_view_election <- unique_view_election[, c("country_name.x","election_date", "election_id","election_type", "wAVG_leaning",
                                                   "wAVG_state_market", "wAVG_liberty_authority", "wAVG_eu_anti_pro")]
#rename country_name.x to country_name
names(unique_view_election)[names(unique_view_election) == "country_name.x"] <- "country_name"

#subset european countries post 1945
european_countries <- c("Austria", "Belgium", "Bulgaria", "Croatia", "Cyprus", 
                        "Czech Republic", "Denmark", "Estonia", "Finland", "France", "Germany", 
                        "Greece", "Hungary", "Ireland", "Italy", "Latvia", "Lithuania", "Luxembourg", 
                        "Malta", "Netherlands", "Poland", "Portugal", "Romania", "Slovakia", "Slovenia", 
                        "Spain", "Sweden", "Albania","Moldova", "United Kingdom", "Croatia", "Norway", 
                        "Russia", "Belarus", "Ukraine")

#add column year, time span as a vector
unique_view_election[,year := .(year((ymd(election_date))))][order(year)]
timespan <-c(1946:2022)
timespan
#subset post 1945 and European
european_post1945 <- unique_view_election[year %in% timespan  & 
                                            country_name %in% european_countries]
unique_view_election[country_name=="Italy" & year==2022]

#add democracy index from Regimes of the World dataset

pol_reg <- read_csv(file=here("data/political-regime.csv"))

setnames(pol_reg, old = c("Entity", "Year", "Political regime"), 
         new = c("country_name", "year", "Regime"))
names(pol_reg)

pol_reg <- as.data.table(pol_reg)
#add column with democracy index
my_data <- european_post1945[, dem := pol_reg[.SD, on = c("year", "country_name" ), 
                                                     x.Regime]]
head(my_data)
#NAs check
100*sum(is.na(my_data$dem))/dim(my_data)[1]
my_data[is.na(dem)]
setdiff(unique(european_post1945$country_name), unique(pol_reg$country_name))
#no Czech Republic in Regimes of the World dataset, which labels it as Czechia. 
#more precisely RoW dataset labels czechia also the state that existed until 1993 
#calles Czechoslovakia (current Czech Republic+ current Slovakia), that is not in the ParlGov dataset.
#moreover, in Palr Gov dataset there are only Czech Republic and Slovakia from 1990,
#so we can impute the data  of Czechia (in pol_reg) in place of the data of Czech republic (in Parlgov)
pol_reg[ country_name== "Czechia", country_name:= "Czech Republic"]
#merge again
my_data <- european_post1945[, dem := pol_reg[.SD, on = c("year", "country_name" ), 
                                                     x.Regime]]
head(my_data)
#check NAs again
100*sum(is.na(my_data$dem))/dim(my_data)[1]



#avg left_right by country 1946-2022
country_AVGleaning <- my_data[ dem>1, .(mean_leaning=mean(wAVG_leaning)), by = country_name]
names(country_AVGleaning)

#facet plot single country leaning 1946-2022
country_AVGleaning2 <- my_data[ dem>1, .(mean_leaning=mean(wAVG_leaning)), by = .(country_name, year)]
names(country_AVGleaning2)

ggplot(data = country_AVGleaning2)+
geom_line(mapping=aes(x=country_AVGleaning2$year, y=country_AVGleaning2$mean_leaning))+
  facet_wrap(~ country_name)+
  labs(title = "European countries average political leaning 1946-2022", x=NULL, y=NULL)+
  theme_bw()+
  theme(axis.text.x = element_text(colour = 'black', angle = 90,size = 9, hjust = 0.5, vjust = 0.5))+
  scale_x_continuous(breaks = seq(1946,2022, by= 15))

#Average Left_right by county 1946-2022 
ggplot(country_AVGleaning, aes(x = country_name, y = mean_leaning)) +
  geom_point(size=4, color= "steelblue")+
  geom_segment(aes(x = country_name, y = 4.5, xend = country_name, yend = mean_leaning), color = "steelblue", linewidth=2)+
  labs(x= "Country", y= "Political leaning", title= "Average European political leaning by county 1946-2022",
       subtitle = "Political leaning meausred from 0 (extreme left) to 10 (extreme right)")+
  scale_y_continuous(breaks = seq(4.50, max(country_AVGleaning$mean_leaning), by = 0.25))+
  theme_bw()+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


##Keable periodds post WW2

#Average Left_right by county 1946-1950
country_AVGleaning1946_50<- my_data[ dem>1 & year %in%c(1946:1950), .(mean_leaning=mean(wAVG_leaning)), by = country_name]
country_AVGleaning1946_50

gg1 <- ggplot(country_AVGleaning1946_50, aes(x = country_name, y = mean_leaning)) +
  geom_point(size=4, color= "steelblue")+
  geom_segment(aes(x = country_name, y = 4.0, xend = country_name, yend = mean_leaning), color = "steelblue", size=2)+
  labs(x= "Country", y= "Political leaning", title= "Average European political leaning by county 1946-1950",
       subtitle = "Political leaning meausred from 0 (extreme left) to 10 (extreme right)")+
  scale_y_continuous(breaks = seq(4.0, max(country_AVGleaning1946_50$mean_leaning), by = 0.25))+
  theme_bw()+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#facets 1946-1950
country_AVGleaning1946_50B<- my_data[ dem>1 & year %in%c(1946:1950), .(mean_leaning=mean(wAVG_leaning)), by = .(country_name, year)]
country_AVGleaning1946_50B

ggplot(data = country_AVGleaning1946_50B)+
  geom_point(mapping=aes(x=country_AVGleaning1946_50B$year, y=country_AVGleaning1946_50B$mean_leaning))+
  geom_line(mapping=aes(x=country_AVGleaning1946_50B$year, y=country_AVGleaning1946_50B$mean_leaning))+
  facet_wrap(~ country_name)+
  labs(title = "European countries average political leaning 1946-1950", x=NULL, y=NULL)+
  theme_bw() +
  theme(axis.text.x = element_text(colour = 'black', angle = 90,size = 9, hjust = 0.5, vjust = 0.5))
#not enough elections


#Average Left_right by county 1951-1972

country_AVGleaning1951_72<- my_data[ dem>1 & year %in%c(1951:1972), .(mean_leaning=mean(wAVG_leaning)), by = country_name]
country_AVGleaning1951_72

gg2 <- ggplot(country_AVGleaning1951_72, aes(x = country_name, y = mean_leaning)) +
  geom_point(size=4, color= "steelblue")+
  geom_segment(aes(x = country_name, y = 4.0, xend = country_name, yend = mean_leaning), color = "steelblue", size=2)+
  labs(x= "Country", y= "Political leaning", title= "Average European political leaning by county 1951-1972",
       subtitle = "Political leaning meausred from 0 (extreme left) to 10 (extreme right)")+
  scale_y_continuous(breaks = seq(4.0, max(country_AVGleaning1951_72$mean_leaning), by = 0.25))+
  theme_bw()+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
  

#facets 1951-1973
country_AVGleaning1951_72B<- my_data[ dem>1 & year %in%c(1951:1972), .(mean_leaning=mean(wAVG_leaning)), by =.(country_name, year)]
country_AVGleaning1951_72B

ggplot(data = country_AVGleaning1951_72B)+
  geom_point(mapping=aes(x=country_AVGleaning1951_72B$year, y=country_AVGleaning1951_72B$mean_leaning))+
  geom_line(mapping=aes(x=country_AVGleaning1951_72B$year, y=country_AVGleaning1951_72B$mean_leaning))+
  facet_wrap(~ country_name)+
  labs(title = "European countries average political leaning 1951-1972", x=NULL, y=NULL)+
  theme_bw()+
  theme(axis.text.x = element_text(colour = 'black', angle = 90,size = 9, hjust = 0.5, vjust = 0.5))
#!!!!
#France going right 

#Average Left_right by county 1973-1989
country_AVGleaning1973_89<- my_data[ dem>1 & year %in%c(1973:1989), .(mean_leaning=mean(wAVG_leaning)), by = country_name]
country_AVGleaning1973_89

gg3 <- ggplot(country_AVGleaning1973_89, aes(x = country_name, y = mean_leaning)) +
  geom_point(size=4, color= "steelblue")+
  geom_segment(aes(x = country_name, y = 4.0, xend = country_name, yend = mean_leaning), color = "steelblue", size=2)+
  labs(x= "Country", y= "Political leaning", title= "Average European political leaning by county 1973-1989",
       subtitle = "Political leaning meausred from 0 (extreme left) to 10 (extreme right)")+
  scale_y_continuous(breaks = seq(4.0, max(country_AVGleaning1973_89$mean_leaning), by = 0.25))+
  theme_bw()+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#Facets 1973-89
country_AVGleaning1973_89B<- my_data[ dem>1 & year %in%c(1973:1989), .(mean_leaning=mean(wAVG_leaning)), by =.(country_name, year)]
country_AVGleaning1973_89B

ggplot(data = country_AVGleaning1973_89B)+
  geom_point(mapping=aes(x=country_AVGleaning1973_89B$year, y=country_AVGleaning1973_89B$mean_leaning))+
  geom_line(mapping=aes(x=country_AVGleaning1973_89B$year, y=country_AVGleaning1973_89B$mean_leaning))+
  facet_wrap(~ country_name)+
  labs(title = "European countries average political leaning 1973-1989", x=NULL, y=NULL)+
  theme_bw()

#Average Left_right by county 1990-2000
country_AVGleaning1990_2000<- my_data[ dem>1 & year %in%c(1990:2000), .(mean_leaning=mean(wAVG_leaning)), by = country_name]
country_AVGleaning1990_2000

gg4 <- ggplot(country_AVGleaning1990_2000, aes(x = country_name, y = mean_leaning)) +
  geom_point(size=4, color= "steelblue")+
  geom_segment(aes(x = country_name, y = 4.0, xend = country_name, yend = mean_leaning), color = "steelblue", size=2)+
  labs(x= "Country", y= "Political leaning", title= "Average European political leaning by county 1990-2000",
       subtitle = "Political leaning meausred from 0 (extreme left) to 10 (extreme right)")+
  scale_y_continuous(breaks = seq(4.0, max(country_AVGleaning1990_2000$mean_leaning), by = 0.25))+
  theme_bw()+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
figure <- ggarrange(gg1,gg2,gg3,gg4, ncol = 2, nrow = 2)
annotate_figure(figure,top = text_grob("Kaelble's periods", color = "black", face = "bold", size = 14))

#Facets 1990-2000
country_AVGleaning1990_2000B<- my_data[ dem>1 & year %in%c(1990:2000), .(mean_leaning=mean(wAVG_leaning)), by =.(country_name, year)]
country_AVGleaning1990_2000B

ggplot(data = country_AVGleaning1990_2000B)+
  geom_point(mapping=aes(x=country_AVGleaning1990_2000B$year, y=country_AVGleaning1990_2000B$mean_leaning))+
  geom_line(mapping=aes(x=country_AVGleaning1990_2000B$year, y=country_AVGleaning1990_2000B$mean_leaning))+
  facet_wrap(~ country_name)+
  labs(title = "European countries average political leaning 1990-2000", x=NULL, y=NULL)+
  theme_bw()+
  scale_x_continuous(breaks = seq(1990,2000, by= 2))+
  theme(axis.text.x = element_text(colour = 'black', angle = 90,size = 9, hjust = 0.5, vjust = 0.5))

#!!!!!
#observation: political activity intensifies from a period to another, more countries hold elections

#Facets 2000-2022
country_AVGleaning2000_2022B<- my_data[ dem>1 & year %in%c(2000:2022), .(mean_leaning=mean(wAVG_leaning)), by =.(country_name, year)]
country_AVGleaning2000_2022B

ggplot(data = country_AVGleaning2000_2022B)+
  geom_point(mapping=aes(x=country_AVGleaning2000_2022B$year, y=country_AVGleaning2000_2022B$mean_leaning))+
  geom_line(mapping=aes(x=country_AVGleaning2000_2022B$year, y=country_AVGleaning2000_2022B$mean_leaning))+
  facet_wrap(~ country_name)+
  labs(title = "European countries average political leaning 2000-2022", x=NULL, y=NULL)+
  theme_bw() +
  theme(axis.text.x = element_text(colour = 'black', angle = 90,size = 9, hjust = 0.5, vjust = 0.5))

#add gdp growth (1961-2021)
eco_growth <- read_csv(file = here("data/economy/annual-gdp-growth.csv"))
setnames(eco_growth, old = c("Entity", "Year", 
                             "17.13.1 - Annual GDP growth (%) - NY_GDP_MKTP_KD_ZG"), 
         new = c("country_name", "year", "Annual_gdp") )
names(eco_growth)
eco_growth <- as.data.table(eco_growth)
#merge my_data w eco_growth
my_data2 <- my_data[, growth_rate := eco_growth[.SD, on = c("year", "country_name"), x.Annual_gdp]]
#check NAs
100*my_data2[is.na(my_data2$growth_rate) & dem>1 & year %in% c(1961:2021), .N]/
  my_data2[year %in% c(1961:2021) & dem>1, .N]
#5.85% NAs 

#check ID mismatch
setdiff(unique(my_data$country_name), unique(eco_growth$country_name))
#Czech Republic called Czechia in eco_growth
eco_growth[country_name== "Czechia", country_name:= "Czech Republic"]
#merge again
my_data2 <- my_data[, growth_rate := eco_growth[.SD, on = c("year", "country_name"), x.Annual_gdp]]
#check ID again
setdiff(unique(my_data$country_name), unique(eco_growth$country_name))
100*my_data2[is.na(my_data2$growth_rate) & dem>1 & year %in% c(1961:2021), .N]/
  my_data2[year>1961 & dem>1 & year %in% c(1961:2021), .N]
#3.57% NAs
my_data2[is.na(my_data2$growth_rate) & dem>1 & year %in% c(1961:2021),
         .(table(country_name))]
NAs_growth <- my_data2[is.na(my_data2$growth_rate) & dem>1 & year %in% c(1961:2021), .(country_name, year)]
table(NAs_growth$year)
table(NAs_growth$country_name)
NAs_growth[year==1990]
#retrieved manually from other sources
#slovenian eco growth 1990= -4,7%
#Hungarian eco growth 1990= -3.5%
#Romania eco growth= -5.6%
#impute them
typeof(my_data2$growth_rate)
my_data2[is.na(my_data2$growth_rate) & country_name=="Slovenia" & year ==1990, growth_rate := -4.7]
my_data2[is.na(my_data2$growth_rate) & country_name=="Hungary" & year ==1990, growth_rate := -3.5]
my_data2[is.na(my_data2$growth_rate) & country_name=="Romania" & year ==1990, growth_rate := -5.6]

growth_by_year <- my_data2[year>1960 & dem>1, .(avg_growth=mean(growth_rate, na.rm =TRUE)), by = year]

#add population column
POP2022 <- read_csv(file = here("data/population/POP.WorldBank.csv"))
POP2022 <- as.data.table(POP2022)
names(POP2022)
#delete useless column
POP2022[, c("...1", "Population 2022", "...3", "...6") := NULL]
#rename col
setnames(POP2022,old = c("...4", "...5"), new = c("country_name", "pop"))


#merge my_data2 wPOP2022

#my_data3 <- my_data2[,pop1000x := POP2022[.SD, on=c("country_name"), x.pop]]
#my_data3
#ID mismatch
setdiff(unique(my_data2$country_name), unique(POP2022$country_name))
#Slovakia missing, present as Slovak Republic
POP2022[country_name== "Slovak Republic", country_name := "Slovakia"]
#merge again
my_data3 <- my_data2[,pop1000x := POP2022[.SD, on=c("country_name"), x.pop]]
setdiff(unique(my_data2$country_name), unique(POP2022$country_name))
#no ID mismatch
head(my_data3)
#check class pop1000x
typeof(my_data3$pop1000x)

#convert pop1000x from chrr to double double
gsub(",", "",my_data3$pop1000x)  
my_data3[, pop1000x := .(as.numeric(gsub(",", "",my_data3$pop1000x)))]
typeof(my_data3$pop1000x)


#add unemployment rate column
data_unemp_rate <- read.csv(file = here("data/economy/unemployment-rate.csv"))
data_unemp_rate <- as.data.table(data_unemp_rate)
names(data_unemp_rate)
setnames(data_unemp_rate, old = c("Entity", 
                                  "Unemployment..total....of.total.labor.force...modeled.ILO.estimate.", 
                                  "Year"), new = c("country_name", "unemp", "year"))
data_unemp_rate[, c("Code"):=NULL ]

#merge w my_data3
my_data3[, unemp := data_unemp_rate[.SD, on = c("country_name", "year"), x.unemp]]
#check ID mismatch
setdiff(my_data3$country_name, data_unemp_rate$country_name)
#[1] "Czech Republic"
#merge again
data_unemp_rate[country_name=="Czechia", country_name := "Czech Republic"]
my_data3[, unemp := data_unemp_rate[.SD, on = c("country_name", "year"), x.unemp]]
setdiff(my_data3$country_name, data_unemp_rate$country_name)


#yearly average leaning weighted on pop 

#formula to compute it
my_data3[, tot_leaning_country := .(pop1000x*wAVG_leaning)]
#my_data3[, tot_leaning_europe:= .(sum(tot_leaning_country))]
#my_data3[, tot_leaning_europe/sum(pop1000x)]

#Average European political leaning weighted on population by year 1946-2022

free_population<- my_data3[dem>1, .(free_population=sum(pop1000x)), keyby = year]
free_population
leaning_X_population_year <- my_data3[dem>1, .(sum_tot_leaning_country=sum(tot_leaning_country)) , keyby= .(year)]
leaning_X_population_year
leaning_X_population_year[,pop := free_population[.SD, on=c("year"), x.free_population]]
is.data.table(leaning_X_population_year)

leaning_X_population_year[, wleft_right:=.(sum_tot_leaning_country/pop), by=year]

leaning_X_population_year[year==1975, wleft_right]
leaning_X_population_year[year==1991, wleft_right]
leaning_X_population_year[year %in% c(1975:1991), max(wleft_right)]
leaning_X_population_year[year %in% c(1975:1991), min(wleft_right)]
leaning_X_population_year[year==1974, wleft_right]


#plot v1: Average European political leaning weighted on population 1946-2022
ggplot(data = leaning_X_population_year)+
  aes(x=leaning_X_population_year$year, y= leaning_X_population_year$wleft_right)+
  geom_rect(aes(xmin = 1975 , xmax = 1991, ymin = 4.778525 , ymax = 5.265419), 
            fill = "yellow", alpha = 0.8)+
  geom_line(color= "blue")+ 
  geom_point()+
  geom_smooth(se = FALSE, method = "loess", color = "orange")+
  labs(x = "Year", 
       y= "Political leaning", 
       title = "Average European political leaning weigthed on population 1946-2022", 
       subtitle = "Political leaning meausred from 0 (extreme left) to 10 (extreme right)")+
  scale_x_continuous(breaks = seq(1946, 2022, by= 4))+
  theme_bw()

#it looks like from 1975 to 1991  the political leaning has a smaller range.
leaning_X_population_year[year %in% c(1975:1991),
                          .(max(wleft_right)-min(wleft_right))]
leaning_X_population_year[year %in% c(1975:1991),
                          .(max(wleft_right),min(wleft_right))]
#coordinates of the highlighted area above 

#highlight the year after economic crises of 1973 and 2008 

#plotv2 (economic crisis highlighted)
ggplot(data = leaning_X_population_year)+
  aes(x=leaning_X_population_year$year, y= leaning_X_population_year$wleft_right)+
  geom_rect(aes(xmin = 1975 , xmax = 1991, ymin = 4.778525 , ymax = 5.265419), 
            fill = "yellow", alpha = 0.8)+
  geom_line(color= "blue")+ 
  geom_point(aes(x = 1974, y = 5.699832 ), color = "red", size = 5)+
  geom_point(aes(x = 2009, y = 5.30563 ), color = "purple", size = 5)+
  geom_point()+
  geom_smooth(se = FALSE, method = "loess", color = "orange")+
  labs(x = "Year", 
       y= "Political leaning", 
       title = "Average European political leaning weigthed on population 1946-2022", 
       subtitle = "Political leaning meausred from 0 (extreme left) to 10 (extreme right)
Red: the political leaning in 1974
Purple: the political leaning in 2009")+
  scale_x_continuous(breaks = seq(1946, 2022, by= 4))+
theme_bw()
#after 1973 crisis: more left; after 2008 crisis: more right


#Yearly average European GDP growth weighted on pop
free_population<- my_data3[dem>1, .(free_population=sum(pop1000x)), keyby = year]

my_data3[, tot_growth_country := .(pop1000x*growth_rate)]
data_year <- my_data3[dem>1, .(sum_tot_growth_country=sum(tot_growth_country, na.rm = T)) , keyby= .(year)]
data_year
data_year[, pop := free_population[.SD, on=c("year"), x.free_population]]
data_year[, wgroth_rate:=.(sum_tot_growth_country/pop), by=year]


#merge w wleft_right
data_year[, wleft_right := leaning_X_population_year[.SD, on=c("year"), x.wleft_right]]

# Yearly average  European state_market indicator weighted on pop
my_data3[, tot_state_market_country := .(pop1000x*wAVG_state_market)]
data_yearA <- my_data3[dem>1, .(sum_tot_state_market_country=sum(tot_state_market_country, na.rm = T)) , keyby= .(year)]
data_yearA
data_yearA[,  pop := free_population[.SD, on=c("year"), x.free_population]]
data_yearA[, wstate_market :=.(sum_tot_state_market_country/pop), by=year]

#merge w data_year
data_year[, wstate_market := data_yearA[.SD, on=c("year"), x.wstate_market]]

# Yearly average liberty_authority indicator weighted on pop
my_data3[, tot_liberty_authority_country := .(pop1000x*wAVG_liberty_authority)]
data_yearB <- my_data3[dem>1, .(sum_tot_liberty_authority_country=sum(tot_liberty_authority_country, na.rm = T)) , keyby= .(year)]
data_yearB
data_yearB[,  pop := free_population[.SD, on=c("year"), x.free_population]]
data_yearB[, wliberty_authority :=.(sum_tot_liberty_authority_country/pop), by=year]

#merge( w data_year
data_year[, wliberty_authority := data_yearB[.SD, on=c("year"), x.wliberty_authority]]

#Yearly Average eu_anti_pro indicator weighted on pop
my_data3[, tot_eu_anti_pro_country := .(pop1000x*wAVG_eu_anti_pro)]
data_yearC <- my_data3[dem>1, .(sum_tot_eu_anti_pro_country=sum(tot_eu_anti_pro_country, na.rm = T)) , keyby= .(year)]
data_yearC

data_yearC[,  pop := free_population[.SD, on=c("year"), x.free_population]]
data_yearC[, weu_anti_pro :=.(sum_tot_eu_anti_pro_country/pop), by=year]

# merge w data_year
data_year[, weu_anti_pro := data_yearC[.SD, on=c("year"), x.weu_anti_pro]]

#Yearly average unemployment rate  weIghted on pop
my_data3[, tot_unemp_country := .(pop1000x*unemp)]
data_yearD <- my_data3[dem>1, .(sum_tot_unemp_country=sum(tot_unemp_country, na.rm = T)) , keyby= .(year) ]
data_yearD[,  pop := free_population[.SD, on=c("year"), x.free_population]]
data_yearD[, wunemp :=.(sum_tot_unemp_country/pop), by=year]

setdiff(data_yearD$year, my_data3$year)

#merge w data_year
data_year[, wunemp:= data_yearD[.SD, on = c("year"), x.wunemp]]


#delete no needed column
names(data_year)
data_year[, c("sum_tot_growth_country", "pop"):=NULL]
#fix 0.0000 imputed as wgroth_rate from 1946-20021 since the dataset growth_rate only 1961-2021
#substitude NA to 0.0000 in growth rate
data_year[wgroth_rate==0.00000000, wgroth_rate:= NA]

#plot left_right, state_market, liberty_authority
ggplot(data = data_year, aes(x =data_year$year))+
  geom_rect(aes(xmin = 2002 , xmax = 2022, ymin = 4.9 , ymax = 5.4 ),fill = "grey", alpha = 0.8)+
  geom_smooth(aes(y = data_year$wleft_right, color="left_right"),size=1)+
  geom_smooth(aes(y = data_year$wstate_market , color = "state_market"), size=1)+
  geom_smooth(aes(y = data_year$wliberty_authority , color = "liberty_authority"), size=1)+
  scale_color_manual(name=NULL, values = c("left_right"="red","state_market" = "blue",
                                           "liberty_authority"="green"))+
  scale_x_continuous(breaks = seq(1946,2022, by =2))+
  theme_bw()+
  labs(x = "Year", y = NULL, title = "Political indicators Europe 1946-2022",
       subtitle= "Indicators measured from 0 (max left, liberty, state-controlled economy) to 10 (max right, authority, market economy)")+
  theme(legend.position="bottom")+
  theme(plot.subtitle = element_text(lineheight=3, color="black", size=9))+
  theme(axis.text.x = element_text(colour = 'black', angle = 90,size = 9, hjust = 0.5, vjust = 0.5))
#test correlation
cor.test(data_year$wleft_right, data_year$wstate_market)
cor.test(data_year$wleft_right, data_year$wliberty_authority)
cor.test(data_year$wliberty_authority, data_year$wstate_market)
#everything strongly positively correlated
#left_right, liberty_authority, state_market increase/decrease together, but it seems from 2002 left_right increases while 
#liberty_authority and state_market decrease

#try se=F 
ggplot(data = data_year, aes(x =data_year$year))+
  geom_rect(aes(xmin = 2002 , xmax = 2022, ymin = 4.9 , ymax = 5.4 ),fill = "grey", alpha = 0.8)+
  geom_smooth(aes(y = data_year$wleft_right, color="left_right"),size=1, se=F)+
  geom_smooth(aes(y = data_year$wstate_market , color = "state_market"), size=1, se=F)+
  geom_smooth(aes(y = data_year$wliberty_authority , color = "liberty_authority"), size=1, se=F)+
  scale_color_manual(name=NULL, values = c("left_right"="red","state_market" = "blue",
                                           "liberty_authority"="green"))+
  scale_x_continuous(breaks = seq(1946,2022, by =2))+
  theme_bw()+
  labs(x = "Year", y = NULL, title = "Political indicators Europe 1946-2022",
       subtitle= "Indicators measured from 0 (max left, liberty, state-controlled economy) to 10 (max right, authority, market economy)")+
  theme(legend.position="bottom")+
  theme(plot.subtitle = element_text(lineheight=3, color="black", size=9))+
  theme(axis.text.x = element_text(colour = 'black', angle = 90,size = 9, hjust = 0.5, vjust = 0.5))
#observation:from 2002 left_right increases while liberty_authority and state_market decrease

#verify the observation
subset_to_plot <- data_year[year %in% c(2002:2022), .(wleft_right,wstate_market, wliberty_authority), keyby = year]
#plot leaning, state_market, liberty_authority 2002-2022
ggplot(data = subset_to_plot, aes(x =subset_to_plot$year))+
  geom_line(aes(y = subset_to_plot$wleft_right, color="left_right"), size =1.5)+
  geom_line(aes(y = subset_to_plot$wstate_market , color = "state_market"), size=1.5)+
  geom_line(aes(y = subset_to_plot$wliberty_authority , color = "liberty_authority"), size=1.5)+
  scale_color_manual(name=NULL, values = c("left_right"="red","state_market" = "blue",
                                           "liberty_authority"="green"))+
  scale_x_continuous(breaks = seq(1946,2022, by =1))+
  theme_bw()+
  labs(x = "Year", y = NULL, title = "Political indicators Europe 2002-2022",
       subtitle= "Indicators measured from 0 (max left, liberty, state-controlled economy) to 10 (max right, authority, market economy)")+
  theme(legend.position="bottom")+
  theme(plot.subtitle = element_text(lineheight=3, color="black", size=9))+
  theme(axis.text.x = element_text(colour = 'black', angle = 90,size = 13, hjust = 0.5, vjust = 0.5))
#test correlation
cor.test(subset_to_plot$wleft_right, subset_to_plot$wstate_market)
cor.test(subset_to_plot$wleft_right, subset_to_plot$wliberty_authority)
cor.test(subset_to_plot$wliberty_authority, subset_to_plot$wstate_market)
#observation not verified, there really is a strong correlation between the indicators




#plot growth and other indicators
subset_to_plot2 <- data_year[year %in% c(1961:2021), .(wgroth_rate, wleft_right, weu_anti_pro, wstate_market, wliberty_authority), keyby = year]
#normalize variables
subset_to_plot2[,wgroth_rate_norm:= scale(subset_to_plot2$wgroth_rate)]
subset_to_plot2[,wleft_right_norm:= scale(subset_to_plot2$wleft_right)]
subset_to_plot2[,weu_anti_pro_norm:= scale(subset_to_plot2$weu_anti_pro)]
subset_to_plot2[,wstate_market_norm:= scale(subset_to_plot2$wstate_market)]
subset_to_plot2[,wliberty_authority_norm:= scale(subset_to_plot2$wliberty_authority)]

ggplot(data = subset_to_plot2, aes(x =subset_to_plot2$year))+
  geom_smooth(aes(y = subset_to_plot2$wleft_right_norm , color = "Left_right"), se= FALSE) +
  geom_smooth(aes(y = subset_to_plot2$wgroth_rate_norm , color = "GDP growth"), se= FALSE) +
  geom_smooth(aes(y = subset_to_plot2$weu_anti_pro_norm , color = "Eu_anti_pro"), se= FALSE) +
  geom_smooth(aes(y = subset_to_plot2$wstate_market_norm , color = "State_market"), se= FALSE) +
  geom_smooth(aes(y = subset_to_plot2$wliberty_authority_norm , color = "Liberty_authority"), se= FALSE ) +
  labs(x = "Year", y = "Normalized scale", title = "Political indicators and GDP growth in Europe 1961-2021") +
  scale_color_manual(name = NULL, values = c("Left_right" = "red", 
                                             "GDP growth" = "black",
                                             "Eu_anti_pro" = "cyan",
                                             "State_market" = "blue",
                                             "Liberty_authority" = "green"))+
  scale_x_continuous(breaks = seq(1961,2021, by =4))+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  theme_bw()+
  theme(legend.position="bottom")

#test correlation
cor.test(subset_to_plot2$wgroth_rate_norm, subset_to_plot2$wleft_right_norm)
#0.1834479 weak corr
cor.test(subset_to_plot2$wgroth_rate_norm, subset_to_plot2$weu_anti_pro)
#-0.02959301 no corr
cor.test(subset_to_plot2$wgroth_rate_norm, subset_to_plot2$wstate_market_norm)
#-0.04500319 no corr
cor.test(subset_to_plot2$wgroth_rate_norm, subset_to_plot2$wliberty_authority)
#0.2443978 weak corr



#Other indicators  w unemp
subset_to_plot3<- data_year[year %in% c(1991:2021), .(wleft_right, wunemp, wstate_market, 
                                                      wliberty_authority,
                                                      weu_anti_pro), keyby = year]
subset_to_plot3[,wunemp_norm:= scale(subset_to_plot3$wunemp)]
subset_to_plot3[,wleft_right_norm:= scale(subset_to_plot3$wleft_right)]
subset_to_plot3[,wstate_market_norm := scale(subset_to_plot3$wstate_market) ]
subset_to_plot3[,wliberty_authority_norm:= scale(subset_to_plot3$wliberty_authority)]
subset_to_plot3[,weu_anti_pro_norm:= scale(subset_to_plot3$weu_anti_pro)]

ggplot(data = subset_to_plot3, aes(x =subset_to_plot3$year))+
  geom_smooth(aes(y = subset_to_plot3$wleft_right_norm , color = "Left_right"), se=F) +
  geom_smooth(aes(y = subset_to_plot3$wunemp_norm, color = "Unemployment rate"), se=F) +
  geom_smooth(aes(y = subset_to_plot3$wstate_market_norm, color = "State_market"), se=F) +
  geom_smooth(aes(y = subset_to_plot3$wliberty_authority_norm, color = "Liberty_authority"), se=F) +
  geom_smooth(aes(y = subset_to_plot3$weu_anti_pro_norm, color = "Eu_anti_pro"), se=F) +
  scale_color_manual(name = NULL, values = c("Left_right" = "red", 
                                             "Unemployment rate" = "black",
                                             "State_market" = "blue",
                                             "Liberty_authority"= "green",
                                             "Eu_anti_pro"= "cyan"))+
  scale_x_continuous(breaks = seq(1991,2021, by =2))+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  theme_bw()+
  theme(legend.position="bottom")+
  labs(x = "Year", y = "Normalized scale", 
       title = "Average political indicators and average unemployment rate in Europe 1991-2021")
#Other indicators  w unemp
subset_to_plot3<- data_year[year %in% c(1991:2021), .(wleft_right, wunemp, wstate_market, 
                                                      wliberty_authority,
                                                      weu_anti_pro), keyby = year]
subset_to_plot3[,wunemp_norm:= scale(subset_to_plot3$wunemp)]
subset_to_plot3[,wleft_right_norm:= scale(subset_to_plot3$wleft_right)]
subset_to_plot3[,wstate_market_norm := scale(subset_to_plot3$wstate_market) ]
subset_to_plot3[,wliberty_authority_norm:= scale(subset_to_plot3$wliberty_authority)]
subset_to_plot3[,weu_anti_pro_norm:= scale(subset_to_plot3$weu_anti_pro)]

ggplot(data = subset_to_plot3, aes(x =subset_to_plot3$year))+
  geom_smooth(aes(y = subset_to_plot3$wleft_right_norm , color = "Left_right"), se=F) +
  geom_smooth(aes(y = subset_to_plot3$wunemp_norm, color = "Unemployment rate"), se=F) +
  geom_smooth(aes(y = subset_to_plot3$wstate_market_norm, color = "State_market"), se=F) +
  geom_smooth(aes(y = subset_to_plot3$wliberty_authority_norm, color = "Liberty_authority"), se=F) +
  geom_smooth(aes(y = subset_to_plot3$weu_anti_pro_norm, color = "Eu_anti_pro"), se=F) +
  scale_color_manual(name = NULL, values = c("Left_right" = "red", 
                                             "Unemployment rate" = "black",
                                             "State_market" = "blue",
                                             "Liberty_authority"= "green",
                                             "Eu_anti_pro"= "cyan"))+
  scale_x_continuous(breaks = seq(1991,2021, by =2))+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  theme_bw()+
  theme(legend.position="bottom")+
  labs(x = "Year", y = "Normalized scale", 
       title = "Average political indicators and average unemployment rate in Europe 1991-2021")




#correaltion
cor.test(subset_to_plot3$wleft_right_norm, subset_to_plot3$wunemp_norm)
#vey weak positive correlation, indicates that there is no 
#significant correlation between the two variables at the 95% confidence level
#since Left_right, State_market and  Liberty_authority are correlated (sse above), test only the correlation w Eu_anti_pro
cor.test(subset_to_plot3$wleft_right, subset_to_plot3$wunemp)
cor.test(subset_to_plot3$wstate_market, subset_to_plot3$wunemp)
cor.test(subset_to_plot3$wliberty_authority, subset_to_plot3$wunemp)
cor.test(subset_to_plot3$weu_anti_pro_norm, subset_to_plot3$wunemp)
cor.test(subset_to_plot3$weu_anti_pro, subset_to_plot3$wunemp)

#weak positive correlation