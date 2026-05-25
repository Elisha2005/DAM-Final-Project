install.packages("tidyverse")
install.packages("janitor")

library(tidyverse)
library(janitor)

census1845<-read.csv("census-1845-normalized.csv")
census1860<-read.csv("census-1860-normalized.csv")

view(census1845)
names(census1845)

unique(census1845$gender)

women1845<-census1845%>%
  filter(gender=="kvinde")

women1860<-census1860%>%
  filter(koen=="kvinde")

view(women1845)
unique(women1845$marital_status)

women1860<-women1860%>%
  rename(
    age=alder,
    marital_status=civilstand,
    occupation=stilling
  )

names(women1860)

women1860<-women1860%>%
  rename(
    marital_status=martal_status
  )

women1845%>%
  count(occupation,sort=TRUE)

women1845<-women1845%>%
  mutate(occupation_category=case_when(
    str_detect(occupation,"datter")~"Family Relation",
    str_detect(occupation,"kone")~"Family Relation",
    str_detect(occupation,"hustru")~"Family Relation",
    str_detect(occupation,"tjenest")~"Domestic Labour",
    str_detect(occupation,"jomfru")~"Domestic Labour",
    str_detect(occupation,"syers")~"Textile Labour",
    occupation==""~"No occupation listed",
    TRUE~"Other"
  ))

women1845%>%
  count(occupation_category,sort=TRUE)

women1845%>%
  count(marital_status,occupation_category)

women1845%>%
  count(marital_status,occupation_category)%>%
  ggplot(aes(x=marital_status,
             y=n,
             fill=occupation_category))+
  geom_col(position="fill")+
  labs(
    title="Women's Occupation Categories by Marital Status (1845)",
    x="Marital Status",
    y="Proportion"
  )

women1845%>%
  filter(occupation_category=="Other")%>%
  count(occupation,sort=TRUE)

women1845<-women1845%>%
  mutate(occupation_category=case_when(
    str_detect(occupation,"datter")~"Family Relation",
    str_detect(occupation,"kone")~"Family Relation",
    str_detect(occupation,"hustru")~"Family Relation",
    str_detect(occupation,"søster")~"Family Relation",
    str_detect(occupation,"moder")~"Family Relation",
    str_detect(occupation,"tjenest")~"Domestic Labour",
    str_detect(occupation,"pige")~"Domestic Labour",
    str_detect(occupation,"husholder")~"Domestic Labour",
    str_detect(occupation,"jomfru")~"Domestic Labour",
    str_detect(occupation,"sy")~"Textile Labour",
    str_detect(occupation,"spind")~"Textile Labour",
    str_detect(occupation,"væv")~"Textile Labour",
    str_detect(occupation,"lever af")~"Survival/Informal Labour",
    str_detect(occupation,"ernærer")~"Survival/Informal Labour",
    str_detect(occupation,"håndarbejde")~"Survival/Informal Labour",
    str_detect(occupation,"vask")~"Survival/Informal Labour",
    str_detect(occupation,"jordmoder")~"Professional Labour",
    str_detect(occupation,"lærerinde")~"Professional Labour",
    str_detect(occupation,"fabriks")~"Professional Labour",
    occupation==""~"No occupation listed",
    TRUE~"Other"
  ))

women1845%>%
  count(occupation_category,sort=TRUE)

women1860<-women1860%>%
  mutate(occupation_category=case_when(
    str_detect(occupation,"datter")~"Family Relation",
    str_detect(occupation,"kone")~"Family Relation",
    str_detect(occupation,"hust")~"Family Relation",
    str_detect(occupation,"søster")~"Family Relation",
    str_detect(occupation,"moder")~"Family Relation",
    str_detect(occupation,"barn")~"Family Relation",
    str_detect(occupation,"Datter")~"Family Relation",
    str_detect(occupation,"Hustru")~"Family Relation",
    str_detect(occupation,"pleie")~"Family Relation",
    str_detect(occupation,"sviger")~"Family Relation",
    str_detect(occupation,"søn")~"Family Relation",
    str_detect(occupation,"Kone")~"Family Relation",
    str_detect(occupation,"Barn")~"Family Relation",
    str_detect(occupation,"Moder")~"Family Relation",
    str_detect(occupation,"tjenest")~"Domestic Labour",
    str_detect(occupation,"pige")~"Domestic Labour",
    str_detect(occupation,"husholder")~"Domestic Labour",
    str_detect(occupation,"jomfru")~"Domestic Labour",
    str_detect(occupation,"sy")~"Textile Labour",
    str_detect(occupation,"spind")~"Textile Labour",
    str_detect(occupation,"væv")~"Textile Labour",
    str_detect(occupation,"lever af")~"Survival/Informal Labour",
    str_detect(occupation,"ernærer")~"Survival/Informal Labour",
    str_detect(occupation,"håndarbejde")~"Survival/Informal Labour",
    str_detect(occupation,"vask")~"Survival/Informal Labour",
    str_detect(occupation,"jordmoder")~"Professional Labour",
    str_detect(occupation,"lærerinde")~"Professional Labour",
    str_detect(occupation,"fabriks")~"Professional Labour",
    occupation==""~"No occupation listed",
    TRUE~"Other"
  ))

women1860%>%
  count(occupation_category,sort=TRUE)

women1860%>%
  filter(occupation_category=="Other")%>%
  count(occupation,sort=TRUE)

women1845%>%
  count(marital_status,occupation_category)%>%
  ggplot(aes(x=marital_status,
             y=n,
             fill=occupation_category))+
  geom_col(position="fill")+
  labs(
    title="Women's Occupation Categories by Marital Status (1845)",
    x="Marital Status",
    y="Proportion"
  )

women1860%>%
  count(marital_status,occupation_category)%>%
  ggplot(aes(x=marital_status,
             y=n,
             fill=occupation_category))+
  geom_col(position="fill")+
  labs(
    title="Women's Ocuupation Categories by Marital Status (1860)",
    x="Marital Status",
    y="Proportion"
  )

women1845<-women1845%>%
  mutate(year="1845")
women1860<-women1860%>%
  mutate(year="1860")

women_combined<-bind_rows(women1845,women1860)
women_combined%>%
  count(year,occupation_category)%>%
  ggplot(aes(x=year,
             y=n,
             fill=occupation_category))+
  geom_col(position="fill")+
  labs(
    title="Women's Ocuupation Categories in Aarhus Census Data",
    x="Year",
    y="Proportion"
  )
  )