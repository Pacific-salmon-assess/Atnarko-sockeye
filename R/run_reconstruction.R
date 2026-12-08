library(here);library(dplyr)

spn=read.csv(here('data','spawners','spawners.csv'),na.strings='X')
hvt=read.csv(here('data','harvest','Harvest_Table.csv'))
ages=read.csv(here('data','age','Atnarko_R_Sockeye_BY_Ages.csv'),header=T)

#total spawners brood table
bt=data.frame(by=spn$year,spawners=as.numeric(gsub(',','',spn$total_spawn)),catch=NA,runsize=NA,U=NA,r3=NA,r4=NA,r5=NA,r6=NA)
bt$catch=hvt$Catch[match(bt$by,hvt[,1])]
bt$runsize[10:60]=apply(bt[10:60,2:3],1,sum)
bt$U=bt$catch/bt$runsize

#age distributions
#remove escapement estimates in the river
ages=subset(ages,ages[,13]!='n')
#remove commercial harvest age samples
ages=subset(ages,ages[,8]!='Commercial')

#fsc vs, escapement ages
colnames(ages)[1]='year'
fsc.a=subset(ages,ages[,8]=='in-river FSC') %>% group_by(year) %>% summarize(r2=sum(X2),r3=sum(X3),r4=sum(X4),r5=sum(X5),r6=sum(X6),total=sum(total))
esc.a=subset(ages,ages[,8]!='in-river FSC') %>% group_by(year) %>% summarize(r2=sum(X2),r3=sum(X3),r4=sum(X4),r5=sum(X5),r6=sum(X6),total=sum(total))

esc.tot=apply(esc.a[,2:6],2,sum,na.rm=T)
#age proprtions for escapement years
p.age.esc=esc.tot/sum(esc.tot)
fsc.tot=apply(fsc.a[,2:6],2,sum,na.rm=T)
#age proportions for fsc years
p.age.fsc=fsc.tot/sum(fsc.tot)

#FSC ages - more age 5s relative to escapement, even in matched years
fsc.a2=subset(fsc.a,year%in%esc.a$year)
fsc.tot2=apply(fsc.a2[,2:6],2,sum,na.rm=T)
p.age.fsc2=fsc.tot2/sum(fsc.tot2)

age.comb=ages%>%tidyr::complete(year = tidyr::full_seq(year, period = 1),
                                fill = list(
                                  X3 = 0,
                                  X4 = 0,
                                  X5 = 0,
                                  X6 = 0,
                                  total = 0
                                ))%>% group_by(year) %>% summarize(r3=sum(X3),r4=sum(X4),r5=sum(X5),r6=sum(X6),total=sum(total),
                                                                   .groups = "drop")


tot.age=apply(age.comb[,2:5],2,sum)
p.age.avg=tot.age/sum(tot.age)

age.adj <- age.comb
for(a in names(p.age.avg)) {
  age.adj[[a]] <- ifelse(
    age.adj$total < 100,
    age.adj[[a]] + p.age.avg[a] * (100 - age.adj$total),
    age.adj[[a]]
  )
}
age.adj$total.adj <- pmax(age.adj$total, 100)

age.props <- age.adj %>%
  mutate(
    p3 = r3 / total.adj,
    p4 = r4 / total.adj,
    p5 = r5 / total.adj,
    p6 = r6 / total.adj
  )

rownames(p.ages.adj)=ages[,1]

#make new dataframe and back-fill empty years with the overall avg
age.dat=data.frame(year=seq(1975,2025),p2=NA,p3=NA,p4=NA,p5=NA,p6=NA)
age.dat$p2=p.ages.adj$X2[match(age.dat$year,rownames(p.ages.adj))]
age.dat$p3=p.ages.adj$X3[match(age.dat$year,rownames(p.ages.adj))]
age.dat$p4=p.ages.adj$X4[match(age.dat$year,rownames(p.ages.adj))]
age.dat$p5=p.ages.adj$X5[match(age.dat$year,rownames(p.ages.adj))]
age.dat$p6=p.ages.adj$X6[match(age.dat$year,rownames(p.ages.adj))]

for(i in 1:nrow(age.dat)){
  if(is.na(age.dat[i,2])==T){
    #age-2 recruits
    bt[c(9+i-3),6]=p.age.avg[1]*bt[c(9+i),4]
    bt[c(9+i-4),7]=p.age.avg[2]*bt[c(9+i),4]
    bt[c(9+i-5),8]=p.age.avg[3]*bt[c(9+i),4]
    bt[c(9+i-6),9]=p.age.avg[4]*bt[c(9+i),4]
    bt[c(9+i-7),10]=p.age.avg[5]*bt[c(9+i),4]
  }else{
    bt[c(9+i-3),6]=age.dat[i,2]*bt[c(9+i),4]
    bt[c(9+i-4),7]=age.dat[i,3]*bt[c(9+i),4]
    bt[c(9+i-5),8]=age.dat[i,4]*bt[c(9+i),4]
    bt[c(9+i-6),9]=age.dat[i,5]*bt[c(9+i),4]
    bt[c(9+i-7),10]=age.dat[i,6]*bt[c(9+i),4]
  }
}

bt$recruits=apply(bt[,6:10],1,sum,na.rm=T)
bt2=bt[10:54,] #keep years with full recruits - inc. 2019 brood cohort thats only missing the small number of 6-year recruits
bt2$logRS=log(bt2$recruits/bt2$spawners)

write.csv(bt2,'./data/broodtable.csv')
write.csv(bt,'./data/broodtable_full.csv')

#above/below lonesome spawners brood table
#assume catch is proportional to the ratio of escapement

#below
btb=data.frame(by=spn$year,spawners=as.numeric(gsub(',','',spn$below_lonesome)),catch=NA,runsize=NA,U=NA,r2=NA,r3=NA,r4=NA,r5=NA,r6=NA)
p.b=as.numeric(gsub(',','',spn$below_lonesome))/as.numeric(gsub(',','',spn$total_spawn))#proportion below
names(p.b)=spn$year
btb$catch=hvt$Catch[match(btb$by,hvt[,1])]*p.b[match(btb$by,names(p.b))]
btb$runsize[12:60]=apply(btb[12:60,2:3],1,sum)
btb$U=btb$catch/btb$runsize

tot.age=apply(ages[,2:6],2,sum)
p.age.avg=tot.age/sum(tot.age)
age2=ages[,2:7]
#scale each year to n=100, based on average proportions
for(i in 1:nrow(age2)){
  if(age2[i,6]<100){
    age2[i,1]=age2[i,1]+p.age.avg[1]*(100-age2[i,6])
    age2[i,2]=age2[i,2]+p.age.avg[2]*(100-age2[i,6])
    age2[i,3]=age2[i,3]+p.age.avg[3]*(100-age2[i,6])
    age2[i,4]=age2[i,4]+p.age.avg[4]*(100-age2[i,6])
    age2[i,5]=age2[i,5]+p.age.avg[5]*(100-age2[i,6])
  }
}
age2[,1:5]=apply(age2[,1:5],1:2,round)
age2[,6]=rowSums(age2[,1:5])
p.ages.adj=age2[,1:5]/age2[,6]
rownames(p.ages.adj)=ages[,1]

#make new dataframe and back-fill empty years with the overall avg
age.dat=data.frame(year=seq(1975,2025),p2=NA,p3=NA,p4=NA,p5=NA,p6=NA)
age.dat$p2=p.ages.adj$X2[match(age.dat$year,rownames(p.ages.adj))]
age.dat$p3=p.ages.adj$X3[match(age.dat$year,rownames(p.ages.adj))]
age.dat$p4=p.ages.adj$X4[match(age.dat$year,rownames(p.ages.adj))]
age.dat$p5=p.ages.adj$X5[match(age.dat$year,rownames(p.ages.adj))]
age.dat$p6=p.ages.adj$X6[match(age.dat$year,rownames(p.ages.adj))]

for(i in 1:nrow(age.dat)){
  if(is.na(age.dat[i,2])==T){
    #age-2 recruits
    btb[c(9+i-3),6]=p.age.avg[1]*btb[c(9+i),4]
    btb[c(9+i-4),7]=p.age.avg[2]*btb[c(9+i),4]
    btb[c(9+i-5),8]=p.age.avg[3]*btb[c(9+i),4]
    btb[c(9+i-6),9]=p.age.avg[4]*btb[c(9+i),4]
    btb[c(9+i-7),10]=p.age.avg[5]*btb[c(9+i),4]
  }else{
    btb[c(9+i-3),6]=age.dat[i,2]*btb[c(9+i),4]
    btb[c(9+i-4),7]=age.dat[i,3]*btb[c(9+i),4]
    btb[c(9+i-5),8]=age.dat[i,4]*btb[c(9+i),4]
    btb[c(9+i-6),9]=age.dat[i,5]*btb[c(9+i),4]
    btb[c(9+i-7),10]=age.dat[i,6]*btb[c(9+i),4]
  }
}

btb$recruits=apply(btb[,6:10],1,sum,na.rm=T)
btb2=btb[12:54,] #keep years with full recruits - inc. 2019 brood cohort thats only missing the small number of 6-year recruits
btb2=btb2[complete.cases(btb2[,2:9]),]
btb2$logRS=log(btb2$recruits/btb2$spawners)

write.csv(btb2,'./data/broodtable_below.csv')
write.csv(btb,'./data/broodtable_below_full.csv')

#above
bta=data.frame(by=spn$year,spawners=as.numeric(gsub(',','',spn$above_lonesome)),catch=NA,runsize=NA,U=NA,r2=NA,r3=NA,r4=NA,r5=NA,r6=NA)
p.b=as.numeric(gsub(',','',spn$above_lonesome))/as.numeric(gsub(',','',spn$total_spawn))#proportion below
names(p.b)=spn$year
bta$catch=hvt$Catch[match(bta$by,hvt[,1])]*p.b[match(bta$by,names(p.b))]
bta$runsize[10:60]=apply(bta[10:60,2:3],1,sum)
bta$U=bta$catch/bta$runsize

tot.age=apply(ages[,2:6],2,sum)
p.age.avg=tot.age/sum(tot.age)
age2=ages[,2:7]
#scale each year to n=100, based on average proportions
for(i in 1:nrow(age2)){
  if(age2[i,6]<100){
    age2[i,1]=age2[i,1]+p.age.avg[1]*(100-age2[i,6])
    age2[i,2]=age2[i,2]+p.age.avg[2]*(100-age2[i,6])
    age2[i,3]=age2[i,3]+p.age.avg[3]*(100-age2[i,6])
    age2[i,4]=age2[i,4]+p.age.avg[4]*(100-age2[i,6])
    age2[i,5]=age2[i,5]+p.age.avg[5]*(100-age2[i,6])
  }
}
age2[,1:5]=apply(age2[,1:5],1:2,round)
age2[,6]=rowSums(age2[,1:5])
p.ages.adj=age2[,1:5]/age2[,6]
rownames(p.ages.adj)=ages[,1]

#make new dataframe and back-fill empty years with the overall avg
age.dat=data.frame(year=seq(1975,2025),p2=NA,p3=NA,p4=NA,p5=NA,p6=NA)
age.dat$p2=p.ages.adj$X2[match(age.dat$year,rownames(p.ages.adj))]
age.dat$p3=p.ages.adj$X3[match(age.dat$year,rownames(p.ages.adj))]
age.dat$p4=p.ages.adj$X4[match(age.dat$year,rownames(p.ages.adj))]
age.dat$p5=p.ages.adj$X5[match(age.dat$year,rownames(p.ages.adj))]
age.dat$p6=p.ages.adj$X6[match(age.dat$year,rownames(p.ages.adj))]

for(i in 1:nrow(age.dat)){
  if(is.na(age.dat[i,2])==T){
    #age-2 recruits
    bta[c(9+i-3),6]=p.age.avg[1]*bta[c(9+i),4]
    bta[c(9+i-4),7]=p.age.avg[2]*bta[c(9+i),4]
    bta[c(9+i-5),8]=p.age.avg[3]*bta[c(9+i),4]
    bta[c(9+i-6),9]=p.age.avg[4]*bta[c(9+i),4]
    bta[c(9+i-7),10]=p.age.avg[5]*bta[c(9+i),4]
  }else{
    bta[c(9+i-3),6]=age.dat[i,2]*bta[c(9+i),4]
    bta[c(9+i-4),7]=age.dat[i,3]*bta[c(9+i),4]
    bta[c(9+i-5),8]=age.dat[i,4]*bta[c(9+i),4]
    bta[c(9+i-6),9]=age.dat[i,5]*bta[c(9+i),4]
    bta[c(9+i-7),10]=age.dat[i,6]*bta[c(9+i),4]
  }
}

bta$recruits=apply(bta[,6:10],1,sum,na.rm=T)
bta2=bta[10:54,] #keep years with full recruits - inc. 2019 brood cohort thats only missing the small number of 6-year recruits
bta2$logRS=log(bta2$recruits/bta2$spawners)

write.csv(bta2,'./data/broodtable_above.csv')
write.csv(bta,'./data/broodtable_above_full.csv')
