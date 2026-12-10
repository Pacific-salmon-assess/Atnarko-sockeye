#full spawners
bt=read.csv('./data/broodtable.csv')

df=data.frame(R=bt$recruits,S=bt$spawners,logRS=bt$logRS,by=bt$by)
f1=samEst::ricker_TMB(df,ac=T)

jpeg("./figures/total_sr_static.jpg",width=8,height=12,res=1000,units='in')
samEst::static_sr_plot(df,f1,plot.params=T)
dev.off()

f2a=samEst::ricker_rw_TMB(data=df,tv.par='a')
jpeg("./figures/total_sr_rw.jpg",width=8,height=12,res=1000,units='in')
samEst::rw_sr_plot(df,f2a)
dev.off()

f2b=samEst::ricker_rw_TMB(data=df,tv.par='b')
jpeg("./figures/total_sr_rw_smax.jpg",width=8,height=12,res=1000,units='in')
samEst::rw_sr_plot(df,f2b)
dev.off()

f2hmma=samEst::ricker_hmm_TMB(data=df,tv.par='a')
jpeg("./figures/total_sr_hmm_prod.jpg",width=8,height=12,res=1000,units='in')
hmm_sr_plot(df,f2hmma)
dev.off()

f2hmmb=samEst::ricker_hmm_TMB(data=df,tv.par='b')
jpeg("./figures/total_sr_hmm_smax.jpg",width=8,height=12,res=1000,units='in')
hmm_sr_plot(df,f2hmmb)
dev.off()


f3b=samEst::ricker_hmm_stan(data=df,tv.par='a',k_regime=2,chains=6)
f3bt=samEst::ricker_hmm_stan(data=df,tv.par='both',k_regime=2,chains=6)

#below spawners
btb=read.csv('./data/broodtable_below.csv')

dfb=data.frame(R=btb$recruits,S=btb$spawners,logRS=btb$logRS,by=btb$by)
f1=samEst::ricker_TMB(dfb,ac=T)
jpeg("./figures/below_sr_static.jpg",width=8,height=12,res=1000,units='in')
samEst::static_sr_plot(dfb,f1,plot.params=T,title='Below Lonesome (River-type)')
dev.off()

f2a=samEst::ricker_rw_TMB(data=dfb,tv.par='a')
jpeg("./figures/below_sr_rw_prod.jpg",width=8,height=12,res=1000,units='in')
samEst::rw_sr_plot(dfb,f2a,title='Below Lonesome (River-type)')
dev.off()

f2b=samEst::ricker_rw_TMB(data=dfb,tv.par='b')
jpeg("./figures/total_sr_rw_smax.jpg",width=8,height=12,res=1000,units='in')
samEst::rw_sr_plot(dfb,f2b,title='Below Lonesome (River-type)')
dev.off()

#above spawners
bta=read.csv('./data/broodtable_above.csv')

dfa=data.frame(R=bta$recruits,S=bta$spawners,logRS=bta$logRS,by=bta$by)

f1=samEst::ricker_TMB(dfa,ac=T)
jpeg("./figures/above_sr_static.jpg",width=8,height=12,res=1000,units='in')
samEst::static_sr_plot(dfa,f1,plot.params=T,title='Above Lonesome (Lake-type)')
dev.off()

f2a=samEst::ricker_rw_TMB(data=dfa,tv.par='a')
jpeg("./figures/above_sr_rw_prod.jpg",width=8,height=12,res=1000,units='in')
samEst::rw_sr_plot(dfa,f2a,title='Above Lonesome (Lake-type)')
dev.off()

f2b=samEst::ricker_rw_TMB(data=df,tv.par='b')
rw_sr_plot(dfa,f2b,title='Above Lonesome (Lake-type)')
