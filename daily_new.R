source('functions/plot_func.R')
source("functions/bootstrap_func.R")
source("functions/calc_func.R")
source("functions/load_func.R")

library('tidyverse')
library('rlang')
#
lw=1.15#linewidth
ps=4#pointsize
prs = 1.2 # point-range size
txt_ax=13 # axis text
txt_leg=12 # legend text
txt_axtit = 15 #axes title text
# drastically decreased (from 10 to 30Hz).

dka="May19"
dly="May19"
#daily sums
x=load_sums(dka)
p = load_pars(dka)
t = load_trials(dka)
#iri = load_iri(dka)

## extras
t$validSamples=t$nSamples*t$inBoundsFrac

### PERFORMANCE (day)

## by targNum
trial_plot(t, inBoundsFrac, monkey, targetNum)
trial_plot(t, nRewardEvents, monkey, targetNum)
trial_plot(t, meanDistPx, monkey, targetNum)
trial_plot(t, isTracking, monkey, targetNum)

## by visibility
trial_plot(t, inBoundsFrac, monkey, targetVisibility)
trial_plot(t, nRewardEvents, monkey, targetVisibility)
trial_plot(t, meanDistPx, monkey, targetVisibility)
trial_plot(t, isTracking, monkey, targetVisibility)
# dist <- bootstrap_family_grouped(
#   t %>% filter(backgroundNoiseLvl!='NaN'),
#   value_prefix = "meanDistPx",
#   group_cols = c("monkey","target_num"),
#   count_prefix = "validSamples"
# )
# 
# pool_plot(
#   distXN,
#   meanDistPx,
#   monkey,
#   backgroundNoiseLvl
# )

### BIAS 
### TRACKING
###


## pick trials for tracking:
ts_trials=t$peakTrackFrac>.9 | t$peakTrackFrac<.1




##### CHAPTER 1: NEW (vs OLD) TASK EFFECTS ######

## Performance: 4 plot

# reward/s
#trial_plot(t, nRewardEvents, monkey, new)
day_plot(x, nRewardEvents) + 
  geom_vline(xintercept =as.Date("2026-05-08"), linetype='dashed', linewidth=lw)

# distance 
#trial_plot(t, meanDistPx, monkey, new)
x$meanDistDeg=px2deg(x$meanDistPx)
day_plot(x, meanDistDeg) + 
  geom_vline(xintercept =as.Date("2026-05-08"), linetype='dashed', linewidth=lw)

# inBounds (engagement!)
#trial_plot(t, inBoundsFrac, monkey, new)
day_plot(x, inBoundsFrac) + 
  geom_vline(xintercept =as.Date("2026-05-08"), linetype='dashed', linewidth=lw)

# isTrack
#trial_plot(t, isTracking, monkey, new)
day_plot(x, isTracking) + 
  geom_vline(xintercept =as.Date("2026-05-08"), linetype='dashed', linewidth=lw)


###

# first tracked
trial_plot(t, firstTrackPeakTarget, monkey, new)+
  geom_hline(yintercept = .5, linetype='dashed')
# day_plot(x, firstTrackPeakTarget) + 
#   geom_vline(xintercept =as.Date("2026-05-08"), linetype='dashed', linewidth=lw)


## sacTowards xx elongate this...
tx = t %>% pivot_longer(cols=c('saccToPeak', 'saccToOuter'), 
                        names_to='sacc_type', values_to='saccNum')
# trial_plot(tx %>% filter(new=='fast'), saccNum, monkey, sacc_type)
# trial_plot(tx%>% filter(new=='slow'),saccNum, monkey, sacc_type)
# Kaki making a lot less sacs...
tx %>% filter(monkey=='kaki') %>% group_by(date) %>% summarise(mean(saccNum, na.rm=T))
tx %>% filter(monkey=='lychee') %>% group_by(date) %>% summarise(mean(saccNum, na.rm=T))

sacc_day <- tx %>%
  group_by(monkey, date) %>%
  summarise(
    saccNum = mean(saccNum, na.rm = TRUE),
    .groups = "drop"
  )

ggplot(sacc_day, aes(x = date, y = saccNum, group = monkey, color = monkey)) +
  geom_line(linewidth = lw) +
  geom_point(size = ps) +
  facet_wrap(~ monkey) +
  theme_classic() +
  theme(
    axis.text = element_text(size = txt_ax),
    axis.title = element_text(size = txt_axtit),
    legend.text = element_text(size = txt_leg)
  ) +
  labs(x = "Date", y = "saccNum") +
  geom_vline(xintercept =as.Date("2026-05-08"), linetype='dashed', linewidth=lw)

# xx= x %>% pivot_longer(cols=c('saccToPeak', 'saccToOuter'), 
#                         names_to='sacc_type', values_to='saccNum')
# day_plot(xx, saccNum)+
#   #geom_hline(yintercept=0, linetype='dashed')#+
#  geom_vline(xintercept =as.Date("2026-05-08"), linetype='dashed', linewidth=lw)


## Quadrant occupancy bias
day_plot(x, gaussQuadBias)+ 
  geom_hline(yintercept = 0, linetype='dashed')+
  geom_vline(xintercept =as.Date("2026-05-08"), linetype='dashed', linewidth=lw)




## Target Selection?
ts <- bootstrap_family_grouped(
  t,
  value_prefix = "peakTrackFrac",
  group_cols = c("monkey", 'new'),
  count_prefix = "isTracking"
)
pool_plot(ts,peakTrackFrac,monkey, new)+
  geom_hline(yintercept = .5, linewidth=lw, linetype='dashed')

# by session...
# new
tss <- bootstrap_family_grouped(
  tnew,# %>% filter(sessionNo %in% c(1,2,3)),
  value_prefix = "peakTrackFrac",
  group_cols = c("monkey", "sessionNo"),
  count_prefix = "isTracking"
)
pool_plot(tss,peakTrackFrac,monkey, sessionNo, col = 'blue')+
  geom_hline(yintercept = .5, linewidth=lw, linetype='dashed')

# old
tsso <- bootstrap_family_grouped(
  tref,# %>% filter(sessionNo %in% c(1,2,3)),
  value_prefix = "peakTrackFrac",
  group_cols = c("monkey", "sessionNo"),
  count_prefix = "isTracking"
)
pool_plot(tsso,peakTrackFrac,monkey, sessionNo, col = 'blue')+
  geom_hline(yintercept = .5, linewidth=lw, linetype='dashed')

## tracking Error:



## tracking Bias:
x$rewardBias=px2deg(x$trackGaussSpecificBiasPx)
day_plot(x, rewardBias)+
  geom_hline(yintercept = 0, linetype='dashed')+
  geom_vline(xintercept =as.Date("2026-05-08"), linetype='dashed', linewidth=lw)
# trial_plot(t,trackBiasPx, monkey,backgroundNoiseLvl)
# trial_plot(t,trackScreenCenterBiasPx, monkey,backgroundNoiseLvl)
# trial_plot(t,trackGaussSpecificBiasPx, monkey,backgroundNoiseLvl)

# 
t$rewardBias = px2deg(t$trackGaussSpecificBiasPx)
rb <- bootstrap_family_grouped(
  t ,
  value_prefix = "rewardBias",
  group_cols = c("monkey","new"),
)
pool_plot(rb,rewardBias,monkey,new)+
  geom_hline(yintercept = 0, linetype='dashed')

# by sess
rbsn <- bootstrap_family_grouped(
  t %>% filter(new=='fast') ,
  value_prefix = "rewardBias",
  group_cols = c("monkey","sessionNo"),
)
pool_plot(rbsn,rewardBias,monkey,sessionNo, col='blue')+
  geom_hline(yintercept = 0, linetype='dashed')+
  ylim(c(0,.55))

rbso <- bootstrap_family_grouped(
  t%>% filter(new=='slow'),
  value_prefix = "rewardBias",
  group_cols = c("monkey","sessionNo"),
)
pool_plot(rbso,rewardBias,monkey,sessionNo, col='blue')+
  geom_hline(yintercept = 0, linetype='dashed')+
  ylim(c(0,.55))

## which first?
day_plot(x, firstTrackPeakTarget)+
  geom_hline(yintercept = 0.5, linetype='dashed')+
  geom_vline(xintercept =as.Date("2026-05-08"), linetype='dashed', linewidth=lw)

wf <- bootstrap_family_grouped(
  t ,
  value_prefix = "firstTrackPeakTarget",
  group_cols = c("monkey","new"),
)
pool_plot(wf,firstTrackPeakTarget,monkey,new)

# by sess
wfsn <- bootstrap_family_grouped(
  tnew ,
  value_prefix = "firstTrackPeakTarget",
  group_cols = c("monkey","sessionNo"),
)
pool_plot(wfsn,firstTrackPeakTarget,monkey,sessionNo, col='blue')+
  geom_hline(yintercept = 0.5, linetype='dashed')

rbso <- bootstrap_family_grouped(
  tref ,
  value_prefix = "firstTrackPeakTarget",
  group_cols = c("monkey","sessionNo"),
)
pool_plot(rbso,firstTrackPeakTarget,monkey,sessionNo, col='blue')+
  geom_hline(yintercept = 0.5, linetype='dashed')

## sacc to peak target
t$saccToAny = t$saccToPeak+t$saccToOuter
day_plot(x, saccPeakFrac)+
  geom_hline(yintercept = 0.5, linetype='dashed')+
  geom_vline(xintercept =as.Date("2026-05-08"), linetype='dashed', linewidth=lw)

sp <- bootstrap_family_grouped(
  t ,
  value_prefix = "saccPeakFrac",
  count_prefix = "saccToAny",
  group_cols = c("monkey","new"),
)
pool_plot(sp,saccPeakFrac,monkey,new, keep_fct_labels = T)+
  geom_hline(yintercept = 0.5, linetype='dashed')

# by sess
spsn <- bootstrap_family_grouped(
  tnew ,
  value_prefix = "saccPeakFrac",
  group_cols = c("monkey","sessionNo"),
)
pool_plot(spsn,saccPeakFrac,monkey,sessionNo, col='blue')+
  geom_hline(yintercept = 0.5, linetype='dashed')

spso <- bootstrap_family_grouped(
  tref ,
  value_prefix = "saccPeakFrac",
  group_cols = c("monkey","sessionNo"),
)
pool_plot(spso,saccPeakFrac,monkey,sessionNo, col='blue')+
  geom_hline(yintercept = 0.5, linetype='dashed')






##### CHAPTER 2: DIFFICULTY MANIPULATIONS ########

coh_lvls= c(.35,.65,.95)
vis_lvls=c(.7,.8,.9)

#extra...
vis_lvls=unique(t$targetVisibility)
## reward
trial_plot(t %>% filter(coherence %in% coh_lvls), 
           nRewardEvents, monkey, coherence, col='red') +
   ylim(c(9.0, 16.0))
trial_plot(t %>% filter(targetVisibility %in% vis_lvls), 
           nRewardEvents, monkey, targetVisibility, col='green')+
  ylim(c(9.0, 16))

## valid..
trial_plot(t %>% filter(coherence %in% coh_lvls),
                        inBoundsFrac, monkey, coherence, col='red')+
  ylim(c(.55, .85))
trial_plot(t %>% filter(targetVisibility %in% vis_lvls),
           inBoundsFrac, monkey, targetVisibility, col='green')+
  ylim(c(.55, .85))
#trial_plot(t,inBoundsFrac, monkey, imageName)


## distance
#by coherence...
t$validSamples=t$nSamples*t$inBoundsFrac
t$meanDistDeg=px2deg(t$meanDistPx)
distC <- bootstrap_family_grouped(
  t %>% filter(coherence %in% coh_lvls),# %>% filter(monkey=='lychee'),
  value_prefix = "meanDistDeg",
  group_cols = c("monkey","coherence"),
  count_prefix = "validSamples"
)
pool_plot(
  distC,
  meanDistDeg,
  monkey,
  coherence,  col='red'
)+ylim(c(3.9, 5.25))

# by visibility
t$meanDistDeg = px2deg(t$meanDistPx)
t$validSamples=t$nSamples*t$inBoundsFrac
distV <- bootstrap_family_grouped(
  t %>% 
    filter(backgroundNoiseLvl!=0)%>% 
    filter(targetVisibility %in% vis_lvls),
  value_prefix = "meanDistDeg",
  group_cols = c("monkey","targetVisibility"),
  count_prefix = "validSamples"
)

pool_plot(
  distV,
  meanDistDeg,
  monkey,
  targetVisibility,  col='green'
)+ylim(c(3.8, 5.25))

#by image
t$imageName=as_factor(t$imageName)
distI <- bootstrap_family_grouped(
  t %>% 
    filter(backgroundNoiseLvl!=0) %>%
    filter(monkey=='kaki'),
  value_prefix = "meanDistPx",
  group_cols = c("monkey","imageName"),
  count_prefix = "validSamples"
)

pool_plot(
  distI,
  meanDistPx,
  monkey,
  imageName
)

##capture
#by coherence
capC <- bootstrap_family_grouped(
  t %>% 
    filter(coherence %in% coh_lvls),
  value_prefix = "stepCaptureProb",
  group_cols = c("monkey","coherence"),
  count_prefix = "nCapturedSteps"
)
pool_plot(capC,stepCaptureProb,monkey,coherence, col='red')+
  ylim(.14,.235)

#by visibility
capV <- bootstrap_family_grouped(
  t %>% filter(targetVisibility %in% vis_lvls) %>% 
    filter(backgroundNoiseLvl!=0),
  value_prefix = "stepCaptureProb",
  group_cols = c("monkey","targetVisibility"),
  count_prefix = "nCapturedSteps"
)
pool_plot(capV, stepCaptureProb,monkey,targetVisibility,
          col='green')+
  ylim(.14,.235)


# #by image
# capI <- bootstrap_family_grouped(
#   t %>% filter(),
#   value_prefix = "stepCaptureProb",
#   group_cols = c("monkey","imageName"),
#   count_prefix = "nCapturedSteps"
# )
# pool_plot(capI,stepCaptureProb,monkey,imageName)


###tracking...

##isTracking
tracC <- bootstrap_family_grouped(
  t %>%  filter(coherence %in% coh_lvls),
  value_prefix = "isTracking",
  group_cols = c("monkey","coherence"),
  count_prefix = "inBoundsFrac"
)
pool_plot(tracC,isTracking,monkey,coherence, col='red')+
  ylim(c(.3, .53))

### visib..
tracV <- bootstrap_family_grouped(
  t %>% 
    filter(targetVisibility %in% vis_lvls) %>% 
    filter(backgroundNoiseLvl!=0),
  value_prefix = "isTracking",
  group_cols = c("monkey","targetVisibility"),
  count_prefix = "inBoundsFrac"
)
pool_plot(tracV,isTracking,monkey,targetVisibility, col='green')+
  ylim(c(.3, .53))


tracI <- bootstrap_family_grouped(
  t %>% filter(backgroundNoiseLvl!='NaN'),
  value_prefix = "isTracking",
  group_cols = c("monkey","imageName"),
  count_prefix = "inBoundsFrac"
)
pool_plot(tracI,isTracking,monkey,imageName)

# ##error:
# 
# #by coh
t$trackErrorDeg = px2deg(t$trackErrorPx)
# errC <- bootstrap_family_grouped(
#   t %>% filter(coherence %in% coh_lvls),
#   value_prefix = "trackErrorDeg",
#   group_cols = c("monkey","coherence")
#   )
# 
# pool_plot(
#   errC,# %>% filter(variable=='trackErrorPx'),
#   trackErrorDeg,
#   monkey,
#   coherence, col='red'
# )
# 
# # by vis...
errV <- bootstrap_family_grouped(
  t %>% filter(targetVisibility %in% vis_lvls),
  value_prefix = "trackErrorDeg",
  group_cols = c("monkey","targetVisibility")
)

pool_plot(
  errV,# %>% filter(variable=='trackErrorPx'),
  trackErrorDeg,
  monkey,
  targetVisibility,col='green'
)
# 
# 
# #by image
# errI <- bootstrap_family_grouped(
#   t,
#   value_prefix = "trackErrorPx",
#   group_cols = c("monkey","imageName")
# )
# 
# pool_plot(
#   errI,# %>% filter(variable=='trackErrorPx'),
#   trackErrorPx,
#   monkey,
#   imageName
# )

### bias

##selection bias
tsC <- bootstrap_family_grouped(
  t%>% filter(coherence %in% coh_lvls),,
  value_prefix = "peakTrackFrac",
  group_cols = c("monkey", 'coherence'),
  count_prefix = "isTracking"
)
pool_plot(tsC,peakTrackFrac,monkey, coherence, col='red')+
  geom_hline(yintercept = .5, linewidth=lw, linetype='dashed')+
  ylim(c(.5, .81))

tsV <- bootstrap_family_grouped(
  t%>% filter(targetVisibility %in% vis_lvls),,
  value_prefix = "peakTrackFrac",
  group_cols = c("monkey", 'targetVisibility'),
  count_prefix = "isTracking"
)
pool_plot(tsV,peakTrackFrac,monkey, targetVisibility, col='green')+
  geom_hline(yintercept = .5, linewidth=lw, linetype='dashed')


## tracking bias
#by coh
biaC <- bootstrap_family_grouped(
  t %>% filter(coherence %in% coh_lvls),
  value_prefix = "rewardBias",
  group_cols = c("monkey","coherence")
)

pool_plot(
  biaC,# %>% filter(variable=='trackErrorPx'),
  rewardBias,
  monkey,
  coherence, col='red'
) + ylim(c(-0.05, .5))+
  geom_hline(yintercept=0, linetype='dashed')

biaV <- bootstrap_family_grouped(
  t %>% filter(targetVisibility %in% vis_lvls),
  value_prefix = "rewardBias",
  group_cols = c("monkey","targetVisibility")
)

pool_plot(
  biaV,# %>% filter(variable=='trackErrorPx'),
  rewardBias,
  monkey,
  targetVisibility, col='green'
)+
  geom_hline(yintercept=0, linetype='dashed')+ ylim(c(-0.05, .5))


#by image
# biaI <- bootstrap_family_grouped(
#   t %>% filter(),
#   value_prefix = "rewardBias",
#   group_cols = c("monkey","imageName")
# )
# 
# pool_plot(
#   biaI,# %>% filter(variable=='trackErrorPx'),
#   rewardBias,
#   monkey,
#   imageName
# )

