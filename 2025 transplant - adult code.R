library(car)
library(lme4)
library(lmerTest)
library(AICcmodavg)
library(emmeans)
library(visreg)


### read data
transp <- read.csv('2025.transp.csv')

## create separate dataframes for dragonflies and damselflies
drags <- transp[which(transp$Suborder == 'Dragonfly '),]
head(drags)

dams <- transp[which(transp$Suborder == 'Damselfly '), ]
head(dams)

### CCRT 

##dragonflies
# do we need the blocking variable?
drags.ccrt00a <- lmer(log(Wake.up.time) ~ Site*collect +  (1|Block) + (1|Species), data = drags)
drags.ccrt00b <- lmer(log(Wake.up.time) ~ Site*collect + (1|Species), data = drags)
d.ccrt.nulls <- list(drags.ccrt00a, drags.ccrt00b)
aictab(cand.set = d.ccrt.nulls) # we don't

# Model selection based on AICc:

     # K   AICc Delta_AICc AICcWt Cum.Wt Res.LL
# Mod2 6 104.81       0.00   0.67   0.67 -45.17
# Mod1 7 106.26       1.44   0.33   1.00 -44.43


drags.ccrt01 <- lmer(log(Wake.up.time) ~ Site*collect + (1|Species), data = drags, REML = FALSE)
drags.ccrt02 <- lmer(log(Wake.up.time) ~ Site + collect + (1|Species), data = drags, REML = FALSE)
drags.ccrt03 <- lmer(log(Wake.up.time) ~ collect  + (1|Species), data = drags, REML = FALSE)
drags.ccrt04 <- lmer(log(Wake.up.time) ~ Site  + (1|Species), data = drags, REML = FALSE)
drags.ccrt05 <- lmer(log(Wake.up.time) ~ 1  + (1|Species), data = drags, REML = FALSE)
drags.ccrt.mods <- list(drags.ccrt01, drags.ccrt02, drags.ccrt03, drags.ccrt04, drags.ccrt05)
drags.ccrt.names <- c('interaction', 'main effects', 'collect', 'rear', 'intercept')
drags.ccrt.tab <- aictab(cand.set = drags.ccrt.mods, modnames = drags.ccrt.names)
drags.ccrt.tab

# Model selection based on AICc:

             # K   AICc Delta_AICc AICcWt Cum.Wt     LL
# main effects 5  99.47       0.00   0.45   0.45 -43.88
# collect      4 100.50       1.03   0.27   0.72 -45.69
# interaction  6 100.60       1.13   0.26   0.97 -43.07
# intercept    3 106.37       6.90   0.01   0.99 -49.86
# rear         4 106.84       7.38   0.01   1.00 -48.87


evidence(drags.ccrt.tab, model.high = 'main effects', model.low = 'collect') # 1.67
evidence(drags.ccrt.tab, model.high = 'main effects', model.low = 'interaction') # 1.76
evidence(drags.ccrt.tab, model.high = 'main effects', model.low = 'intercept') # 31.49
evidence(drags.ccrt.tab, model.high = 'main effects', model.low = 'rear') # 39.96

## best model
drags.ccrt02b <- lmer(log(Wake.up.time) ~ collect + Site + (1|Species), data = drags, REML = TRUE)
emmeans(drags.ccrt02b, pairwise ~ collect, infer = c(TRUE, TRUE), level = 0.9)$contrast
 # contrast   estimate    SE   df lower.CL upper.CL t.ratio p.value
 # high - low    -1.36 0.317 1.85    -2.34   -0.378  -4.280  0.0578

# Results are averaged over the levels of: Site 
# Degrees-of-freedom method: kenward-roger 
# Results are given on the log (not the response) scale. 
# Confidence level used: 0.9 

emmeans(drags.ccrt02b, pairwise ~ Site, infer = c(TRUE, TRUE), level = 0.9)$contrast
 # contrast        estimate    SE   df lower.CL upper.CL t.ratio p.value
 # Chatfield - MRS   -0.447 0.241 37.5   -0.854  -0.0414  -1.858  0.0710

# Results are averaged over the levels of: collect 
# Degrees-of-freedom method: kenward-roger 
# Results are given on the log (not the response) scale. 
# Confidence level used: 0.9 

## other good model
drags.ccrt03b <- lmer(log(Wake.up.time) ~ collect + (1|Species), data = drags, REML = TRUE)
emmeans(drags.ccrt03b, pairwise ~ collect, infer = c(TRUE, TRUE), level = 0.9)$contrast
 # contrast   estimate   SE   df lower.CL upper.CL t.ratio p.value
 # high - low     -1.4 0.33 1.77    -2.45   -0.343  -4.231  0.0633

# Degrees-of-freedom method: kenward-roger 
# Results are given on the log (not the response) scale. 
# Confidence level used: 0.9 



##### damselflies
# do we need the blocking variable?
dams.ccrt00a <- lmer(log(Wake.up.time) ~ Site*collect +  (1|Block) + (1|Species), data = dams)
dams.ccrt00b <- lmer(log(Wake.up.time) ~ Site*collect +  (1|Species), data = dams)
dams.ccrt.nulls <- list(dams.ccrt00a, dams.ccrt00b)
aictab(cand.set = dams.ccrt.nulls) # we don't
# Model selection based on AICc:

     # K   AICc Delta_AICc AICcWt Cum.Wt  Res.LL
# Mod2 6 246.78       0.00   0.76   0.76 -116.97
# Mod1 7 249.07       2.29   0.24   1.00 -116.97


## model set
dams.ccrt01 <- lmer(log(Wake.up.time) ~ Site*collect + (1|Species), data = dams, REML = FALSE)
dams.ccrt02 <- lmer(log(Wake.up.time) ~ Site + collect + (1|Species), data = dams, REML = FALSE)
dams.ccrt03 <- lmer(log(Wake.up.time) ~ collect + (1|Species), data = dams, REML = FALSE)
dams.ccrt04 <- lmer(log(Wake.up.time) ~ Site + (1|Species), data = dams, REML = FALSE)
dams.ccrt05 <- lmer(log(Wake.up.time) ~ 1 + (1|Species), data = dams, REML = FALSE)
dams.ccrt.mods <- list(dams.ccrt01, dams.ccrt02, dams.ccrt03, dams.ccrt04, dams.ccrt05)
dams.ccrt.names <- c('interaction', 'main effects', 'collect', 'rear', 'intercept')
dams.ccrt.tab <- aictab(cand.set = dams.ccrt.mods, modnames = dams.ccrt.names)
dams.ccrt.tab

# Model selection based on AICc:

             # K   AICc Delta_AICc AICcWt Cum.Wt      LL
# intercept    3 236.77       0.00   0.29   0.29 -115.27
# rear         4 236.77       0.00   0.29   0.58 -114.19
# collect      4 237.69       0.92   0.18   0.76 -114.65
# main effects 5 238.49       1.72   0.12   0.88 -113.95
# interaction  6 238.51       1.74   0.12   1.00 -112.84

evidence(dams.ccrt.tab, model.high = 'intercept', model.low = 'rear') # 1
evidence(dams.ccrt.tab, model.high = 'rear', model.low = 'collect') # 1.59
evidence(dams.ccrt.tab, model.high = 'rear', model.low = 'main effects') # 2.36
evidence(dams.ccrt.tab, model.high = 'rear', model.low = 'interaction') # 2.39


# intercept, rearing site, and interaction models approx equiv. These models are basically all the same

# best-ish model
dams.ccrt04b <- lmer(log(Wake.up.time) ~ Site + (1|Species), data = dams, REML = TRUE)
emmeans(dams.ccrt04b, pairwise ~ Site, infer = c(TRUE, TRUE), level = 0.9)$contrast
 # contrast        estimate    SE  df lower.CL upper.CL t.ratio p.value
 # Chatfield - MRS    0.199 0.137 106  -0.0284    0.426   1.452  0.1493

# Degrees-of-freedom method: kenward-roger 
# Results are given on the log (not the response) scale. 
# Confidence level used: 0.9 



############# hypoxia
##dragonflies
# do we need the blocking variable?
drags.hypo00a <- lmer(log(Flight.time) ~ Site*collect +  (1|Block) + (1|Species), data = drags)
drags.hypo00b <- lmer(log(Flight.time) ~ Site*collect +  (1|Species), data = drags)
d.hypo.nulls <- list(drags.hypo00a, drags.hypo00b)
aictab(cand.set = d.hypo.nulls) # we don't
# Model selection based on AICc:

     # K  AICc Delta_AICc AICcWt Cum.Wt Res.LL
# Mod2 6 97.04       0.00   0.81   0.81 -41.29
# Mod1 7 99.96       2.92   0.19   1.00 -41.29


## model set
drags.hyp01 <- lmer(log(Flight.time) ~ Site*collect + (1|Species), data = drags, REML = FALSE)
drags.hyp02 <- lmer(log(Flight.time) ~ Site + collect + (1|Species), data = drags, REML = FALSE)
drags.hyp03 <- lmer(log(Flight.time) ~ collect + (1|Species), data = drags, REML = FALSE)
drags.hyp04 <- lmer(log(Flight.time) ~ Site + (1|Species), data = drags, REML = FALSE)
drags.hyp05 <- lmer(log(Flight.time) ~ 1  +  (1|Species), data = drags, REML = FALSE)
drags.hyp.mods <- list(drags.hyp01, drags.hyp02, drags.hyp03, drags.hyp04, drags.hyp05)
drags.hyp.names <- c('interaction', 'main effects', 'collect', 'rear', 'intercept')
drags.hyp.tab <- aictab(cand.set = drags.hyp.mods, modnames = drags.hyp.names)
drags.hyp.tab

# Model selection based on AICc:

             # K  AICc Delta_AICc AICcWt Cum.Wt     LL
# interaction  6 93.21       0.00   0.32   0.32 -39.37
# collect      4 93.32       0.11   0.30   0.63 -42.10
# main effects 5 94.35       1.14   0.18   0.81 -41.32
# intercept    3 95.20       1.99   0.12   0.93 -44.27
# rear         4 96.17       2.97   0.07   1.00 -43.53

evidence(drags.hyp.tab, model.high = 'interaction', model.low = 'collect') # 1.06
evidence(drags.hyp.tab, model.high = 'interaction', model.low = 'main effects') # 1.77
evidence(drags.hyp.tab, model.high = 'interaction', model.low = 'intercept') # 2.7
evidence(drags.hyp.tab, model.high = 'interaction', model.low = 'rear') # 4.4

## interaction and collect are similar. main effects also decent

# best model - interaction
drags.hyp01b <- lmer(log(Flight.time) ~ Site*collect + (1|Species), data = drags, REML = TRUE)
emmeans(drags.hyp01b, pairwise ~ collect|Site, infer = c(TRUE, TRUE))$contrast
# Site = Chatfield:
 # contrast   estimate    SE    df lower.CL upper.CL t.ratio p.value
 # high - low    1.226 0.478 14.03    0.201     2.25   2.565  0.0224

# Site = MRS:
 # contrast   estimate    SE    df lower.CL upper.CL t.ratio p.value
 # high - low    0.367 0.453  7.22   -0.697     1.43   0.811  0.4433

# Degrees-of-freedom method: kenward-roger 
# Results are given on the log (not the response) scale. 
# Confidence level used: 0.95 

emmeans(drags.hyp01b, pairwise ~ Site|collect, infer = c(TRUE, TRUE))
# collect = high:
 # contrast        estimate    SE   df lower.CL upper.CL t.ratio p.value
 # Chatfield - MRS   0.0726 0.259 34.8   -0.453   0.5985   0.280  0.7809

# collect = low:
 # contrast        estimate    SE   df lower.CL upper.CL t.ratio p.value
 # Chatfield - MRS  -0.7861 0.340 35.5   -1.476  -0.0967  -2.314  0.0266

# Degrees-of-freedom method: kenward-roger 
# Results are given on the log (not the response) scale. 
# Confidence level used: 0.95 


# second best model
drags.hyp03b <- lmer(log(Flight.time) ~ collect + (1|Species), data = drags, REML = TRUE)
emmeans(drags.hyp03b, pairwise ~ collect, infer = c(TRUE, TRUE), level = 0.9)$contrast
 # contrast   estimate    SE   df lower.CL upper.CL t.ratio p.value
 # high - low    0.737 0.435 5.92    -0.11     1.58   1.695  0.1417

# Degrees-of-freedom method: kenward-roger 
# Results are given on the log (not the response) scale. 
# Confidence level used: 0.9 




####damselflies
# do we need the blocking variable?
dams.hypo00a <- lmer(log(Flight.time) ~ Site*collect + (1|Block) + (1|Species), data = dams)
dams.hypo00b <- lmer(log(Flight.time) ~ Site*collect + (1|Species), data = dams)
dams.hypo.nulls <- list(dams.hypo00a, dams.hypo00b)
aictab(cand.set = dams.hypo.nulls) # we don't
# Model selection based on AICc:

     # K   AICc Delta_AICc AICcWt Cum.Wt Res.LL
# Mod2 6 178.68        0.0   0.76   0.76 -82.91
# Mod1 7 180.98        2.3   0.24   1.00 -82.91


## model set
dams.hyp01 <- lmer(log(Flight.time) ~ Site*collect + (1|Species), data = dams, REML = FALSE)
dams.hyp02 <- lmer(log(Flight.time) ~ Site + collect + (1|Species), data = dams, REML = FALSE)
dams.hyp03 <- lmer(log(Flight.time) ~ collect + (1|Species), data = dams, REML = FALSE)
dams.hyp04 <- lmer(log(Flight.time) ~ Site + (1|Species), data = dams, REML = FALSE)
dams.hyp05 <- lmer(log(Flight.time) ~ 1  +  (1|Species), data = dams, REML = FALSE)
dams.hyp.mods <- list(dams.hyp01, dams.hyp02, dams.hyp03, dams.hyp04, dams.hyp05)
dams.hyp.names <- c('interaction', 'main effects', 'collect', 'rear', 'intercept')
dams.hyp.tab <- aictab(cand.set = dams.hyp.mods, modnames = dams.hyp.names)
dams.hyp.tab

# Model selection based on AICc:

             # K   AICc Delta_AICc AICcWt Cum.Wt     LL
# rear         4 168.00       0.00   0.37   0.37 -79.80
# intercept    3 168.64       0.64   0.27   0.64 -81.20
# interaction  6 169.99       1.99   0.14   0.77 -78.56
# main effects 5 170.15       2.15   0.13   0.90 -79.77
# collect      4 170.55       2.55   0.10   1.00 -81.08


evidence(dams.hyp.tab, model.high = 'rear', model.low = 'intercept') # 1.37
evidence(dams.hyp.tab, model.high = 'rear', model.low = 'interaction') # 2.7
evidence(dams.hyp.tab, model.high = 'rear', model.low = 'main effects') # 2.93
evidence(dams.hyp.tab, model.high = 'rear', model.low = 'collect') # 3.58

## most of these models are pretty similar

# best model
dams.hyp04b <- lmer(log(Flight.time) ~ Site + (1|Species), data = dams, REML = TRUE)
emmeans(dams.hyp04b, pairwise ~ Site, infer = c(TRUE, TRUE), level = 0.9)$contrast
 # contrast        estimate    SE  df lower.CL upper.CL t.ratio p.value
 # Chatfield - MRS   -0.181 0.105 102   -0.356 -0.00599  -1.717  0.0891

# Degrees-of-freedom method: kenward-roger 
# Results are given on the log (not the response) scale. 
# Confidence level used: 0.9 




######## body mass

######dragonflies first
drags.mass00a <- lmer(log(Mass) ~ Site*collect +  (1|Block) + (1|Species), data = drags)
drags.mass00b <- lmer(log(Mass) ~ Site*collect + (1|Species), data = drags)
d.mass.nulls <- list(drags.mass00a, drags.mass00b)
aictab(cand.set = d.mass.nulls)
# Model selection based on AICc:

     # K  AICc Delta_AICc AICcWt Cum.Wt Res.LL
# Mod2 6 30.39       0.00   0.78   0.78   -8.4
# Mod1 7 32.96       2.57   0.22   1.00   -8.4


drags.mass01 <- lmer(log(Mass) ~ Site*collect + (1|Species), data = drags, REML = FALSE)
drags.mass02 <- lmer(log(Mass) ~ Site + collect + (1|Species), data = drags, REML = FALSE)
drags.mass03 <- lmer(log(Mass) ~ collect + (1|Species), data = drags, REML = FALSE)
drags.mass04 <- lmer(log(Mass) ~ Site + (1|Species), data = drags, REML = FALSE)
drags.mass05 <- lmer(log(Mass) ~ 1  + (1|Species), data = drags, REML = FALSE)
drags.mass.mods <- list(drags.mass01, drags.mass02, drags.mass03, drags.mass04, drags.mass05)
drags.mass.names <- c('interaction', 'main effects', 'collect', 'rear', 'intercept')
drags.mass.tab <- aictab(cand.set = drags.mass.mods, modnames = drags.mass.names)
drags.mass.tab

# Model selection based on AICc:

             # K  AICc Delta_AICc AICcWt Cum.Wt    LL
# intercept    3 15.56       0.00   0.49   0.49 -4.57
# rear         4 17.23       1.67   0.21   0.71 -4.25
# collect      4 17.42       1.86   0.19   0.90 -4.34
# main effects 5 19.29       3.73   0.08   0.98 -4.09
# interaction  6 21.77       6.21   0.02   1.00 -4.09


evidence(drags.mass.tab, model.high = 'intercept', model.low = 'rear') # 2.31
evidence(drags.mass.tab, model.high = 'intercept', model.low = 'collect') # 2.53
evidence(drags.mass.tab, model.high = 'intercept', model.low = 'main effects') # 6.47
evidence(drags.mass.tab, model.high = 'intercept', model.low = 'interaction') # 22.28

drags.mass04b <- lmer(log(Mass) ~ Site + (1|Species), data = drags, REML = TRUE)
emmeans(drags.mass04b, pairwise ~ Site, infer = c(TRUE, TRUE))$contrast
 # contrast        estimate     SE   df lower.CL upper.CL t.ratio p.value
 # Chatfield - MRS  -0.0467 0.0584 52.6   -0.164   0.0705  -0.800  0.4273

# Degrees-of-freedom method: kenward-roger 
# Results are given on the log (not the response) scale. 
# Confidence level used: 0.95



#### damselfly body mass
dams.mass00a <- lmer(log(Mass) ~ Site*collect +  (1|Block) + (1|Species), data = dams)
dams.mass00b <- lmer(log(Mass) ~ Site*collect + (1|Species), data = dams)
dams.mass.nulls <- list(dams.mass00a, dams.mass00b)
aictab(cand.set = dams.mass.nulls)

# Model selection based on AICc:

     # K  AICc Delta_AICc AICcWt Cum.Wt Res.LL
# Mod2 6 22.85       0.00   0.75   0.75  -5.07
# Mod1 7 25.09       2.24   0.25   1.00  -5.07

dams.mass01 <- lmer(log(Mass) ~ Site*collect + (1|Species), data = dams, REML = FALSE)
dams.mass02 <- lmer(log(Mass) ~ Site + collect + (1|Species), data = dams, REML = FALSE)
dams.mass03 <- lmer(log(Mass) ~ collect + (1|Species), data = dams, REML = FALSE)
dams.mass04 <- lmer(log(Mass) ~ Site + (1|Species), data = dams, REML = FALSE)
dams.mass05 <- lmer(log(Mass) ~ 1  + (1|Species), data = dams, REML = FALSE)
dams.mass.mods <- list(dams.mass01, dams.mass02, dams.mass03, dams.mass04, dams.mass05)
dams.mass.names <- c('interaction', 'main effects', 'collect', 'rear', 'intercept')
dams.mass.tab <- aictab(cand.set = dams.mass.mods, modnames = dams.mass.names)
dams.mass.tab

# Model selection based on AICc:

             # K AICc Delta_AICc AICcWt Cum.Wt    LL
# collect      4 6.41       0.00   0.43   0.43  0.96
# main effects 5 7.68       1.27   0.23   0.65  1.41
# rear         4 8.79       2.38   0.13   0.78 -0.23
# interaction  6 8.89       2.48   0.12   0.91  1.91
# intercept    3 9.49       3.08   0.09   1.00 -1.65


evidence(dams.mass.tab, model.high = 'collect', model.low = 'main effects') # 1.89
evidence(dams.mass.tab, model.high = 'collect', model.low = 'rear') # 3.29
evidence(dams.mass.tab, model.high = 'collect', model.low = 'interaction') # 3.46
evidence(dams.mass.tab, model.high = 'collect', model.low = 'intercept') # 4.68


# best model
dams.mass03b <- lmer(log(Mass) ~ collect + (1|Species), data = dams, REML = TRUE)
emmeans(dams.mass03b, pairwise ~ collect, infer = c(TRUE, TRUE))$contrasts
#  contrast   estimate     SE  df lower.CL upper.CL t.ratio p.value
 # high - low    0.123 0.0528 123   0.0183    0.227   2.326  0.0217

# Degrees-of-freedom method: kenward-roger 
# Results are given on the log (not the response) scale. 
# Confidence level used: 0.95

# Second best model
dams.mass02b <- lmer(log(Mass) ~ collect + Site + (1|Species), data = dams, REML = TRUE)
emmeans(dams.mass02b, pairwise ~ Site, infer = c(TRUE, TRUE))$contrasts
 # contrast        estimate     SE  df lower.CL upper.CL t.ratio p.value
 # Chatfield - MRS   0.0445 0.0466 121  -0.0478    0.137   0.955  0.3416

# Results are averaged over the levels of: collect 
# Degrees-of-freedom method: kenward-roger 
# Results are given on the log (not the response) scale. 
# Confidence level used: 0.95

########### wing loading
# dragonflies
drags.load00a <- lmer(log(Wing.loading) ~ Site*collect +  (1|Block) + (1|Species), data = drags)
drags.load00b <- lmer(log(Wing.loading) ~ Site*collect + (1|Species), data = drags)
d.load.nulls <- list(drags.load00a, drags.load00b)
aictab(cand.set = d.load.nulls)

# Model selection based on AICc:

     # K  AICc Delta_AICc AICcWt Cum.Wt Res.LL
# Mod2 6 12.77       0.00   0.78   0.78   0.41
# Mod1 7 15.34       2.57   0.22   1.00   0.41

drags.load01 <- lmer(log(Wing.loading) ~ Site*collect + (1|Species), data = drags, REML = FALSE)
drags.load02 <- lmer(log(Wing.loading) ~ Site + collect + (1|Species), data = drags, REML = FALSE)
drags.load03 <- lmer(log(Wing.loading) ~ collect + (1|Species), data = drags, REML = FALSE)
drags.load04 <- lmer(log(Wing.loading) ~ Site + (1|Species), data = drags, REML = FALSE)
drags.load05 <- lmer(log(Wing.loading) ~ 1  + (1|Species), data = drags, REML = FALSE)
drags.load.mods <- list(drags.load01, drags.load02, drags.load03, drags.load04, drags.load05)
drags.load.names <- c('interaction', 'main effects', 'collect', 'rear', 'intercept')
drags.load.tab <- aictab(cand.set = drags.load.mods, modnames = drags.load.names)
drags.load.tab

# Model selection based on AICc:

             # K  AICc Delta_AICc AICcWt Cum.Wt   LL
# intercept    3 -4.18       0.00   0.52   0.52 5.31
# rear         4 -2.34       1.85   0.21   0.73 5.53
# collect      4 -2.08       2.10   0.18   0.91 5.40
# main effects 5 -0.10       4.08   0.07   0.98 5.61
# interaction  6  2.01       6.20   0.02   1.00 5.79


evidence(drags.load.tab, model.high = 'intercept', model.low = 'rear') # 2.52
evidence(drags.load.tab, model.high = 'intercept', model.low = 'collect') # 2.86
evidence(drags.load.tab, model.high = 'intercept', model.low = 'main effects') # 7.69
evidence(drags.load.tab, model.high = 'intercept', model.low = 'interaction') # 22.15

# intercept is best model, but is there anything going on with rearing? - no, not even close
drags.load04b <- lmer(log(Wing.loading) ~ Site + (1|Species), data = drags, REML = TRUE)
emmeans(drags.load04b, pairwise ~ Site, infer = c(TRUE, TRUE), level = 0.9)$contrast
 # contrast        estimate     SE   df lower.CL upper.CL t.ratio p.value
 # Chatfield - MRS  -0.0361 0.0524 53.4   -0.124   0.0517  -0.689  0.4939

# Degrees-of-freedom method: kenward-roger 
# Results are given on the log (not the response) scale. 
# Confidence level used: 0.9 




######## damselflies
### there's a bizarrely large wing loading value, where mass is almost an order of magnitude higher than everyone else. seems like maybe entered wrong directly into lab notebook too. so we're just gonna have to remove the point
dams.sub <- dams[which(dams$Wing.loading < max(dams$Wing.loading, na.rm = T)),]

dams.load00a <- lmer(log(Wing.loading) ~ Site*collect +  (1|Block) + (1|Species), data = dams.sub)
dams.load00b <- lmer(log(Wing.loading) ~ Site*collect +  (1|Species), data = dams.sub)
dams.load.nulls <- list(dams.load00a, dams.load00b)
aictab(cand.set = dams.load.nulls)

# Model selection based on AICc:

     # K   AICc Delta_AICc AICcWt Cum.Wt Res.LL
# Mod2 6 -12.60        0.0   0.71   0.71  12.66
# Mod1 7 -10.79        1.8   0.29   1.00  12.89


dams.load01 <- lmer(log(Wing.loading) ~ Site*collect + (1|Species), data = dams.sub, REML = FALSE)
dams.load02 <- lmer(log(Wing.loading) ~ Site + collect + (1|Species), data = dams.sub, REML = FALSE)
dams.load03 <- lmer(log(Wing.loading) ~ collect + (1|Species), data = dams.sub, REML = FALSE)
dams.load04 <- lmer(log(Wing.loading) ~ Site + (1|Species), data = dams.sub, REML = FALSE)
dams.load05 <- lmer(log(Wing.loading) ~ 1  + (1|Species), data = dams.sub, REML = FALSE)
dams.load.mods <- list(dams.load01, dams.load02, dams.load03, dams.load04, dams.load05)
dams.load.names <- c('interaction', 'main effects', 'collect', 'rear', 'intercept')
dams.load.tab <- aictab(cand.set = dams.load.mods, modnames = dams.load.names)
dams.load.tab

# Model selection based on AICc:

             # K   AICc Delta_AICc AICcWt Cum.Wt    LL
# collect      4 -35.10       0.00   0.58   0.58 21.72
# main effects 5 -33.38       1.72   0.25   0.83 21.95
# interaction  6 -31.36       3.73   0.09   0.91 22.05
# rear         4 -29.99       5.10   0.05   0.96 19.17
# intercept    3 -29.75       5.35   0.04   1.00 17.98


evidence(dams.load.tab, model.high = 'collect', model.low = 'main effects') # 2.36
evidence(dams.load.tab, model.high = 'collect', model.low = 'interaction') # 6.47
evidence(dams.load.tab, model.high = 'collect', model.low = 'rear') # 12.82
evidence(dams.load.tab, model.high = 'collect', model.low = 'intercept') # 14.49

# origin is best model,
dams.load03b <- lmer(log(Wing.loading) ~ collect + (1|Species), data = dams.sub, REML = TRUE)
emmeans(dams.load03b, pairwise ~ collect, infer = c(TRUE, TRUE), level = 0.9)$contrasts 
 # contrast   estimate     SE   df lower.CL upper.CL t.ratio p.value
 # high - low    0.103 0.0664 2.75  -0.0596    0.265   1.545  0.2281

# Degrees-of-freedom method: kenward-roger 
# Results are given on the log (not the response) scale. 
# Confidence level used: 0.9 

# second best model
dams.load03b <- lmer(log(Wing.loading) ~ collect + Site + (1|Species), data = dams.sub, REML = TRUE)
emmeans(dams.load03b, pairwise ~ collect, infer = c(TRUE, TRUE), level = 0.9)$contrasts
 # contrast   estimate     SE   df lower.CL upper.CL t.ratio p.value
 # high - low   0.0936 0.0729 2.28   -0.102     0.29   1.283  0.3143

emmeans(dams.load03b, pairwise ~ Site, infer = c(TRUE, TRUE), level = 0.9)$contrasts
 # contrast        estimate     SE   df lower.CL upper.CL t.ratio p.value
 # Chatfield - MRS   0.0266 0.0428 94.8  -0.0445   0.0978   0.622  0.5357


######### body darkness
# create a body darkness score - substract the mean gray value for each individual from the mean grey value of the reference. Darker individuals will have higher scores
drags$dark.score <- drags$Reference.darkness - drags$BD.Average
dams$dark.score <- dams$Reference.darkness - dams$BD.Average

## dragonflies
drags.dark00a <- lmer(log(dark.score) ~ Site*collect +  (1|Block) + (1|Species), data = drags)
drags.dark00b <- lmer(log(dark.score)  ~ Site*collect + (1|Species), data = drags)
drags.dark.nulls <- list(drags.dark00a, drags.dark00b)
aictab(cand.set = drags.dark.nulls)

     # K   AICc Delta_AICc AICcWt Cum.Wt Res.LL
# Mod2 6 -84.65       0.00   0.78   0.78  49.06
# Mod1 7 -82.12       2.53   0.22   1.00  49.06


drags.dark01 <- lmer(log(dark.score) ~ Site*collect + (1|Species), data = drags, REML = FALSE)
drags.dark02 <- lmer(log(dark.score) ~ Site + collect + (1|Species), data = drags, REML = FALSE)
drags.dark03 <- lmer(log(dark.score) ~ collect + (1|Species), data = drags, REML = FALSE)
drags.dark04 <- lmer(log(dark.score) ~ Site + (1|Species), data = drags, REML = FALSE)
drags.dark05 <- lmer(log(dark.score) ~ 1  + (1|Species), data = drags, REML = FALSE)
drags.dark.mods <- list(drags.dark01, drags.dark02, drags.dark03, drags.dark04, drags.dark05)
drags.dark.names <- c('interaction', 'main effects', 'collect', 'rear', 'intercept')
drags.dark.tab <- aictab(cand.set = drags.dark.mods, modnames = drags.dark.names)
drags.dark.tab

# Model selection based on AICc:

             # K    AICc Delta_AICc AICcWt Cum.Wt    LL
# collect      4 -106.68       0.00   0.48   0.48 57.68
# intercept    3 -105.31       1.37   0.24   0.73 55.86
# main effects 5 -104.34       2.34   0.15   0.88 57.69
# rear         4 -103.06       3.62   0.08   0.96 55.87
# interaction  6 -101.93       4.76   0.04   1.00 57.70

evidence(drags.dark.tab, model.high = 'collect', model.low = 'intercept') # 1.98
evidence(drags.dark.tab, model.high = 'collect', model.low = 'main effects') # 3.22
evidence(drags.dark.tab, model.high = 'collect', model.low = 'rear') # 6.12
evidence(drags.dark.tab, model.high = 'collect', model.low = 'interaction') # 10.78


# best model
drags.dark03b <- lmer(log(dark.score) ~ collect + (1|Species), data = drags, REML = TRUE)
emmeans(drags.dark03b, pairwise ~ collect, infer = c(TRUE, TRUE), level = 0.90)
 # contrast   estimate     SE   df lower.CL upper.CL t.ratio p.value
 # high - low    0.137 0.0794 38.2  0.00333    0.271   1.728  0.0921

# Degrees-of-freedom method: kenward-roger 
# Confidence level used: 0.9 


## damselflies
dams.dark00a <- lmer(log(dark.score) ~ Site*collect +  (1|Block) + (1|Species), data = dams)
dams.dark00b <- lmer(log(dark.score) ~ Site*collect + (1|Species), data = dams)
dams.dark.nulls <- list(dams.dark00a, dams.dark00b)
aictab(cand.set = dams.dark.nulls)

# Model selection based on AICc:

     # K    AICc Delta_AICc AICcWt Cum.Wt Res.LL
# Mod2 6 -113.54       0.00   0.75   0.75  63.13
# Mod1 7 -111.29       2.25   0.25   1.00  63.13


dams.dark01 <- lmer(log(dark.score) ~ Site*collect + (1|Species), data = dams, REML = FALSE)
dams.dark02 <- lmer(log(dark.score) ~ Site + collect + (1|Species), data = dams, REML = FALSE)
dams.dark03 <- lmer(log(dark.score) ~ collect + (1|Species), data = dams, REML = FALSE)
dams.dark04 <- lmer(log(dark.score) ~ Site + (1|Species), data = dams, REML = FALSE)
dams.dark05 <- lmer(log(dark.score) ~ 1  + (1|Species), data = dams, REML = FALSE)
dams.dark.mods <- list(dams.dark01, dams.dark02, dams.dark03, dams.dark04, dams.dark05)
dams.dark.names <- c('interaction', 'main effects', 'collect', 'rear', 'intercept')
dams.dark.tab <- aictab(cand.set = dams.dark.mods, modnames = dams.dark.names)
dams.dark.tab

# Model selection based on AICc:

             # K    AICc Delta_AICc AICcWt Cum.Wt    LL
# main effects 5 -135.98       0.00   0.43   0.43 73.24
# collect      4 -135.85       0.13   0.40   0.83 72.09
# interaction  6 -133.79       2.18   0.14   0.97 73.25
# intercept    3 -130.17       5.80   0.02   0.99 68.19
# rear         4 -128.11       7.86   0.01   1.00 68.23

evidence(dams.dark.tab, model.high = 'main effects', model.low = 'collect') # 1.07
evidence(dams.dark.tab, model.high = 'main effects', model.low = 'interaction') # 2.98
evidence(dams.dark.tab, model.high = 'main effects', model.low = 'intercept') # 18.21
evidence(dams.dark.tab, model.high = 'main effects', model.low = 'rear') # 50.92

# best model
dams.dark02b <- lmer(log(dark.score) ~ Site + collect + (1|Species), data = dams, REML = TRUE)
emmeans(dams.dark02b, pairwise ~ collect, infer = c(TRUE, TRUE))$contrast
 # contrast   estimate     SE   df lower.CL upper.CL t.ratio p.value
 # high - low    0.102 0.0339 87.7   0.0346     0.17   3.008  0.0034

# Results are averaged over the levels of: Site 
# Degrees-of-freedom method: kenward-roger 
# Confidence level used: 0.95  

emmeans(dams.dark02b, pairwise ~ Site, infer = c(TRUE, TRUE), level = 0.9)$contrast
 # contrast        estimate     SE  df lower.CL upper.CL t.ratio p.value
 # Chatfield - MRS  -0.0377 0.0267 120  -0.0819  0.00659  -1.411  0.1608

# Results are averaged over the levels of: collect 
# Degrees-of-freedom method: kenward-roger 
# Confidence level used: 0.9 


# second best model
dams.dark03b <- lmer(dark.score ~ collect + (1|Species), data = dams, REML = TRUE)
emmeans(dams.dark03b, pairwise ~ collect, infer = c(TRUE, TRUE))$contrast
 # contrast   estimate   SE  df lower.CL upper.CL t.ratio p.value
 # high - low      8.6 3.08 105      2.5     14.7   2.797  0.0061

# Degrees-of-freedom method: kenward-roger 
# Confidence level used: 0.95 