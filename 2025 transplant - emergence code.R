

ems <- read.csv('2025.emergers.csv')

library(car)
library(lme4)
library(lmerTest)
library(AICcmodavg)
library(emmeans)
library(ggplot2)

ems$non.attempts <- ems$initial - ems$total.attempts

att01 <- lm(prop.attempts ~ rear + collect + rear:collect, data = ems)
att02 <- lm(prop.attempts ~ rear + collect, data = ems)
att03 <- lm(prop.attempts ~ rear, data = ems)
att04 <- lm(prop.attempts ~ collect, data = ems)
att05 <- lm(prop.attempts ~ 1, data = ems)
emerge.mods <- list(att01, att02, att03, att04, att05)
emerge.names <- c('interaction', 'main effects', 'rear', 'collect', 'intercept')
emerge.tab <- aictab(cand.set = emerge.mods, modnames = emerge.names)
emerge.tab

# Model selection based on AICc:

             # K   AICc Delta_AICc AICcWt Cum.Wt    LL
# intercept    2 -20.12       0.00   0.71   0.71 12.72
# collect      3 -17.15       2.96   0.16   0.87 13.08
# rear         3 -16.53       3.59   0.12   0.98 12.76
# main effects 4 -12.52       7.60   0.02   1.00 13.12
# interaction  5  -6.99      13.13   0.00   1.00 13.49

evidence(emerge.tab, model.high = 'intercept', model.low = 'collect') # 4.4
evidence(emerge.tab, model.high = 'intercept', model.low = 'rear') # 6.02
evidence(emerge.tab, model.high = 'intercept', model.low = 'main effects') # 44.62
evidence(emerge.tab, model.high = 'intercept', model.low = 'interaction') # 709.53

### so no real difference in attempted emergence

emmeans(att01, pairwise ~ rear|collect, type = 'response')$emmeans
# $emmeans
# collect = high:
 # rear emmean     SE df lower.CL upper.CL
 # high  0.173 0.0556  8  0.04517    0.301
 # low   0.120 0.0556  8 -0.00816    0.248

# collect = low:
 # rear emmean     SE df lower.CL upper.CL
 # high  0.173 0.0556  8  0.04517    0.301
 # low   0.200 0.0556  8  0.07184    0.328



######### failures
fail01 <- glm(cbind(failed.attempts, successful.attempts) ~ rear + collect + rear:collect, data = ems, family = 'binomial')
fail02 <- glm(cbind(failed.attempts, successful.attempts) ~ rear + collect, data = ems, family = 'binomial')
fail03 <- glm(cbind(failed.attempts, successful.attempts) ~ rear, data = ems, family = 'binomial')
fail04 <- glm(cbind(failed.attempts, successful.attempts) ~ collect, data = ems, family = 'binomial')
fail05 <- glm(cbind(failed.attempts, successful.attempts) ~ 1, data = ems, family = 'binomial')
fail.mods <- list(fail01, fail02, fail03, fail04, fail05)
fail.names <- c('interaction', 'main effects', 'rear', 'collect', 'intercept')
fail.tab <- aictab(cand.set = fail.mods, modnames = fail.names)
fail.tab

# Model selection based on AICc:

             # K  AICc Delta_AICc AICcWt Cum.Wt     LL
# rear         2 38.35       0.00   0.52   0.52 -16.51
# intercept    1 39.64       1.28   0.27   0.79 -18.62
# main effects 3 41.30       2.95   0.12   0.91 -16.15
# collect      2 42.24       3.89   0.07   0.99 -18.45
# interaction  4 45.99       7.64   0.01   1.00 -16.14

evidence(fail.tab, model.high = 'rear', model.low = 'intercept') # 1.9
evidence(fail.tab, model.high = 'rear', model.low = 'main effects') # 4.36
evidence(fail.tab, model.high = 'rear', model.low = 'collect') # 6.98
evidence(fail.tab, model.high = 'rear', model.low = 'interaction') # 45.58

# confindence region from best model
confint(fail03)
                # 2.5 %      97.5 %
# (Intercept) -1.893000 -0.59044711
# rearlow     -2.530759 -0.05222094


emmeans(fail03, pairwise ~ rear, type = 'response', infer = c(TRUE, TRUE))$emmeans
 # rear   prob     SE  df asymp.LCL asymp.UCL null z.ratio p.value
 # high 0.2308 0.0584 Inf    0.1360     0.364  0.5  -3.658  0.0003
 # low  0.0833 0.0399 Inf    0.0316     0.202  0.5  -4.592 <0.0001

emmeans(fail01, pairwise ~ collect|rear, type = 'response')
# rear = high:
 # collect   prob     SE  df asymp.LCL asymp.UCL
 # high    0.1923 0.0773 Inf   0.08238     0.387
 # low     0.2692 0.0870 Inf   0.13411     0.467

# rear = low:
 # collect   prob     SE  df asymp.LCL asymp.UCL
 # high    0.0556 0.0540 Inf   0.00777     0.307
 # low     0.1000 0.0548 Inf   0.03261     0.268
 