"baranyi"	<- as.formula(LOG10N ~ LOG10Nmax - (if (all(LOG10Nmax >= LOG10N0)) pmax((if (all(LOG10Nmax == LOG10N0)) -Inf else ifelse(log(10) * (LOG10Nmax - LOG10N0) > 700, log(10) * (LOG10Nmax - LOG10N0), log(expm1(pmax(log(10) * (LOG10Nmax - LOG10N0), 0))))) - (if (all(mumax * lag >= 0)) ifelse(mumax * (t - lag) >= 0, mumax * (t - lag) + log1p(-expm1(-mumax * lag) * exp(-pmax(mumax * (t - lag), 0))), log1p(exp(pmin(mumax * (t - lag), 0)) - exp(-mumax * lag))) else log(1 + exp(mumax * (t - lag)) - exp(-mumax * lag))), 0) + log1p(exp(-abs((if (all(LOG10Nmax == LOG10N0)) -Inf else ifelse(log(10) * (LOG10Nmax - LOG10N0) > 700, log(10) * (LOG10Nmax - LOG10N0), log(expm1(pmax(log(10) * (LOG10Nmax - LOG10N0), 0))))) - (if (all(mumax * lag >= 0)) ifelse(mumax * (t - lag) >= 0, mumax * (t - lag) + log1p(-expm1(-mumax * lag) * exp(-pmax(mumax * (t - lag), 0))), log1p(exp(pmin(mumax * (t - lag), 0)) - exp(-mumax * lag))) else log(1 + exp(mumax * (t - lag)) - exp(-mumax * lag)))))) else -log(10) * log10((-1 + exp(mumax * lag) + exp(mumax * t)) / (exp(mumax * t) - 1 + exp(mumax * lag) * 10^(LOG10Nmax - LOG10N0)))) / log(10))

"baranyi_without_Nmax"	<- as.formula(LOG10N ~ LOG10N0 + mumax * t / log(10) + log10(exp(-mumax * t) * (1 - exp(-mumax * lag)) + exp(-mumax * lag)))

"baranyi_without_lag"	<- as.formula(LOG10N ~ (LOG10Nmax - log10(1 + (10^(LOG10Nmax - LOG10N0) - 1) * exp(-mumax * t))))

"buchanan"	<- as.formula(LOG10N ~ ifelse((t <= lag) | (mumax <= 0) | (LOG10Nmax <= LOG10N0), LOG10N0, pmin(LOG10Nmax, LOG10N0 + mumax * (t - lag) / log(10))))

"buchanan_without_Nmax"	<- as.formula(LOG10N ~ (t <= lag) * LOG10N0 + (t > lag) * (LOG10N0 + mumax / log(10) * (t - lag)))

"buchanan_without_lag"	<- as.formula(LOG10N ~ LOG10N0 + (t <= ((LOG10Nmax - LOG10N0) * log(10) / mumax)) * mumax * t / log(10) + (t > ((LOG10Nmax - LOG10N0) * log(10) / mumax)) * (LOG10Nmax - LOG10N0))

"gompertzm"	<- as.formula(LOG10N ~ LOG10N0 + (LOG10Nmax - LOG10N0) * exp(-exp(mumax * exp(1) * (lag - t) / ((LOG10Nmax - LOG10N0) * log(10)) + 1)))
