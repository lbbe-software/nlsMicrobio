"geeraerd" <- as.formula(LOG10N ~ LOG10Nres + (if (all(LOG10N0 >= LOG10Nres)) pmax((if (all(LOG10N0 == LOG10Nres)) -Inf else ifelse(log(10) * (LOG10N0 - LOG10Nres) > 700, log(10) * (LOG10N0 - LOG10Nres), log(expm1(pmax(log(10) * (LOG10N0 - LOG10Nres), 0))))) - (if (all(kmax * Sl >= 0)) ifelse(kmax * (t - Sl) >= 0, kmax * (t - Sl) + log1p(-expm1(-kmax * Sl) * exp(-pmax(kmax * (t - Sl), 0))), log1p(exp(pmin(kmax * (t - Sl), 0)) - exp(-kmax * Sl))) else log(1 + exp(kmax * (t - Sl)) - exp(-kmax * Sl))), 0) + log1p(exp(-abs((if (all(LOG10N0 == LOG10Nres)) -Inf else ifelse(log(10) * (LOG10N0 - LOG10Nres) > 700, log(10) * (LOG10N0 - LOG10Nres), log(expm1(pmax(log(10) * (LOG10N0 - LOG10Nres), 0))))) - (if (all(kmax * Sl >= 0)) ifelse(kmax * (t - Sl) >= 0, kmax * (t - Sl) + log1p(-expm1(-kmax * Sl) * exp(-pmax(kmax * (t - Sl), 0))), log1p(exp(pmin(kmax * (t - Sl), 0)) - exp(-kmax * Sl))) else log(1 + exp(kmax * (t - Sl)) - exp(-kmax * Sl)))))) else log1p(expm1(log(10) * (LOG10N0 - LOG10Nres)) * exp(-(if (all(kmax * Sl >= 0)) ifelse(kmax * (t - Sl) >= 0, kmax * (t - Sl) + log1p(-expm1(-kmax * Sl) * exp(-pmax(kmax * (t - Sl), 0))), log1p(exp(pmin(kmax * (t - Sl), 0)) - exp(-kmax * Sl))) else log(1 + exp(kmax * (t - Sl)) - exp(-kmax * Sl)))))) / log(10))

"geeraerd_without_Nres" <- as.formula(LOG10N ~ LOG10N0 - (if (all(kmax * Sl >= 0)) ifelse(kmax * (t - Sl) >= 0, kmax * (t - Sl) + log1p(-expm1(-kmax * Sl) * exp(-pmax(kmax * (t - Sl), 0))), log1p(exp(pmin(kmax * (t - Sl), 0)) - exp(-kmax * Sl))) else log(1 + exp(kmax * (t - Sl)) - exp(-kmax * Sl))) / log(10))

"geeraerd_without_Sl" <- as.formula(LOG10N ~ (LOG10Nres + log10(1 + (10^(LOG10N0 - LOG10Nres) - 1) * exp(-kmax * t))))

"mafart" <- as.formula(LOG10N ~ LOG10N0 - (pmax(t, 0) / delta)^p)

"albert" <- as.formula(LOG10N ~ LOG10Nres + log10((10^(LOG10N0 - LOG10Nres) - 1) * 10^(-(pmax(t, 0) / delta)^p) + 1))

"trilinear" <- as.formula(LOG10N ~ ifelse((t <= Sl) | (kmax <= 0) | (LOG10Nres >= LOG10N0), LOG10N0, pmax(LOG10Nres, LOG10N0 - kmax * (t - Sl) / log(10))))

"bilinear_without_Nres" <- as.formula(LOG10N ~ (t <= Sl) * LOG10N0 + (t > Sl) * (LOG10N0 - kmax / log(10) * (t - Sl)))

"bilinear_without_Sl" <- as.formula(LOG10N ~ LOG10N0 - (t <= ((LOG10N0 - LOG10Nres) * log(10) / kmax)) * kmax * t / log(10) + (t > ((LOG10N0 - LOG10Nres) * log(10) / kmax)) * (LOG10Nres - LOG10N0))
