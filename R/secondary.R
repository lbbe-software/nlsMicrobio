"cpm_T" <- as.formula(sqrtmumax ~ sqrt(ifelse((T >= Tmin) & (T <= Tmax), muopt * (T - Tmax) * (T - Tmin)^2 / ((Topt - Tmin) * ((Topt - Tmin) * (T - Topt) - (Topt - Tmax) * (Topt + Tmin - 2.0 * T))), 0)))
"cpm_pH_4p" <- as.formula(sqrtmumax ~ sqrt(ifelse((pH >= pHmin) & (pH <= pHmax), muopt * (pH - pHmin) * (pH - pHmax) / ((pH - pHmin) * (pH - pHmax) - (pH - pHopt)^2), 0)))
"cpm_pH_3p" <- as.formula(sqrtmumax ~ sqrt(ifelse((pH >= pHmin) & (pH <= (2 * pHopt - pHmin)), muopt * (pH - pHmin) * (pH - (2 * pHopt - pHmin)) / ((pH - pHmin) * (pH - (2 * pHopt - pHmin)) - (pH - pHopt)^2), 0)))
"cpm_aw_3p" <- as.formula(sqrtmumax ~ sqrt(ifelse((aw >= awmin) & (aw <= 1), muopt * (aw - 1) * (aw - awmin)^2 / ((awopt - awmin) * ((awopt - awmin) * (aw - awopt) - (awopt - 1) * (awopt + awmin - 2.0 * aw))), 0)))
"cpm_aw_2p" <- as.formula(sqrtmumax ~ sqrt(ifelse((aw >= awmin) & (aw <= 1), muopt * (aw - awmin)^2 / (1 - awmin)^2, 0)))
"cpm_T_pH_aw" <- as.formula(sqrtmumax ~ sqrt(ifelse((T >= Tmin) & (T <= Tmax) & (pH >= pHmin) & (pH <= pHmax) & (aw >= awmin) & (aw <= 1), muopt * (T - Tmax) * (T - Tmin)^2 / ((Topt - Tmin) * ((Topt - Tmin) * (T - Topt) - (Topt - Tmax) * (Topt + Tmin - 2.0 * T))) * (pH - pHmin) * (pH - pHmax) / ((pH - pHmin) * (pH - pHmax) - (pH - pHopt)^2) * (aw - 1) * (aw - awmin)^2 / ((awopt - awmin) * ((awopt - awmin) * (aw - awopt) - (awopt - 1) * (awopt + awmin - 2.0 * aw))), 0)))


