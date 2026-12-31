# Joining census data tables to access score polygons (some already joined from ArcGIS)
zones <- AccessScoreMatrixT15Joined %>%
    left_join(
        # Table 9.1 Occupational Social Classes
        Table_9.1 |> select(
            GUID,
            T9_1_PWT,
            T9_1_MTT,
            T9_1_NMT,
            T9_1_ST,
            T9_1_SST,
            T9_1_UST,
            T9_1_OTHGEUT,
            T9_1_TT
        ),
        by = GUID
    ) %>%
    left_join(
        # Table 12.1 Disabilities
        Table_12.1 |> select(
            GUID,
            T12_1_T
        ),
        by = GUID
    )

zones <- zones %>%
    mutate(
        #Population density
        Pop_Dens = T1_1AGETT / AREA,
        # Car Ownership (excluding Not Stated from denominator)
        valid_hh = T15_1_TC - T15_1_NSC,
        Pct_0_Car = (T15_1_NC / valid_hh) * 100,
        Pct_1_Car = (T15_1_1C / valid_hh) * 100,
        Pct_2Plus_Car = ((T15_1_2C + T15_1_3C + T15_1_GE4C) / valid_hh) * 100,

        # Occupational Social Class (excluding Unknown/Not Stated from denominator,also excluding all other gainfully employed)
        valid_sc = T9_1_TT - T9_1_OTHGEUT,
        Pct_SC_High = ((T9_1_PWT + T9_1_MTT) / valid_sc) * 100,   # Professional / Managerial
        Pct_SC_Mid  = ((T9_1_NMT + T9_1_ST) / valid_sc) * 100,   # Non-manual / Skilled Manual
        Pct_SC_Low  = ((T9_1_SST + T9_1_UST) / valid_sc) * 100    # Semi-skilled / Unskilled (Reference)
    ) %>%
    filter(valid_hh > 0, valid_sc > 0)

# 3. Check VIF on a baseline linear model (omit Pct_2Plus_Car and Pct_SC_Low as references)
vif_check <- lm(log(SUM_Access + 1) ~ Pct_0_Car + Pct_1_Car + Pct_SC_High + Pct_SC_Mid, data = zones)
vif(vif_check) # Target: all VIF values < 5
