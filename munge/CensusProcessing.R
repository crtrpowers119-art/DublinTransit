# Joining census data tables to access score polygons (some already joined from ArcGIS)
zones <- AccessScoreMatrixT15Joined %>%
    # remove unnecessary columns from original shapefile
    select(
        -c( # List of specific field names
            GEOGID,
            GEOGDESC,
            Reference_,
            ED_GUID,
            ED_GAEILGE,
            ED_OFFICIA,
            LEA_GUID,
            CSO_LEA,
            LEA_ID,
            LEA_ID,
            LA_GUID,
            LOCAL_AUTH,
            LA_CODE,
            COUNTY,
            CONTAE,
            PROVINCE,
            NUTS3,
            NUTS3_NAME,
            NUTS2,
            NUTS2_NAME,
            NUTS1,
            NUTS1_NAME,
            AREA_UOM,
            GUID_17146,
            OBJECTID_1,
            FID_1

        ),
        -starts_with("DsAL"), #removes total destination subcategories from access matrix
        -starts_with("T13_1_") #removes Table 13 occupation entries since T9 is used instead
    ) %>%

    left_join(
        # Table 9.1 Occupational Social Classes
        Table_9.1 |> select(
            GUID,
            T9_1_PWT, # professionals
            T9_1_MTT, # managers
            T9_1_NMT, # non manual
            T9_1_ST, # skilled manual
            T9_1_SST, # semi skilled
            T9_1_UST, # unskilled
            T9_1_OTHGEUT, #other gainfully employed and unknown
            T9_1_TT # total
        ),
        by = GUID
    ) %>%
    left_join(
        # Table 12.1 Disabilities
        Table_12.1 |> select(
            GUID,
            T12_1_T # normalised total persons with disabilities
        ),
        by = GUID
    ) %>%
    left_join(
    # Table 11.1 Transport Mode to Work, School, or College
        Table_11.1 |> mutate(
            # aggregating age groups
            valid_age = T1
        ) |> select(
            GUID,
            ends_with("T") # All transport modes "total" (include work + school)
        ),
        by = GUID
    ) %>%
    left_join(
        # Table 11.1 Transport Mode to Work, School, or College
        Table_1.1 |> select(
            GUID,
            ends_with("T") # All transport modes "total" (include work + school)
        ),
        by = GUID
    ) %>%

# Calculate additional fields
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
        Pct_SC_High = ((T9_1_PWT + T9_1_MTT) / T9_1_TT) * 100,   # Professional / Managerial
        Pct_SC_Mid  = ((T9_1_NMT + T9_1_ST) / T9_1_TT) * 100,   # Non-manual / Skilled Manual
        Pct_SC_Low  = ((T9_1_SST + T9_1_UST) / T9_1_TT) * 100,    # Semi-skilled / Unskilled (Reference)
        Pct_SC_Other = (T9_1_OTHGEUT / T9_1_TT) * 100,

        # Transport Mode Commuting



        # Age percentages


    ) %>%
    filter(valid_hh > 0, valid_sc > 0)

# 3. Check VIF on a baseline linear model (omit Pct_2Plus_Car and Pct_SC_Low as references)
vif_check <- lm(log(SUM_Access + 1) ~ Pct_0_Car + Pct_1_Car + Pct_SC_High + Pct_SC_Mid, data = zones)
vif(vif_check) # Target: all VIF values < 5
