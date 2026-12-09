# Psychological Distance Scale (subscales)

## Geographical distance

# keys_pds_geo <- c(1, 1, 1, 1, -1, -1) # geographic distance - items 1:6
#keys_pds_geo <- c(1, 1, 1, -1) # geographic distance - items 1, 2, 3, 5

keys_pds_geo <- c(1, 1, 1) # geographic distance - items 1, 2, 3
#keys_pds_temp <- c(-1, -1, -1, 1, -1, -1, 1, 1) # temporal distance - items 7:14
keys_pds_temp <- c(-1, -1, -1,  1) # temporal distance - items 7, 8, 9, 26

keys_pds_temp <- c(-1, -1, -1) # temporal distance - items 7, 8, 9
# keys_pds_soc <- c(-1, -1, -1, 1, 1) # social distance - items 14:18
## Chile only has 15 and 19, but the paper lists 15 and 16 as the items that remained in the scale... ah, mystery solved, should be 14 and 15 
keys_pds_soc <- c(-1, -1)
#keys_pds_unc <- c(1, 1, 1, -1, 1, -1, 1) # uncertainty - items 20:26 - HUN only has 20:25. Update, should be 19:24
keys_pds_unc <- c(1, 1, 1, -1, 1, -1) # uncertainty - items 20:26 - HUN only has 20:25. Update, should be 19:24

pds_HUN_geo <- select(climateData_HUN , pds1, pds2,pds3) #each number refers to the column
pds_HUN_geo_scores <- scoreItems(keys_pds_geo, pds_HUN_geo, impute = "none")
climateData_HUN$pds_geo <- pds_HUN_geo_scores$scores[,1]

## Chile only has 1,2, 3 and 5
pds_CL_geo <- select(climateData_CL , pds1, pds2,pds3) #each number refers to the column
pds_CL_geo_scores <- scoreItems(keys_pds_geo, pds_CL_geo, impute = "none")
climateData_CL$pds_geo <- pds_CL_geo_scores$scores[,1]

pds_AU_20_geo <- select(climateData_AUS_2020 , pds1, pds2, pds3) 
pds_AU_20_geo_scores <- scoreItems(keys_pds_geo, pds_AU_20_geo)
climateData_AUS_2020$pds_geo <- pds_AU_20_geo_scores$scores[,1]

pds_AU_22_geo <- select(climateData_AUS_2022 , pds1, pds2, pds3) 
pds_AU_22_geo_scores <- scoreItems(keys_pds_geo, pds_AU_22_geo, impute = "none")
climateData_AUS_2022$pds_geo <- pds_AU_22_geo_scores$scores[,1]


## Temporal distance - this is a mess right now! 

###  Hungary
pds_HUN_temp <- select(climateData_HUN , pds7, pds8, pds9)
pds_HUN_temp_scores <- scoreItems(keys_pds_temp, pds_HUN_temp, impute = "none")
climateData_HUN$pds_temp <- pds_HUN_temp_scores$scores[,1]


### Chile
pds_CL_temp <- select(climateData_CL , pds7, pds8, pds9)
pds_CL_temp_scores <- scoreItems(keys_pds_temp, pds_CL_temp, impute = "none")
climateData_CL$pds_temp <- pds_CL_temp_scores$scores[,1]

### Australia 2020

pds_AU_20_temp <- select(climateData_AUS_2020 , pds7, pds8, pds9)
pds_AU_20_temp_scores <- scoreItems(keys_pds_temp, pds_AU_20_temp, impute = "none")
climateData_AUS_2020$pds_temp <- pds_AU_20_temp_scores$scores[,1]

### Australia 2022

pds_AU_22_temp <- select(climateData_AUS_2022 , pds7, pds8, pds9)
pds_AU_22_temp_scores <- scoreItems(keys_pds_temp, pds_AU_22_temp, impute = "none")
climateData_AUS_2022$pds_temp <- pds_AU_22_temp_scores$scores[,1]


## Social distance 

###  Hungary
pds_HUN_soc <- select(climateData_HUN , pds14, pds15)
pds_HUN_soc_scores <- scoreItems(keys_pds_soc, pds_HUN_soc, impute = "none")
climateData_HUN$pds_soc <- pds_HUN_soc_scores$scores[,1]


### Chile
pds_CL_soc <- select(climateData_CL , pds14, pds15)
pds_CL_soc_scores <- scoreItems(keys_pds_soc, pds_CL_soc, impute = "none")
climateData_CL$pds_soc <- pds_CL_soc_scores$scores[,1]


## Australia 2022

pds_AU_22_soc <- select(climateData_AUS_2022 , pds14, pds15)
pds_AU_22_soc_scores <- scoreItems(keys_pds_soc, pds_AU_22_soc, impute = "none")
climateData_AUS_2022$pds_soc <- pds_AU_22_soc_scores$scores[,1]

## Uncertainty - Australia doesn't have this scale

###  Hungary
pds_HUN_unc <- select(climateData_HUN , pds19, pds20, pds21, pds22, pds23, pds24)
pds_HUN_unc_scores <- scoreItems(keys_pds_unc, pds_HUN_unc, impute = "none")
climateData_HUN$pds_unc <- pds_HUN_unc_scores$scores[,1]


###  Chile
pds_CL_unc <- select(climateData_CL , pds19, pds20, pds21, pds22, pds23, pds24)
pds_CL_unc_scores <- scoreItems(keys_pds_unc, pds_CL_unc, impute = "none")
climateData_CL$pds_unc <- pds_CL_unc_scores$scores[,1]