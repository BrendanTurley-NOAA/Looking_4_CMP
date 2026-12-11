
library(tibble)
library(terra)
library(sf)
library(ggplot2)

setwd("~/data/shapefiles/cflp_statgrid")
sz_shp <- vect('CFLP_StatGrid_2013_v20140210.shp') |>
  st_as_sf()
sz_shp$AREA_FISHED <- sz_shp$SZ_ID

ggplot(sz_shp) +
  geom_sf(fill = "white", color = "grey") +
  geom_sf_text(aes(label = SZ_ID), size = 3, fun.aggregate = st_centroid) +
  theme_minimal()

setwd("~/CMP/data/cflp")
cflp <- readRDS('CFLPblake.rds')
cflp <- subset(cflp, LAND_YEAR>2013 & CATCH_TYPE == 'CATCH')
kmk_lb <- subset(cflp, COMMON_NAME=='MACKERELS, KING AND CERO') |>
  subset(!is.na(AREA_FISHED)) |>
  subset(GEAR != 'GN') |>
  subset(REGION != 'NATL')
gc()

# trip_id <- sort(unique(kmk_lb$SCHEDULE_NUMBER))

mixing <- c('2482','2481','2480','2479')
# kmk_lb$REGION[which(kmk_lb$AREA_FISHED %in% mixing)] <- 'GOM'
# kmk_lb$REGION[which(kmk_lb$AREA_FISHED %in% mixing)] <- 'SATL'
kmk_lb$REGION[which(kmk_lb$AREA_FISHED %in% mixing)] <- 'MIX'

reg_tab <- table(kmk_lb$VESSEL_ID, kmk_lb$REGION)
# mig_ves <- which(reg_tab[,1]>0 & reg_tab[,3]>0) |> names()
mig_ves <- which(reg_tab[,grep('GOM',colnames(reg_tab))]>0 &
  reg_tab[,grep('SATL',colnames(reg_tab))]>0) |> names()
mig <- subset(kmk_lb, VESSEL_ID %in% mig_ves)
table(mig$VESSEL_ID, mig$GEAR)
table(mig$VESSEL_ID, mig$REGION) #|> as.data.frame.matrix() |> View()
table(mig$LAND_MONTH, mig$REGION)

barplot(table(mig$LAND_MONTH, mig$REGION) |> t(), 
  beside = TRUE, col = c(1,3,4), legend = TRUE)

lb_mo_ar <- aggregate(TOTAL_WHOLE_POUNDS ~ LAND_MONTH + AREA_FISHED,
                                 data = mig,
                                 sum, na.rm = T)
kmk_areas_lbs <-  merge(lb_mo_ar,
                    sz_shp,
                    by = c('AREA_FISHED')) %>%
  st_as_sf()

# for(i in 1:12){
#   plot(subset(kmk_areas_lbs, LAND_MONTH==i)['TOTAL_WHOLE_POUNDS'], main=month.abb[i])
# }
ggplot(kmk_areas_lbs) +
  geom_sf(aes(fill = TOTAL_WHOLE_POUNDS)) + # Maps geometry automatically; colors by TOTAL_WHOLE_POUNDS
  facet_wrap(~ factor(LAND_MONTH, levels = 1:12, labels = month.abb), 
             nrow = 3, ncol = 4)  +
  scale_fill_viridis_c(trans = "log10") +
  theme_minimal()


mig_trps <- aggregate(SCHEDULE_NUMBER ~ LAND_MONTH + AREA_FISHED,
                      data = mig,
                      function(x) length(unique(x))/11)
kmk_areas_trps <-  merge(mig_trps,
                    sz_shp,
                    by = c('AREA_FISHED')) %>%
  st_as_sf()

### rewrite in ggplot facet
# par(mfrow=c(3,4))
# for(i in 1:12){
#   plot(subset(kmk_areas_trps, LAND_MONTH==i)['SCHEDULE_NUMBER'], main=month.abb[i])
# }
ggplot(kmk_areas_trps) +
  geom_sf(aes(fill = SCHEDULE_NUMBER)) + # Maps geometry automatically; colors by SCHEDULE_NUMBER
  facet_wrap(~ factor(LAND_MONTH, levels = 1:12, labels = month.abb), 
             nrow = 3, ncol = 4)  +
  scale_fill_viridis_c(trans = "log10") +
  theme_minimal()


### which fish more in gulf
gulf_ves <- which(reg_tab[,grep('GOM',colnames(reg_tab))] >
  reg_tab[,grep('SATL',colnames(reg_tab))] &
  reg_tab[,grep('GOM',colnames(reg_tab))] >
  reg_tab[,grep('MIX',colnames(reg_tab))]) |> names()
gulf <- subset(kmk_lb, VESSEL_ID %in% gulf_ves)

aggregate(TOTAL_WHOLE_POUNDS ~ LAND_MONTH + REGION,
                      data = gulf,
                      sum, na.rm = T)

lb_mo_ar <- aggregate(TOTAL_WHOLE_POUNDS ~ LAND_MONTH + AREA_FISHED,
                      data = gulf,
                      sum, na.rm = T)
gulf_areas_lbs <-  merge(lb_mo_ar,
                    sz_shp,
                    by = c('AREA_FISHED')) %>%
  st_as_sf()

ggplot(gulf_areas_lbs) +
  geom_sf(aes(fill = TOTAL_WHOLE_POUNDS)) + # Maps geometry automatically; colors by TOTAL_WHOLE_POUNDS
  facet_wrap(~ factor(LAND_MONTH, levels = 1:12, labels = month.abb), 
             nrow = 3, ncol = 4)  +
  scale_fill_viridis_c(trans = "log10") +
  theme_minimal()

mig_trps <- aggregate(SCHEDULE_NUMBER ~ LAND_MONTH + AREA_FISHED,
                      data = gulf,
                      function(x) length(unique(x))/11)
gulf_areas_trps <-  merge(mig_trps,
                    sz_shp,
                    by = c('AREA_FISHED')) %>%
  st_as_sf()

ggplot(gulf_areas_trps) +
  geom_sf(aes(fill = SCHEDULE_NUMBER)) + # Maps geometry automatically; colors by SCHEDULE_NUMBER
  facet_wrap(~ factor(LAND_MONTH, levels = 1:12, labels = month.abb), 
             nrow = 3, ncol = 4)  +
  scale_fill_viridis_c(trans = "log10") +
  theme_minimal()


### which fish more in SA
sa_ves <- which(reg_tab[,grep('SATL',colnames(reg_tab))] >
  reg_tab[,grep('GOM',colnames(reg_tab))] &
  reg_tab[,grep('SATL',colnames(reg_tab))] >
  reg_tab[,grep('MIX',colnames(reg_tab))]) |> names()
sa <- subset(kmk_lb, VESSEL_ID %in% sa_ves)

aggregate(TOTAL_WHOLE_POUNDS ~ REGION,
          data = sa,
          sum, na.rm = T)
aggregate(TOTAL_WHOLE_POUNDS ~ LAND_MONTH + REGION,
          data = sa,
          sum, na.rm = T)

lb_mo_ar <- aggregate(TOTAL_WHOLE_POUNDS ~ LAND_MONTH + AREA_FISHED,
                      data = sa,
                      sum, na.rm = T)
sa_areas_lbs <-  merge(lb_mo_ar,
                    sz_shp,
                    by = c('AREA_FISHED')) %>%
  st_as_sf()

ggplot(sa_areas_lbs) +
  geom_sf(aes(fill = TOTAL_WHOLE_POUNDS)) + # Maps geometry automatically; colors by TOTAL_WHOLE_POUNDS
  facet_wrap(~ factor(LAND_MONTH, levels = 1:12, labels = month.abb), 
             nrow = 3, ncol = 4)  +
  scale_fill_viridis_c(trans = "log10") +
  theme_minimal()

mig_trps <- aggregate(SCHEDULE_NUMBER ~ LAND_MONTH + AREA_FISHED,
                      data = sa,
                      function(x) length(unique(x))/11)
sa_areas_trps <-  merge(mig_trps,
                    sz_shp,
                    by = c('AREA_FISHED')) %>%
  st_as_sf()

ggplot(sa_areas_trps) +
  geom_sf(aes(fill = SCHEDULE_NUMBER)) + # Maps geometry automatically; colors by SCHEDULE_NUMBER
  facet_wrap(~ factor(LAND_MONTH, levels = 1:12, labels = month.abb), 
             nrow = 3, ncol = 4)  +
  scale_fill_viridis_c(trans = "log10") +
  theme_minimal()

### which fish more in MIXING
mix_ves <- which(reg_tab[,grep('MIX',colnames(reg_tab))] >
  reg_tab[,grep('SATL',colnames(reg_tab))] &
  reg_tab[,grep('MIX',colnames(reg_tab))] >
  reg_tab[,grep('GOM',colnames(reg_tab))] ) |> names()
mix <- subset(kmk_lb, VESSEL_ID %in% mix_ves)

aggregate(TOTAL_WHOLE_POUNDS ~ REGION,
          data = mix,
          sum, na.rm = T)
aggregate(TOTAL_WHOLE_POUNDS ~ LAND_MONTH + REGION,
          data = mix,
          sum, na.rm = T)

lb_mo_ar <- aggregate(TOTAL_WHOLE_POUNDS ~ LAND_MONTH + AREA_FISHED,
                      data = mix,
                      sum, na.rm = T)
mix_areas_lbs <-  merge(lb_mo_ar,
                    sz_shp,
                    by = c('AREA_FISHED')) %>%
  st_as_sf()

ggplot(mix_areas_lbs) +
  geom_sf(aes(fill = TOTAL_WHOLE_POUNDS)) + # Maps geometry automatically; colors by TOTAL_WHOLE_POUNDS
  facet_wrap(~ factor(LAND_MONTH, levels = 1:12, labels = month.abb), 
             nrow = 3, ncol = 4)  +
  scale_fill_viridis_c(trans = "log10") +
  theme_minimal()

mig_trps <- aggregate(SCHEDULE_NUMBER ~ LAND_MONTH + AREA_FISHED,
                      data = mix,
                      function(x) length(unique(x))/11)
mix_areas_trps <-  merge(mig_trps,
                    sz_shp,
                    by = c('AREA_FISHED')) %>%
  st_as_sf()

ggplot(mix_areas_trps) +
  geom_sf(aes(fill = SCHEDULE_NUMBER)) + # Maps geometry automatically; colors by SCHEDULE_NUMBER
  facet_wrap(~ factor(LAND_MONTH, levels = 1:12, labels = month.abb), 
             nrow = 3, ncol = 4)  +
  scale_fill_viridis_c(trans = "log10") +
  theme_minimal()



#### summaries
table(gulf$LAND_MONTH, gulf$REGION) |> t() |> 
  barplot(beside = T, legend = TRUE)
table(sa$LAND_MONTH, sa$REGION) |> t() |> 
  barplot(beside = T, legend = TRUE)

sa_tot <- aggregate(TOTAL_WHOLE_POUNDS ~ REGION,
          data = sa,
          sum, na.rm = T) |> setNames(c('region','tot_lb_sa'))

gulf_tot <- aggregate(TOTAL_WHOLE_POUNDS ~ REGION,
          data = gulf,
          sum, na.rm = T) |> setNames(c('region','tot_lb_gulf'))

mix_tot <- aggregate(TOTAL_WHOLE_POUNDS ~ REGION,
          data = mix,
          sum, na.rm = T) |> setNames(c('region','tot_lb_mix'))

all_tot <- aggregate(TOTAL_WHOLE_POUNDS ~ REGION,
                      data = kmk_lb,
                      sum, na.rm = T) |> setNames(c('region','tot_lb'))

totals <- merge(all_tot, gulf_tot, by = 'region') |>
  merge(sa_tot, by = 'region') |> 
  merge(mix_tot, by = 'region')

sum(kmk_lb$TOTAL_WHOLE_POUNDS,na.rm=T)
sum(totals$tot_lb,na.rm=T)
addmargins(totals[,3:5] |> as.matrix())

tot_proportion <- as.data.frame(totals[,3:5] / totals[,2]) |>
  setNames(c('Gulf vessel proportion', 'SA vessel proportion', 'Mix vesselproportion'))
rownames(tot_proportion) <- paste(totals$region, 'landings')
tot_proportion$sum <- rowSums(tot_proportion)


totals_reg <- merge(gulf_tot, sa_tot, by = 'region') |> 
  merge(mix_tot, by = 'region') |>
  column_to_rownames('region') |> t() |>
  as.data.frame()
totals_reg$sum <- rowSums(totals_reg)

totals_reg_proportion <- as.data.frame(totals_reg[,1:3] / totals_reg[,4]) |>
  setNames(c('Gulf landings proportion', 'SA landings proportion', 'Mix landings proportion'))
rownames(totals_reg_proportion) <- c('Gulf vessels', 'SA vessels', 'Mix vessels')
totals_reg_proportion$sum <- rowSums(totals_reg_proportion)
