## Full model EL AR1

# Part I: Fitting 

# res.detrend <-
#   inla(
#     emplogitact.d ~ 0 + oopfrac.d + eduagestdpc.d +  hospbeds.d + malincid.d + anc1cov.d + anc4cov.d + hecap.d + #measles1.d + # Relax_God anc4cov.d +
#       
#       f(
#         country.year.country.id,
#         model = 'bym',
#         graph = nb.am.mat.pred,
#         scale.model = T,
#         hyper = list(
#           # prec.unstruct = list(prior = 'loggamma', param = c(0.05, 0.05)),#xxx High quint
#           prec.unstruct = list(prior = 'loggamma', param = c(0.05, 0.05)),#xxx rural quint
#           # prec.spatial = list(prior =  'loggamma', param = c(0.01, 0.001))
#           # prec.spatial = list(prior =  'loggamma', param = c(0.01, 0.5)) #High quint
#           prec.spatial = list(prior =  'loggamma', param = c(0.1, 0.5)) #rural quint
#         )
#       ) +
#       f(
#       country.year.year.idx,
#       model = 'ar1',
#       group = country.year.country.id,
#       constr = FALSE
#     ) ,
#     data = data,
#     quantiles = c(0.025, 0.25, 0.5, 0.75, 0.975),
#     control.inla = list(int.strategy =
#                           'eb'),
#     scale = emplogitactvar,
#     control.compute = list(config = TRUE, waic = TRUE, cpo = TRUE),
#     control.predictor = list(compute = TRUE), 
#     verbose = F
#   )

# # Assuming 'obj' is the object you're checking
# if (obj %in% c("x", "y", "z")) {
#   source("xyz.R")
# } else {
#   source("d.R")
# }




res.detrend <- inla(
  emplogitact.d ~ 0 + oopfrac.d + eduagestdpc.d + hospbeds.d + malincid.d + anc1cov.d + anc4cov.d + hecap.d +
    f(
      country.year.country.id,
      model = 'bym',
      graph = nb.am.mat.pred,
      scale.model = T,
      hyper = list(
        # prec.unstruct = list(prior = 'normal', param = c(0.5, 0.01)), # better - rural and all
        # prec.unstruct = list(prior = 'normal', param = c(0.5, 0.001)), ## better - rural and all spatial param = c(0.1, 20))
        prec.unstruct = list(prior = 'normal', param = c(0.5, 0.0001)), # The best of both
        # prec.unstruct = list(prior = 'normal', param = c(0.5, 0.005)), still okay#
        # prec.unstruct = list(prior = 'normal', param = c(0.5, 0.05)), still good#
        # prec.unstruct = list(prior = 'normal', param = c(0.5, 0.01)), # Best for quintile, score, and urban and rural
        # prec.unstruct = list(prior = 'normal', param = c(0.5, 0.5)), #still okay too
        # prec.unstruct = list(prior = 'normal', param = c(0.5, 10)), #still okay
        # prec.unstruct = list(prior = 'normal', param = c(0.1, 0.001)), #
        # prec.unstruct = list(prior = 'loggamma', param = c(0.05, 0.005)), #Test 2
        # prec.unstruct = list(prior = 'loggamma', param = c(3*sdres,0.01)), # Informative prior based on your knowledge
        # prec.spatial = list(prior = 'normal', param = c(0.5, 5))#0.5,50  Rural-better
        # prec.spatial = list(prior = 'normal', param = c(0.1, 50))#0.5,50   Rural-better
        # prec.spatial = list(prior = 'normal', param = c(0.1, 20))  # rural & Urban better also
        prec.spatial = list(prior = 'normal', param = c(0.1, 20)) #The best of both
        # prec.spatial = list(prior = 'normal', param = c(0.1, 20)) # Best for quintile, score, and urban and rural
        # prec.spatial = list(prior = 'loggamma', param = c(3*sdres,0.01))   # Informative prior based on your knowledge
        # prec.spatial = list(prior = 'normal', param = c(0.1, 10))#
        # prec.spatial = list(prior = 'loggamma', param = c(0.1, 0.01))#Test 2
      )
    ) +
    f(
      country.year.year.idx,
      model = 'ar1',
      group = country.year.country.id,
      constr = FALSE
    ),
  data = data,
  control.inla = list(int.strategy = 'eb'),
  control.compute = list(config = TRUE, waic = TRUE, cpo = TRUE),
  control.predictor = list(compute = TRUE),
  verbose = FALSE
)

res.improved.result= inla.rerun(res.detrend) #xxx
res.improved.result= inla.rerun(res.improved.result) #xxx

res <-res.improved.result
# res <-res.detrend
summary(res)

save(res, file = paste0(output.dir,output.folder, '/outputs.model1.1_el_ar1_edited_st.Rdata'))

# ###### CPO PIT AND PLOTS
png(paste0(output.dir,output.folder, '/PIT_model1.1_el_ar1_st.png'))


#plot(res, plot.cpo=TRUE, single=FALSE)
plot(res, plot.fixed.effects=FALSE, plot.lincomb=FALSE, plot.random.effects=FALSE,
     plot.hyperparameters=FALSE, plot.predictor=FALSE, plot.q=FALSE, plot.cpo=TRUE,
     single=FALSE)
dev.off()

# Stats
model.stats[1,1] <- 1.1
model.stats[1,2] <-res$waic$waic
model.stats[1,3] <-sum(res$cpo$cpo, na.rm = T)
model.stats[1,4] <-sum(res$cpo$pit, na.rm = T)

sum(res$cpo$failure, na.rm = T)

pred.val.model1.1 <-
  t(matrix(res$summary.random$country.year.year.idx$'0.5quant', ncol = Ncountry)) +
  matrix(t(matrix(res$summary.random$country.year.country.id$'0.5quant'[1:Ncountry])), nrow = Ncountry, ncol = Nyears) +
  matrix(linear.trend[as.numeric(country.year.year.id)], nrow = Ncountry) +
  # country.year.covariate.is_act * res$summary.fixed$'0.5quant'[1] +
  country.year.covariate.oopfrac.linear.detrended * res$summary.fixed$'0.5quant'[1] +
  country.year.covariate.eduagestdpc.linear.detrended * res$summary.fixed$'0.5quant'[2] +
  country.year.covariate.hospbeds.linear.detrended * res$summary.fixed$'0.5quant'[3] +
  country.year.covariate.malincid.linear.detrended * res$summary.fixed$'0.5quant'[4] +
  country.year.covariate.anc1cov.linear.detrended * res$summary.fixed$'0.5quant'[5] +
  country.year.covariate.anc4cov.linear.detrended * res$summary.fixed$'0.5quant'[6] +
  country.year.covariate.hecap.linear.detrended * res$summary.fixed$'0.5quant'[7] #+

###converting to estimates
ilogit <- function(x) {return(1/(1+exp(-x)))}

# Predicted vs. Observed
# pdf(paste0(output.folder, '/predvsobserv.model1.1_el_ar1_edited_relax.pdf'))
pdf(paste0(output.dir,output.folder, '/predvsobserv.model1.1_el_ar1_edited_relax.pdf'))

for (i in 1:Ncountry) {
  plot(years,rep(NA,Nyears),xlab='Year',ylab='Delayed Treatment',ylim=c(0,1),main=country.list[i])
  obs <- country.year.act.empirical.logit[i,]
  obsvar <- country.year.act.empirical.logit.var[i,]
  
  for (j in 1:Nyears) {
    if (!is.na(obs[j])) {
      lines(c(years[j],years[j]),ilogit(c(obs[j]-2*sqrt(obsvar[j]),obs[j]+2*sqrt(obsvar[j]))),col='magenta')
      points(years[j],ilogit(obs[j]),col='magenta',pch=19)
    }
  }
  
  lines(years,ilogit(pred.val.model1.1[i,]),col='black', lty=1)
}

dev.off()


# ############################### CPO PIT AND PLOTS ############################# 
sum(res$cpo$failure, na.rm = T)
hist(res$cpo$pit,breaks=8,main='nowhosubregvar',xlab='PIT',freq =FALSE) # uniformly distibuted denote better fit # ***
abline(h=1,col='red')  
-mean(log(res$cpo$cpo), na.rm = T)

# Saving results 
prob.bymsp.d <- ilogit(pred.val.model1.1)

delaypred.out<-as.data.frame(cbind(country.list,prob.bymsp.d)) %>%
  rename(location_name = country.list)

delaypred.out.long <- delaypred.out %>% gather(year, value, -c(location_name))  %>%
  mutate(year = fct_recode(
    year, '2006' = 'V2',  '2007' = 'V3',  '2008' = 'V4',  '2009' = 'V5',  '2010' = 'V6',  '2011' = 'V7',  '2012' = 'V8',
    '2013' = 'V9',  '2014' = 'V10',  '2015' = 'V11',  '2016' = 'V12',  '2017' = 'V13',  '2018' = 'V14',  '2019' = 'V15',
    '2020' = 'V16',  '2021' = 'V17',  '2022' = 'V18'),location_name = as.character(location_name)) %>%
  rename(preddelay = value)

delaypred.out.long$year = as.numeric(as.character(delaypred.out.long$year))
delaypred.out.long$preddelay = as.numeric(delaypred.out.long$preddelay)

write.csv(delaypred.out.long, paste0(output.dir,output.folder,'/',output.folder,'_predicted_delaytreat_table_relax.csv'))


## Prepare the final proportional delay treatment table for making rasters
## merge with Geometry table
am.delay.table<-cov.data %>%
  dplyr::select(location_name, uid, admin_level, year, year_id, who_region, who_subregion,iso3) %>%
  group_by(location_name, uid, admin_level, year, year_id, who_region, who_subregion,iso3) %>%
  summarise(year_id= mean(year_id)) %>%
  left_join(delaypred.out.long, by = c('location_name', 'year')) %>% 
  filter(year >2005)


am.delay.table$preddelay_map	<- am.delay.table$preddelay
am.delay.table$prednondelay_map	<- 1 - (am.delay.table$preddelay_map) #if you want to negate using delay tx
# am.delay.table$prednondelay_map	<- am.delay.table$preddelay_map #if you want to negate using delay tx

am.delay.table.forrasters<- am.delay.table %>%
  dplyr::select(who_subregion,location_name, uid, iso3,admin_level, year, preddelay_map, prednondelay_map)

# write.csv(am.delay.table.forrasters, paste0(output.dir,output.folder,'/predicted_delaytreat_forrasters_bym_relax.csv'))
write.csv(am.delay.table.forrasters, paste0(output.dir,output.folder,'/',output.folder,'_predicted_delaytreat_forrasters_bym_relax.csv'))

##############################population weigted Continental mean##################################
# # Now 'result' contains the new dataset with missing values replaced by values from the old dataset
iso3<- read.csv('/mnt/Z/Jailos/new_runx/incidence_Globe.csv') %>% rename(iso3=Code)
iso4 <- as.vector(iso3$iso3)
iso4 <- c(iso4, "EGY","COM")

######make pop ratios from MAP Pop estimates
global_pop <- read.csv('/mnt/Z/GBD2023/Processing/Stages/06_Table_Populations/Checkpoint_Outputs/ihme_populations.csv') %>% 
  filter(year>2005, year<2023, sex==3, age_bin=='All_Ages', who_region=='AFRO' | who_region=='EMRO', admin_unit_level=='ADMIN0', who_region !='NA', iso3 %in% iso4, !country_name %in% c('Oman', 'Syria','Iraq','United Arab Emirates','Saudi Arabia','Yemen','Afghanistan','Pakistan','Iran','Mayotte','Mauritius')) %>% 
  # dplyr::select(country_name, who_region, who_region_subregion, year, pop_at_risk_pf, pop_at_risk_pv,total_pop, age_bin) %>% 
  dplyr::select(country_name,year,total_pop) %>% 
  mutate(country_name= case_when(country_name=="Swaziland" ~ "Eswatini", TRUE ~ country_name), total_pop=round(total_pop))

u5pop <- read.csv('/mnt/Z/GBD2023/Processing/Stages/06_Table_Populations/Checkpoint_Outputs/ihme_populations.csv') %>% 
  filter(year>2005, year<2023, sex==3, age_bin=='MAP_infants', who_region=='AFRO'| who_region=='EMRO', admin_unit_level=='ADMIN0', who_region !='NA', iso3 %in% iso4, !country_name %in% c('Oman', 'Syria','Iraq','United Arab Emirates','Saudi Arabia','Yemen','Afghanistan','Pakistan','Iran','Mayotte', 'Mauritius')) %>% 
  dplyr::select(country_name,year,total_pop) %>%
  mutate(country_name= case_when(country_name=="Swaziland" ~ "Eswatini", TRUE ~ country_name), total_pop=round(total_pop))

u5pop2 <- u5pop %>%
  left_join(dplyr::select(am.data.combined, location_name, year, who_subregion),
            by = c('country_name' = 'location_name', 'year'))

u5pop3<- u5pop2 %>% 
  group_by(who_subregion,year) %>% 
  summarise(total_pop=sum(total_pop))# %>% 
  #View()
# Assuming country_year_df is your dataframe
country_year_wide <- spread(u5pop, key = year, value = total_pop)
subregion_year_wide <- spread(u5pop2, key = year, value = total_pop)
subregion_pop <- spread(u5pop3, key = year, value = total_pop)
subregion_pop <- as.data.frame(subregion_pop)
# Convert to matrix
pop_matrix <- as.matrix(country_year_wide[, -1])  # Exclude the country_name column
who_subregion <- subregion_year_wide[, 1:2]


pred.val.model1.2 <-
  t(matrix(res$summary.random$country.year.year.idx$'0.5quant', ncol = Ncountry)) +
  matrix(t(matrix(res$summary.random$country.year.country.id$'0.5quant'[1:Ncountry])), nrow = Ncountry, ncol = Nyears) +
  matrix(linear.trend[as.numeric(country.year.year.id)], nrow = Ncountry) +
  country.year.covariate.oopfrac.linear.detrended * res$summary.fixed$'0.5quant'[1] +
  country.year.covariate.eduagestdpc.linear.detrended * res$summary.fixed$'0.5quant'[2] +
  country.year.covariate.hospbeds.linear.detrended * res$summary.fixed$'0.5quant'[3] +
  country.year.covariate.malincid.linear.detrended * res$summary.fixed$'0.5quant'[4] +
  country.year.covariate.anc1cov.linear.detrended * res$summary.fixed$'0.5quant'[5] +
  country.year.covariate.anc4cov.linear.detrended * res$summary.fixed$'0.5quant'[6] +
  country.year.covariate.hecap.linear.detrended * res$summary.fixed$'0.5quant'[7] #+

# Assuming pred.bymsp.d_i is your original matrix
weighted_pred <- pred.val.model1.2 * pop_matrix
cont_weighted_mean <- colSums(weighted_pred) / colSums(pop_matrix)

# subreg_weighted_mean <- colSums(cont_weighted_pred) / colSums(pop_matrix)
# merged_matrix <- cbind(subregion_year_wide[, 1:2], pred.val.model1.2)
subreg_weighted_pred<- cbind(who_subregion, weighted_pred)
subreg_weighted_pred<- as.data.frame(subreg_weighted_pred[, -1])
subreg_weighted_pred <- subreg_weighted_pred %>% group_by(who_subregion) %>% summarise_all(sum)
subreg_weighted_mean <- subreg_weighted_pred[,-1] / subregion_pop[, -1]
# subreg_weighted_mean <- subreg_weighted_pred[,-1] / colSums(subregion_pop[, -1])
# Saving results 
continental <- ilogit(cont_weighted_mean)
subregion <- ilogit(subreg_weighted_mean)
cont_year = c(2006:2022)
continental_mean<-as.data.frame(cbind('mean_value'= continental,'year' = cont_year))
reg <- c("AFRO-C", "AFRO-E", "AFRO-S", "AFRO-W", "EMRO")

subregion$who_subregion <- reg
subregion_mean <- pivot_longer(subregion, cols = starts_with("20"), names_to = "year", values_to = "mean_value")

write.csv(continental_mean,  paste0(output.dir,output.folder,'/',output.folder,'continental_mean.csv'), row.names=FALSE)
write.csv(subregion_mean,  paste0(output.dir,output.folder,'/',output.folder,'subregion_mean.csv'), row.names=FALSE)

########################### doing confidence intervals#############################################
###############final for new model##########
# load('/mnt/Z/Jailos/new_runx/Relax_delay/new/inc/outputs.model1.1_el_ar1_edited_st.Rdata') ## load the model object if this is post process

N <- 10000
set.seed(2024)
model <- res
samp <- inla.posterior.sample(N, res, use.improved.mean = TRUE)
save(samp, file = paste0(output.dir,output.folder, '/samp.model1.1.Rdata'))

# Initialize an empty data frame
rearranged_data <- data.frame(
  location_name = rep(country.list, each = Nyears),
  year = rep(2006:2022, times = Ncountry)
)
# Initialize an empty data frame
rearranged_data2 <- data.frame(
  location_name = rep(country.list, each = Nyears),
  year = rep(2006:2022, times = Ncountry)
)

# # Initialize an empty data frame - this works same as above rearranged_data2, produces exactly 
#same results and has its sections in every subsection
# rearranged_datax <- data.frame(
#   # location_name = rep(country.list, each = Nyears),
#   year = c(2006:2022)
# )

#extract who subregions so that you can create cis for them
eh<- am.data.combined %>% 
  filter(year>2005) %>% 
  dplyr::select(location_name, who_subregion) %>% 
  arrange(location_name) %>% 
  distinct()
who_subregion_list <- as.vector(eh$who_subregion)

# Determine the number of subregions
Nsubregion <- length(unique(who_subregion_list))

# Extract the names of subregions
# subregion.list <- unique(who_subregion_list)
subregion.list <- c("AFRO-C", "AFRO-E", "AFRO-S", "AFRO-W", "EMRO")

# Step 1: Initialize an empty data frame for subregions
rearranged_data3 <- data.frame(
  location_name = rep(subregion.list, each = Nyears),
  year = rep(2006:2022, times = Nsubregion)
)

for (i in 1:N) {
  pred.bymsp.d_i <- t(matrix(samp[[i]]$latent[grep('country.year.year.idx', rownames(samp[[i]]$latent))], ncol = Ncountry)) +
    matrix(t(matrix(samp[[i]]$latent[grep('country.year.year.id', rownames(samp[[i]]$latent))][1:Ncountry])), nrow = Ncountry, ncol = Nyears) +
    matrix(linear.trend[as.numeric(country.year.year.id)], nrow = Ncountry) +
    samp[[i]]$latent[grep('Predictor', rownames(samp[[i]]$latent))] + # pred2
    # country.year.covariate.is_act * samp[[i]]$latent[grep('is_act', rownames(samp[[i]]$latent))] +
    country.year.covariate.oopfrac.linear.detrended * samp[[i]]$latent[grep('oopfrac.d', rownames(samp[[i]]$latent))] +
    country.year.covariate.eduagestdpc.linear.detrended * samp[[i]]$latent[grep('eduagestdpc.d', rownames(samp[[i]]$latent))] +
    country.year.covariate.hospbeds.linear.detrended * samp[[i]]$latent[grep('hospbeds.d', rownames(samp[[i]]$latent))] +
    country.year.covariate.malincid.linear.detrended * samp[[i]]$latent[grep('malincid.d', rownames(samp[[i]]$latent))] +
    country.year.covariate.anc1cov.linear.detrended * samp[[i]]$latent[grep('anc1cov.d', rownames(samp[[i]]$latent))] +
    country.year.covariate.anc4cov.linear.detrended * samp[[i]]$latent[grep('anc4cov.d', rownames(samp[[i]]$latent))] +
    country.year.covariate.hecap.linear.detrended * samp[[i]]$latent[grep('hecap.d', rownames(samp[[i]]$latent))] #+
  
  #for continent means
  weighted_pred <- pred.bymsp.d_i * pop_matrix
  weighted_mean <- colSums(weighted_pred) / colSums(pop_matrix)
  
  #for subregion means this gave me grief
  # weighted_subreg_pred <- pred.bymsp.d_i * pop_matrix[, 10]
  # Calculate population-weighted mean for each subregion
  # weighted_subreg_mean <- colSums(weighted_subreg_pred) / colSums(pop_matrix[, i])

  subreg_weighted_pred<- cbind(who_subregion, weighted_pred)
  subreg_weighted_pred<- as.data.frame(subreg_weighted_pred[, -1])
  subreg_weighted_pred <- subreg_weighted_pred %>% group_by(who_subregion) %>% summarise_all(sum)
  subreg_weighted_mean <- subreg_weighted_pred[,-1] / subregion_pop[, -1]
  # subreg_weighted_mean <- subreg_weighted_pred[,-1] / colSums(subregion_pop[, -1])
  # Create a column with a dynamic name
  col_name <- paste0("samp_", i)
  rearranged_data[[col_name]] <- as.vector(t(pred.bymsp.d_i))
  rearranged_data2[[col_name]] <- as.vector(t(weighted_mean))
  # rearranged_datax[[col_name]] <- as.vector(t(weighted_mean))
  rearranged_data3[[col_name]] <- as.vector(t(subreg_weighted_mean))
}
# Extracting location_name and year from rearranged_data - this code is redundant
# location_year <- rearranged_data[, c("location_name", "year")]
# location_year <- rearranged_data3[, c("location_name", "year")]
# mean_year <- rearranged_data2[, c("year")]

summary_continent <- data.frame(year = integer(),
                                mean_value = numeric(),
                                median_value = numeric(),
                                lci_value = numeric(),
                                uci_value = numeric(),
                                sd_value = numeric())

# summary_continents <- data.frame(year = integer(), #as mentioned -alternative to summary_continent
#                                 mean_value = numeric(),
#                                 median_value = numeric(),
#                                 lci_value = numeric(),
#                                 uci_value = numeric(),
#                                 sd_value = numeric())

# Creating an empty data frame to store summary statistics  
reg <- c("AFRO-C", "AFRO-E", "AFRO-S", "AFRO-W", "EMRO")
# summary_subregions <- data.frame(who_subregion = character(),
summary_subregion <- data.frame(location_name = character(),
                           year = integer(),
                           mean_value = numeric(),
                           median_value = numeric(),
                           lci_value = numeric(),
                           uci_value = numeric(),
                           sd_value = numeric())

# Creating an empty data frame to store summary statistics
summary_data <- data.frame(location_name = character(),
                           year = integer(),
                           mean_value = numeric(),
                           median_value = numeric(),
                           lci_value = numeric(),
                           uci_value = numeric(),
                           sd_value = numeric())
# Loop through each combination of location_name and year
for (loc in unique(rearranged_data$location_name)) {
  for (yr in unique(rearranged_data$year)) {
    # Subset the data for the current location_name and year
    subset_data <- rearranged_data[rearranged_data$location_name == loc & rearranged_data$year == yr, ]
    # Calculate summary statistics
    mean_val <- mean(unlist(subset_data[, -c(1, 2)]))
    median_val <- median(unlist(subset_data[, -c(1, 2)]))
    lci_val <- quantile(unlist(subset_data[, -c(1, 2)]), 0.025)
    uci_val <- quantile(unlist(subset_data[, -c(1, 2)]), 0.975)
    sd_val <- sd(unlist(subset_data[, -c(1, 2)]))
    # Append the summary statistics to the summary_data data frame
    summary_data <- rbind(summary_data, c(loc, yr, mean_val, median_val, lci_val, uci_val, sd_val))
  }
}

# # Split the data into chunks of 10 samples
# sample_chunks <- split.default(rearranged_datax[-1], rep(1:ceiling(ncol(rearranged_datax[-1])/100), each = 10, length.out = ncol(rearranged_datax[-1])))
# 
# # Apply the mean function to each chunk
# mean_samples <- lapply(sample_chunks, function(chunk) {
#   mean_sample <- colMeans(chunk)
#   return(mean_sample)
# })
# 
# # Convert the list of means into a data frame
# mean_samples_df <- do.call(rbind, mean_samples)

# Loop through each combination of location_name and year
for (yr in unique(rearranged_data2$year)) {
  # Subset the data for the current year
  subset_data <- rearranged_data2[rearranged_data2$year == yr, ]
  # Calculate summary statistics
  mean_val <- mean(unlist(subset_data[, -c(1, 2)]))
  median_val <- median(unlist(subset_data[, -c(1, 2)]))
  lci_val <- quantile(unlist(subset_data[, -c(1, 2)]), 0.025)
  uci_val <- quantile(unlist(subset_data[, -c(1, 2)]), 0.975)
  sd_val <- sd(unlist(subset_data[, -c(1, 2)]))
  # Append the summary statistics to the summary_data data frame
  summary_continent <- rbind(summary_continent, c(yr, mean_val, median_val, lci_val, uci_val, sd_val))
}
# ###alternative
# # Loop through each combination of location_name and year
# for (yr in unique(rearranged_datax$year)) {
#   # Subset the data for the current year
#   subset_data <- rearranged_datax[rearranged_datax$year == yr, ]
#   # Calculate summary statistics
#   mean_val <- mean(unlist(subset_data[, -c(1, 2)]))
#   median_val <- median(unlist(subset_data[, -c(1, 2)]))
#   lci_val <- quantile(unlist(subset_data[, -c(1, 2)]), 0.025)
#   uci_val <- quantile(unlist(subset_data[, -c(1, 2)]), 0.975)
#   sd_val <- sd(unlist(subset_data[, -c(1, 2)]))
#   # Append the summary statistics to the summary_data data frame
#   summary_continents <- rbind(summary_continents, c(yr, mean_val, median_val, lci_val, uci_val, sd_val))
# }

# Loop through each combination of subregion and year
for (subreg in unique(rearranged_data3$location_name)) {
  for (yr in unique(rearranged_data3$year)) {
    # Subset the data for the current subregion and year
    subset_data <- rearranged_data3[rearranged_data3$location_name == subreg & rearranged_data3$year == yr, ]
    # Calculate summary statistics
    mean_val <- mean(unlist(subset_data[, -c(1, 2)]))
    median_val <- median(unlist(subset_data[, -c(1, 2)]))
    lci_val <- quantile(unlist(subset_data[, -c(1, 2)]), 0.025)
    uci_val <- quantile(unlist(subset_data[, -c(1, 2)]), 0.975)
    sd_val <- sd(unlist(subset_data[, -c(1, 2)]))
    # Append the summary statistics to the summary_data data frame
    summary_subregion <- rbind(summary_subregion, c(subreg, yr, mean_val, median_val, lci_val, uci_val, sd_val))
  }
}
# Naming the columns
colnames(summary_data) <- c("location_name", "year", "mean_value", "median_value", "lower_ci", "upper_ci", "sd_value")
summary_data <- summary_data %>% mutate(mean_value=as.numeric(mean_value),median_value=as.numeric(median_value),lower_ci=as.numeric(lower_ci),upper_ci=as.numeric(upper_ci),sd_value = as.numeric(sd_value))

colnames(summary_continent) <- c("year", "mean_value", "median_value", "lower_ci", "upper_ci", "sd_value")
summary_continent <- summary_continent %>% mutate(mean_value=as.numeric(mean_value),median_value=as.numeric(median_value),lower_ci=as.numeric(lower_ci),upper_ci=as.numeric(upper_ci),sd_value = as.numeric(sd_value))
# 
# colnames(summary_continents) <- c("year", "mean_value", "median_value", "lower_ci", "upper_ci", "sd_value")
# summary_continents <- summary_continents %>% mutate(mean_value=as.numeric(mean_value),median_value=as.numeric(median_value),lower_ci=as.numeric(lower_ci),upper_ci=as.numeric(upper_ci),sd_value = as.numeric(sd_value))
# 
colnames(summary_subregion) <- c("location_name", "year", "mean_value", "median_value", "lower_ci", "upper_ci", "sd_value")
summary_subregion <- summary_subregion %>% mutate(mean_value=as.numeric(mean_value),median_value=as.numeric(median_value),lower_ci=as.numeric(lower_ci),upper_ci=as.numeric(upper_ci),sd_value = as.numeric(sd_value))


summary_data2 <- summary_data %>% 
  mutate(across(-c(1, 2), ilogit)) %>% 
  mutate(mean_value = as.numeric(mean_value), median_value = as.numeric(median_value), upper_ci = as.numeric(upper_ci), lower_ci = as.numeric(lower_ci),sd_value = as.numeric(sd_value), year = as.double(year)) %>%
  left_join(dplyr::select(am.data.combined, location_name, year, iso3, who_subregion, propdelay, treated_total)) %>% 
  left_join(delaypred.out.long)

###we don't need countries or regions now... 
summary_continent2 <- summary_continent %>% 
  mutate(across(-1, ilogit)) %>% 
  mutate(mean_value = as.numeric(mean_value), median_value = as.numeric(median_value), upper_ci = as.numeric(upper_ci), lower_ci = as.numeric(lower_ci),sd_value = as.numeric(sd_value), year = as.double(year)) #%>%

# ###we don't need countries or regions now... 
# summary_continents2 <- summary_continents %>% 
#   mutate(across(-1, ilogit)) %>% 
#   mutate(mean_value = as.numeric(mean_value), median_value = as.numeric(median_value), upper_ci = as.numeric(upper_ci), lower_ci = as.numeric(lower_ci),sd_value = as.numeric(sd_value), year = as.double(year)) #%>%
# 
##we don't need countries or regions now... 
summary_subregion2 <- summary_subregion %>% 
  mutate(across(-c(1, 2), ilogit)) %>% 
  mutate(mean_value = as.numeric(mean_value), median_value = as.numeric(median_value), upper_ci = as.numeric(upper_ci), lower_ci = as.numeric(lower_ci),sd_value = as.numeric(sd_value), year = as.double(year)) #%>%
# left_join(dplyr::select(am.data.combined, location_name, year, iso3, who_subregion, propdelay, treated_total)) %>% 

###write out files
write.csv(summary_data2, paste0(output.dir,output.folder,'/',output.folder,'_CIs_predicted_delay_table.csv'))
write.csv(summary_continent2, paste0(output.dir,output.folder,'/',output.folder,'_CIs_continent_predicted_delay_table.csv'))
write.csv(summary_subregion2, paste0(output.dir,output.folder,'/',output.folder,'_CIs_subregions_predicted_delay_table.csv'))

summary_data_d2 <- summary_data %>% 
  mutate(across(-c(1, 2), ilogit)) %>% 
  mutate(mean_value = as.numeric(mean_value), median_value = as.numeric(median_value), upper_ci = as.numeric(upper_ci), lower_ci = as.numeric(lower_ci),sd_value = as.numeric(sd_value), year = as.double(year)) %>%
  left_join(am.data.combined) %>% 
  left_join(delaypred.out.long)

write.csv(summary_data_d2, paste0(output.dir,output.folder,'/',output.folder,'_all.csv'))

#this is to allow catesian inn ggplot to work 
#https://gis.stackexchange.com/questions/287602/how-to-calculate-the-polygon-area-and-create-a-column-of-results-in-r
obj_is_vector = function(x){TRUE}

###plot 1 - all [model mean, calculated mean, observed, CIs]
ggplot(summary_data2, aes(x = year, y = mean_value)) +
  geom_line(aes(y = preddelay)) +
  geom_line(aes(y = mean_value), linetype = 2) +
  # geom_line(data = am.delay.table.forrasters, aes(x = year, y = preddelay_map), linetype = 3, color='red') +
  geom_ribbon(aes(ymin = lower_ci, ymax = upper_ci), alpha = 0.3) +
  facet_wrap(~iso3)+
  geom_point(aes(y = propdelay)) +
  theme_bw(base_size = 20)+
  coord_cartesian(ylim = c(0, 1))+
  labs(y = "Mean Delay", x = "Year")
ggsave(paste0(output.dir,output.folder,"/comapare-all-CIs.png"), width = 20, height = 14)


###plot 1 continentwide - all [model mean, calculated mean, observed, CIs]
# pops.weighted <- read.csv('pop.weighted.csv')

raw_data <- am.data.combined %>%
  filter(year>2005) %>% 
  group_by(year) %>%
  summarize(
    total_delay = sum(delay, na.rm = TRUE),
    total_treated = sum(treated_total, na.rm = TRUE),
    total_proportion_delayed = sum(propdelay * treated_total, na.rm = TRUE) / sum(treated_total, na.rm = TRUE)
  )

# # Plot 1: Continent-wide comparison
# ###plot 1 - all [model mean, calculated mean, observed, CIs]
# ggplot(summary_data2, aes(x = year, y = mean_value)) +
#   geom_line(aes(y = preddelay)) +
#   geom_line(aes(y = mean_value), linetype = 2) +
#   # geom_line(aes(y = median_value), linetype = 3) +
#   geom_ribbon(aes(ymin = lower_ci, ymax = upper_ci), alpha = 0.3) +
#   facet_wrap(~iso3)+
#   geom_point(aes(y = propdelay)) +
#   theme_bw(base_size = 20)+
#   coord_cartesian(ylim = c(0, 1))+
#   labs(y = "Mean Delay", X = "Year")
# ggsave(paste0(output.dir,output.folder,"/comapare-all-CIs.png"), width = 20, height = 14)

# Plot 1: Continent-wide comparison
ggplot() +
  geom_line(data = summary_continent2, aes(x = year, y = mean_value), linetype = 1) +
  # geom_line(data = pops.weighted, aes(x = year, y = am_pop_weighted), linetype = 2) +
  geom_line(data = continental_mean, aes(x = year, y = mean_value), linetype = 2, color = "blue") +
  geom_ribbon(data = summary_continent2, aes(x = year, ymin = lower_ci, ymax = upper_ci), alpha = 0.3) +
  geom_point(data = summary_data2, aes(x = year, y = propdelay, size = treated_total), color = "gray30") +
  # geom_point(data = raw_data, aes(x = year, y = total_proportion_delayed, size = total_treated), color = "red") +
  theme_bw(base_size = 20) +
  scale_x_continuous(breaks = unique(summary_data2$year), labels = unique(summary_data2$year)) +
  # coord_cartesian(ylim = c(0.2, 0.9)) +
  coord_cartesian(ylim = c(0, 1)) +
  labs(y = "Pop weighted Delay", x = "Year", size = "Total treated")+
  scale_size_continuous(name = "Total treated") +
  guides(size = guide_legend(title = "Total treated"))
ggsave(paste0(output.dir,output.folder,"/population-weighted-continent-all-CIs_3.png"), width = 20, height = 14)

# Plot 1: Continent-wide comparison
ggplot() +
  geom_line(data = summary_continent2, aes(x = year, y = mean_value), linetype = 1) +
  # geom_line(data = pops.weighted, aes(x = year, y = am_pop_weighted), linetype = 2) +
  # geom_line(data = continental_mean, aes(x = year, y = mean_value), linetype = 2, color = "blue") +
  geom_ribbon(data = summary_continent2, aes(x = year, ymin = lower_ci, ymax = upper_ci), alpha = 0.3) +
  geom_point(data = summary_data2, aes(x = year, y = propdelay, size = treated_total), color = "gray30") +
  # geom_point(data = raw_data, aes(x = year, y = total_proportion_delayed, size = total_treated), color = "red") +
  theme_bw(base_size = 20) +
  scale_x_continuous(breaks = unique(summary_data2$year), labels = unique(summary_data2$year)) +
  # coord_cartesian(ylim = c(0.2, 0.9)) +
  coord_cartesian(ylim = c(0, 1)) +
  labs(y = "Pop weighted Delay", x = "Year", size = "Total treated")+
  scale_size_continuous(name = "Total treated") +
  guides(size = guide_legend(title = "Total treated"))
ggsave(paste0(output.dir,output.folder,"/population-weighted-continent-all-CIs_2.png"), width = 20, height = 14)

# # Plot 1: Continent-wide comparison for testing difference between continent and continets
# ggplot() +
#   geom_line(data = summary_continent2, aes(x = year, y = mean_value), linetype = 1, color = "blue") +
#   geom_line(data = summary_continents2, aes(x = year, y = mean_value), linetype = 2, color = "red") +
#   geom_line(data = continental_mean, aes(x = year, y = mean_value), linetype = 2) +
#   geom_ribbon(data = summary_continent2, aes(x = year, ymin = lower_ci, ymax = upper_ci), alpha = 0.3, color = "blue") +
#   #geom_ribbon(data = summary_continents2, aes(x = year, ymin = lower_ci, ymax = upper_ci), alpha = 0.3, color = "red") +
#   #geom_point(data = summary_data2, aes(x = year, y = propdelay, size = treated_total), color = "gray30") +
#   #geom_point(data = raw_data, aes(x = year, y = total_proportion_delayed, size = total_treated)) +
#   theme_bw(base_size = 20) +
#   scale_x_continuous(breaks = unique(summary_data2$year), labels = unique(summary_data2$year)) +
#   # coord_cartesian(ylim = c(0.2, 0.9)) +
#   coord_cartesian(ylim = c(0, 1)) +
#   labs(y = "Pop weighted Delay", x = "Year", size = "Total treated")+
#   scale_size_continuous(name = "Total treated") +
#   guides(size = guide_legend(title = "Total treated"))


# ###plot 2 - testing subregions, Cis
# # Convert 'year' column to numeric
subregion_mean$year <- as.numeric(subregion_mean$year)
names(subregion_mean)[1] <- "location_name"
# Plot
# ggplot(subregion_mean, aes(x = year, y = mean_value, color = who_subregion)) +
ggplot(summary_subregion2, aes(x = year, y = mean_value, color = location_name)) +
  # geom_line(linetype = 2) +
  geom_line(data = subregion_mean, aes(x = year, y = mean_value)) +
  #geom_line(data = mean_data5, aes(x = year, y = mean_value), color = "black") +
  geom_ribbon(aes(ymin = lower_ci, ymax = upper_ci), alpha = 0.3) +
  theme_bw(base_size = 20) +
  facet_wrap(~location_name, nrow=1) +
  coord_cartesian(ylim = c(0, 1)) +
  labs(y = "Mean Delay", x = "Year", color = "Sub-region") # Added legend title
ggsave(paste0(output.dir,output.folder,"/subregion-compare-calc-means2.png"), width = 20, height = 5)


ggplot(summary_data2, aes(x = year, y = mean_value)) +
  # geom_line(aes(y = preddelay)) +
  geom_line(aes(y = mean_value), linetype = 2) +
  # geom_line(aes(y = median_value), linetype = 3) +
  geom_ribbon(aes(ymin = lower_ci, ymax = upper_ci), alpha = 0.3) +
  facet_wrap(~iso3)+
  geom_point(aes(y = propdelay)) +
  theme_bw(base_size = 20)+
  coord_cartesian(ylim = c(0, 1))+
  labs(y = "Mean Delay", x = "Year")
ggsave(paste0(output.dir,output.folder,"/compare-point-calc-means.png"), width = 20, height = 14)


###plot 2b - calculated mean vs observed, Cis
ggplot(subregion_mean, aes(x = year, y = mean_value, color = location_name)) +
  # geom_line() +  # Assuming you want to plot the calculated mean as a dashed line
  geom_smooth(method = "loess", se = F) +
  # geom_line(aes(y = preddelay)) +  # Uncomment this line if you want to add another line
  # geom_line(aes(y = median_value), linetype = 3) +  # Uncomment this line if you want to add another line
  geom_ribbon(data =summary_subregion2, aes(ymin = lower_ci, ymax = upper_ci), alpha = 0.3) +  # Uncomment this line if you want to add ribbon for CIs
  facet_wrap(~location_name, nrow=1) +  # Uncomment this line if you want to facet the plot by location_name
  # geom_point(aes(y = propdelay)) +  # Uncomment this line if you want to add points
  theme_bw(base_size = 20) +
  coord_cartesian(ylim = c(0, 1)) +
  labs(y = "Mean Delay", x = "Year")
ggsave(paste0(output.dir,output.folder,"/subregion_compare-point-calc-means-smoothing.png"), width = 20, height = 5)


###plot 3 - model mean, CIs
ggplot(summary_data2, aes(x = year, y = mean_value)) +
  geom_line(aes(y = preddelay)) +
  # geom_line(aes(y = mean_value), linetype = 2) +
  # geom_line(aes(y = median_value), linetype = 3) +
  geom_ribbon(aes(ymin = lower_ci, ymax = upper_ci), alpha = 0.3) +
  facet_wrap(~iso3)+
  # geom_point(aes(y = propdelay)) +
  theme_bw(base_size = 20)+
  coord_cartesian(ylim = c(0, 1))+
  labs(y = "Mean Delay", x = "Year")
ggsave(paste0(output.dir,output.folder,"/compare-model_mean_vs-CIs.png"), width = 20, height = 14)

###plot 4 - calculated means, CIs
ggplot(summary_data2, aes(x = year, y = mean_value)) +
  # geom_line(aes(y = preddelay)) +
  geom_line(aes(y = mean_value)) +
  # geom_line(aes(y = median_value), linetype = 3) +
  geom_ribbon(aes(ymin = lower_ci, ymax = upper_ci), alpha = 0.3) +
  facet_wrap(~iso3)+
  # geom_point(aes(y = propdelay)) +
  theme_bw(base_size = 20)+
  coord_cartesian(ylim = c(0, 1))+
  labs(y = "Mean Delay", x = "Year")
ggsave(paste0(output.dir,output.folder,"/compare-calc_mean_vs-CIs.png"), width = 20, height = 14)

# Create a scatter plot
plot(summary_data2$mean_value[summary_data2$year == 2010], summary_data2$mean_value[summary_data2$year == 2020], pch = 16, col = as.factor(summary_data2$iso3))

# Add labels using iso3
text(summary_data2$mean_value[summary_data2$year == 2010], summary_data2$mean_value[summary_data2$year == 2020], labels = summary_data2$iso3[summary_data2$year == 2010], pos = 3)
segments(-3, -3, 3, 3)

####################
am.delay.table_CIs<-cov.data %>%
  dplyr::select(location_name, uid, admin_level, year, year_id, who_region, who_subregion) %>%
  group_by(location_name, uid, admin_level, year, year_id, who_region, who_subregion) %>%
  summarise(year_id= mean(year_id)) %>%
  left_join(summary_data2) %>% 
  # filter(year >=2005)
  filter(year >2005)

am.delay.table.forrasters_CIs<- am.delay.table_CIs %>%
  rename(preddelay_map = preddelay) %>% 
  dplyr::select(who_subregion,location_name, uid, admin_level, year, preddelay_map, mean_value, median_value, upper_ci, lower_ci)

write.csv(am.delay.table.forrasters_CIs, paste0(output.dir,output.folder,'/',output.folder,'_predicted_delaytreat_forrasters_bym_relax_CIs.csv'))

# Output sing PDF file
pdf(paste0(output.dir, output.folder, '/predvsobserv.model1.1_el_ar1_edited_delay_ggplot.pdf'))

# Loop through each country
for (country_code in unique(summary_data2$iso3)) {
  
  # Subset data for the current country
  country_data <- subset(summary_data2, iso3 == country_code)
  
  # Create a ggplot object for the current country
  plot_country <- ggplot(country_data, aes(x = year, y = mean_value)) +
    geom_line(aes(y = preddelay)) +
    # geom_line(aes(y = mean_value), linetype = 2) +
    geom_ribbon(aes(ymin = lower_ci, ymax = upper_ci), alpha = 0.2) +
    geom_point(aes(y = propdelay, size = treated_total)) +
    geom_text(aes(label = treated_total), vjust = 1, hjust = 0.8, size = 3) +  # Add text labels
    theme_bw(base_size = 20) +
    coord_cartesian(ylim = c(0, 1)) +
    labs(y = "Mean Delay", x = "Year") +
    ggtitle(unique(country_data$location_name)) +
    guides(size = FALSE)  # Remove the legend for size
  
  # Save the ggplot object to the PDF
  print(plot_country)
}


# Close any open graphics devices
dev.off()

#save full env for future plot modifications
save.image(file = paste0(output.dir,output.folder, '/', output.folder,'_all.Rdata'))
# 
# ##if you try to plot them together with cis
# rural <- read.csv("/mnt/Z/Jailos/new_runx/Strict_delay/new_weighted2/rural.data/rural.datasubregion_mean.csv") %>% mutate('location_name'=who_subregion)
# ruralR <- read.csv("/mnt/Z/Jailos/new_runx/Relax_delay/new_weighted2/rural.data/rural.datasubregion_mean.csv") %>% mutate('location_name'=who_subregion)
# # rural <- read.csv("/mnt/Z/Jailos/new_runx/Strict_delay/new_weighted2/rural.data/rural.data_CIs_subregions_predicted_delay_table.csv")
# urban <- read.csv("/mnt/Z/Jailos/new_runx/Strict_delay/new_weighted2/urban.data/urban.datasubregion_mean.csv")%>% mutate('location_name'=who_subregion)
# urbanR <- read.csv("/mnt/Z/Jailos/new_runx/Relax_delay/new_weighted2/urban.data/urban.datasubregion_mean.csv")%>% mutate('location_name'=who_subregion)
# # urban <- read.csv("/mnt/Z/Jailos/new_runx/Strict_delay/new_weighted2/urban.data/urban.data_CIs_subregions_predicted_delay_table.csv")
# # x48 <- read.csv("/mnt/Z/Jailos/new_runx/Relax_delay/new_weighted2/inc/inc_CIs_subregions_predicted_delay_table.csv")
# # x48 <- read.csv("/mnt/Z/Jailos/new_runx/Relax_delay/new_weighted2/inc/inc_CIs_subregions_predicted_delay_table.csv")
# 
# ggplot() +
#   geom_line(data = rural, aes(x = year, y = mean_value, color = 'brown')) +
#   # geom_smooth(method = "loess", se = T)
#   geom_line(data = urban, aes(x = year, y = mean_value, color = 'blue'), linetype = 2) +
#   # geom_ribbon(data = rural, aes(x = year, ymin = lower_ci, ymax = upper_ci, color = 'brown'), alpha = 0.3) +
#   # geom_ribbon(data = urban, aes(x = year, ymin = lower_ci, ymax = upper_ci, color = 'blue'), alpha = 0.3) +
#   theme_bw(base_size = 20) +
#   facet_wrap(~location_name, nrow = 1) +
#   coord_cartesian(ylim = c(0, 1)) +
#   labs(y = "Mean Delay", x = "Year", color = "Sub-region") # Added legend title
# 
# 
# 
# # # Define manual color mappings and variable labels
# variable_colors <- c('urban' = 'purple', 'rural' = 'orange')
# variable_labels <- c('urban' = 'Urban pop', 'rural' = 'Rural pop')
# 
# # ggplot(data = rural, aes(x = year, y = mean_value), color = 'orange') +
# #   labs(x = "Year", y = "Proportional Treatment delay") +
# #   # geom_point(data = urban, aes(x = year, y = mean_value), linetype = 2, color = "purple") +
# #   # geom_point(data = rural, aes(x = year, y = mean_value), linetype = 2, color = "purple") +
# #   facet_grid(~ who_subregion, scales = "free_y") +
# #   ggtitle("Malaria Treatment delay") +
# #   theme(strip.text = element_text(size = 10, face = "bold")) +
# #   geom_smooth(data = rural, aes(color = location_name), method = "loess", se = F, span = 0.4, color = 'orange') +
# #   geom_smooth(data = ruralR, aes(color = location_name), method = "loess", se = F, span = 0.4, color = 'orange', linetype = 4) +
# #   geom_smooth(data = urban, aes(color = location_name), method = "loess", se = F, span = 0.4, color = "purple") +
# #   geom_smooth(data = urbanR, aes(color = location_name), method = "loess", se = F, span = 0.4, color = "purple", linetype = 4) +
# #   scale_color_manual(values = variable_colors, labels = variable_labels) +
# #   scale_y_continuous(limits = c(0, 1))
# # ggsave("Delay/plots/delay means compare categories-rurab.png", width = 10, height = 6, dpi = 300)
# 
# 
# # # Define manual color mappings and variable labels
# # variable_colors <- c('urban' = 'purple', 'rural' = 'orange')
# # variable_labels <- c('urban' = 'Urban pop', 'rural' = 'Rural pop')
# # 
# # # Plot the data
# # ggplot() +
# #   geom_smooth(data = rural, aes(x = year, y = mean_value, color = "rural"), method = "loess", se = FALSE, span = 0.4) +
# #   geom_smooth(data = ruralR, aes(x = year, y = mean_value, color = "rural"), linetype = "dotted", method = "loess", se = FALSE, span = 0.4) +
# #   geom_smooth(data = urban, aes(x = year, y = mean_value, color = "urban"), method = "loess", se = FALSE, span = 0.4) +
# #   geom_smooth(data = urbanR, aes(x = year, y = mean_value, color = "urban"), linetype = "dotted", method = "loess", se = FALSE, span = 0.4) +
# #   facet_grid(~ who_subregion, scales = "free_y") +
# #   labs(x = "Year", y = "Proportional Treatment delay", color = "Location", linetype = "Area Type") +
# #   ggtitle("Malaria Treatment delay") +
# #   theme(strip.text = element_text(size = 10, face = "bold")) +
# #   scale_color_manual(values = variable_colors, labels = variable_labels) +
# #   scale_linetype_manual(values = c("solid", "dashed"), labels = c("Rural", "Urban")) +
# #   scale_y_continuous(limits = c(0, 1)) +
# #   guides(color = guide_legend(title = NULL), linetype = guide_legend(title = NULL))
# # 
# # ggsave("Delay/plots/delay means compare categories-ruray.png", width = 10, height = 4, dpi = 300)
# 
# # Define manual color mappings and variable labels
# variable_colors <- c('urban' = 'purple', 'rural' = 'orange')
# variable_labels <- c('urban' = 'Urban pop', 'rural' = 'Rural pop')
# 
# # Plot the data
# ggplot() +
#   geom_smooth(data = rural, aes(x = year, y = mean_value, color = "rural"), method = "loess", se = FALSE, span = 0.4) +
#   geom_smooth(data = ruralR, aes(x = year, y = mean_value, color = "rural"), linetype = "dashed", method = "loess", se = FALSE, span = 0.4) +
#   geom_smooth(data = urban, aes(x = year, y = mean_value, color = "urban"), method = "loess", se = FALSE, span = 0.4) +
#   geom_smooth(data = urbanR, aes(x = year, y = mean_value, color = "urban"), linetype = "dashed", method = "loess", se = FALSE, span = 0.4) +
#   facet_grid(~ who_subregion, scales = "free_y") +
#   labs(x = "Year", y = "Proportional Treatment delay", color = "Location", linetype = "Area Type") +
#   ggtitle("Malaria Treatment delay") +
#   theme(strip.text = element_text(size = 10, face = "bold"),
#         legend.position = "bottom",         # Place legend at the bottom
#         legend.direction = "horizontal") +  # Make legend horizontal
#   scale_color_manual(values = variable_colors, labels = variable_labels) +
#   scale_linetype_manual(values = c("solid", "dashed"), labels = c("Rural", "Urban")) +
#   scale_y_continuous(limits = c(0, 1)) +
#   guides(color = guide_legend(title = NULL), linetype = guide_legend(title = NULL))
# ggsave("Delay/plots/delay means compare categories-ruraf.png", width = 10, height = 5, dpi = 300)
# 
# 
# ##if you try to plot them together with cis
# ruralc <- read.csv("/mnt/Z/Jailos/new_runx/Strict_delay/new_weighted2/rural.data/rural.data_CIs_continent_predicted_delay_table.csv")
# ruralRc <- read.csv("/mnt/Z/Jailos/new_runx/Relax_delay/new_weighted2/rural.data/rural.data_CIs_continent_predicted_delay_table.csv")
# # rural <- read.csv("/mnt/Z/Jailos/new_runx/Strict_delay/new_weighted2/rural.data/rural.data_CIs_subregions_predicted_delay_table.csv")
# urbanc <- read.csv("/mnt/Z/Jailos/new_runx/Strict_delay/new_weighted2/urban.data/urban.data_CIs_continent_predicted_delay_table.csv")
# urbanRc <- read.csv("/mnt/Z/Jailos/new_runx/Relax_delay/new_weighted2/urban.data/urban.data_CIs_continent_predicted_delay_table.csv")
# # urban <- read.csv("/mnt/Z/Jailos/new_runx/Strict_delay/new_weighted2/urban.data/urban.data_CIs_subregions_predicted_delay_table.csv")
# # x48 <- read.csv("/mnt/Z/Jailos/new_runx/Relax_delay/new_weighted2/inc/inc_CIs_subregions_predicted_delay_table.csv")
# # x48 <- read.csv("/mnt/Z/Jailos/new_runx/Relax_delay/new_weighted2/inc/inc_CIs_subregions_predicted_delay_table.csv")
# 
# # Plot 1: Continent-wide comparison
# ggplot() +
#   # geom_line(data = summary_continent2, aes(x = year, y = mean_value), linetype = 1) +
#   geom_smooth(data = ruralc, aes(x = year, y = mean_value, color = "rural"), method = "loess", se = FALSE, span = 0.4) +
#   geom_smooth(data = ruralRc, aes(x = year, y = mean_value, color = "rural"), linetype = "dashed", method = "loess", se = FALSE, span = 0.4) +
#   geom_smooth(data = urbanc, aes(x = year, y = mean_value, color = "urban"), method = "loess", se = FALSE, span = 0.4) +
#   geom_smooth(data = urbanRc, aes(x = year, y = mean_value, color = "urban"), linetype = "dashed", method = "loess", se = FALSE, span = 0.4) +
#   # geom_ribbon(data = ruralc, aes(x = year, ymin = lower_ci, ymax = upper_ci), alpha = 0.3) +
#   # geom_ribbon(data = ruralRc, aes(x = year, ymin = lower_ci, ymax = upper_ci), alpha = 0.3) +
#   # geom_ribbon(data = urbanc, aes(x = year, ymin = lower_ci, ymax = upper_ci), alpha = 0.3) +
#   # geom_ribbon(data = urbanRc, aes(x = year, ymin = lower_ci, ymax = upper_ci), alpha = 0.3) +
#   # geom_point(data = ruralc, aes(x = year, y = propdelay, size = treated_total), color = "gray30") +
#   # facet_grid(~ color, scales = "free_y") +
#   theme_bw(base_size = 20) +
#   scale_x_continuous(breaks = unique(ruralc$year), labels = unique(ruralc$year)) +
#   # coord_cartesian(ylim = c(0.2, 0.9)) +
#   coord_cartesian(ylim = c(0, 1)) +
#   labs(y = "Delay", x = "Year")
#   # scale_size_continuous(name = "Total treated") +
#   # guides(size = guide_legend(title = "Total treated"))
# ggsave("Delay/plots/population-weighted-continent-all-CIs_2y.png", width = 20, height = 14)
# 
# 
# 
# 
#rural vs urban
# ##if you try to plot them together with cis
#   ruralco <- read.csv("/mnt/Z/Jailos/new_runx/Strict_delay/new_weighted2/rural.data/rural.data_all.csv")
# ruralRco <- read.csv("/mnt/Z/Jailos/new_runx/Relax_delay/new_weighted2/rural.data/rural.data_all.csv")
# # rural <- read.csv("/mnt/Z/Jailos/new_runx/Strict_delay/new_weighted2/rural.data/rural.data_CIs_subregions_predicted_delay_table.csv")
# urbanco <- read.csv("/mnt/Z/Jailos/new_runx/Strict_delay/new_weighted2/urban.data/urban.data_all.csv")
# urbanRco <- read.csv("/mnt/Z/Jailos/new_runx/Relax_delay/new_weighted2/urban.data/urban.data_all.csv")
# # urban <- read.csv("/mnt/Z/Jailos/new_runx/Strict_delay/new_weighted2/urban.data/urban.data_CIs_subregions_predicted_delay_table.csv")
# # x48 <- read.csv("/mnt/Z/Jailos/new_runx/Relax_delay/new_weighted2/inc/inc_CIs_subregions_predicted_delay_table.csv")
# # x48 <- read.csv("/mnt/Z/Jailos/new_runx/Relax_delay/new_weighted2/inc/inc_CIs_subregions_predicted_delay_table.csv")
# 
# 
# 
# # Plot 1: Continent-wide comparison
# ggplot() +
#   # geom_line(data = summary_continent2, aes(x = year, y = mean_value), linetype = 1) +
#   geom_smooth(data = ruralco, aes(x = year, y = mean_value, color = "rural"), method = "loess", se = FALSE, span = 0.4) +
#   geom_smooth(data = ruralRco, aes(x = year, y = mean_value, color = "rural"), linetype = "dashed", method = "loess", se = FALSE, span = 0.4) +
#   geom_smooth(data = urbanco, aes(x = year, y = mean_value, color = "urban"), method = "loess", se = FALSE, span = 0.4) +
#   geom_smooth(data = urbanRco, aes(x = year, y = mean_value, color = "urban"), linetype = "dashed", method = "loess", se = FALSE, span = 0.4) +
#   # geom_ribbon(data = ruralc, aes(x = year, ymin = lower_ci, ymax = upper_ci), alpha = 0.3) +
#   # geom_ribbon(data = ruralRc, aes(x = year, ymin = lower_ci, ymax = upper_ci), alpha = 0.3) +
#   # geom_ribbon(data = urbanc, aes(x = year, ymin = lower_ci, ymax = upper_ci), alpha = 0.3) +
#   # geom_ribbon(data = urbanRc, aes(x = year, ymin = lower_ci, ymax = upper_ci), alpha = 0.3) +
#   # geom_point(data = ruralc, aes(x = year, y = propdelay, size = treated_total), color = "gray30") +
#   facet_wrap(~ iso3) +
#   theme_bw(base_size = 15) +
#   # scale_x_continuous(breaks = unique(ruralco$year), labels = unique(ruralco$year)) +
#   scale_x_continuous(breaks = pretty_breaks(n = 4))+
#   # coord_cartesian(ylim = c(0.2, 0.9)) +
#   coord_cartesian(ylim = c(0, 1)) +
#   labs(y = "Delay", x = "Year")
# # scale_size_continuous(name = "Total treated") +
# # guides(size = guide_legend(title = "Total treated"))
# ggsave("Delay/plots/population-weighted-country-all-CIs_all.png", width = 15, height = 15)



# #males vs females
# # ##if you try to plot them together with cis
# ruralco <- read.csv("/mnt/Z/Jailos/new_runx/Strict_delay/new_weighted2/male/male_all.csv")
# ruralRco <- read.csv("/mnt/Z/Jailos/new_runx/Relax_delay/new_weighted2/male/male_all.csv")
# # rural <- read.csv("/mnt/Z/Jailos/new_runx/Strict_delay/new_weighted2/rural.data/rural.data_CIs_subregions_predicted_delay_table.csv")
# urbanco <- read.csv("/mnt/Z/Jailos/new_runx/Strict_delay/new_weighted2/female/female_all.csv")
# urbanRco <- read.csv("/mnt/Z/Jailos/new_runx/Relax_delay/new_weighted2/female/female_all.csv")
# # urban <- read.csv("/mnt/Z/Jailos/new_runx/Strict_delay/new_weighted2/urban.data/urban.data_CIs_subregions_predicted_delay_table.csv")
# # x48 <- read.csv("/mnt/Z/Jailos/new_runx/Relax_delay/new_weighted2/inc/inc_CIs_subregions_predicted_delay_table.csv")
# # x48 <- read.csv("/mnt/Z/Jailos/new_runx/Relax_delay/new_weighted2/inc/inc_CIs_subregions_predicted_delay_table.csv")
# 
# 
# 
# # Plot 1: Continent-wide comparison
# ggplot() +
#   # geom_line(data = summary_continent2, aes(x = year, y = mean_value), linetype = 1) +
#   geom_smooth(data = ruralco, aes(x = year, y = mean_value, color = "male"), method = "loess", se = FALSE, span = 0.4) +
#   geom_smooth(data = ruralRco, aes(x = year, y = mean_value, color = "male"), linetype = "dashed", method = "loess", se = FALSE, span = 0.4) +
#   geom_smooth(data = urbanco, aes(x = year, y = mean_value, color = "female"), method = "loess", se = FALSE, span = 0.4) +
#   geom_smooth(data = urbanRco, aes(x = year, y = mean_value, color = "female"), linetype = "dashed", method = "loess", se = FALSE, span = 0.4) +
#   # geom_ribbon(data = ruralc, aes(x = year, ymin = lower_ci, ymax = upper_ci), alpha = 0.3) +
#   # geom_ribbon(data = ruralRc, aes(x = year, ymin = lower_ci, ymax = upper_ci), alpha = 0.3) +
#   # geom_ribbon(data = urbanc, aes(x = year, ymin = lower_ci, ymax = upper_ci), alpha = 0.3) +
#   # geom_ribbon(data = urbanRc, aes(x = year, ymin = lower_ci, ymax = upper_ci), alpha = 0.3) +
#   # geom_point(data = ruralc, aes(x = year, y = propdelay, size = treated_total), color = "gray30") +
#   facet_wrap(~ iso3) +
#   theme_bw(base_size = 15) +
#   # scale_x_continuous(breaks = unique(ruralco$year), labels = unique(ruralco$year)) +
#   scale_x_continuous(breaks = pretty_breaks(n = 4))+
#   # coord_cartesian(ylim = c(0.2, 0.9)) +
#   coord_cartesian(ylim = c(0, 1)) +
#   labs(y = "Delay", x = "Year")
# # scale_size_continuous(name = "Total treated") +
# # guides(size = guide_legend(title = "Total treated"))
# ggsave("Delay/plots/population-weighted-males_vs_females.png", width = 15, height = 15)


# #males vs females
# # ##if you try to plot them together with cis
# ruralco <- read.csv("/mnt/Z/Jailos/new_runx/Strict_delay/new_weighted2/age_high/age_high_all.csv")
# ruralRco <- read.csv("/mnt/Z/Jailos/new_runx/Relax_delay/new_weighted2/age_high/age_high_all.csv")
# # rural <- read.csv("/mnt/Z/Jailos/new_runx/Strict_delay/new_weighted2/rural.data/rural.data_CIs_subregions_predicted_delay_table.csv")
# urbanco <- read.csv("/mnt/Z/Jailos/new_runx/Strict_delay/new_weighted2/age_low/age_low_all.csv")
# urbanRco <- read.csv("/mnt/Z/Jailos/new_runx/Relax_delay/new_weighted2/age_low/age_low_all.csv")
# # urban <- read.csv("/mnt/Z/Jailos/new_runx/Strict_delay/new_weighted2/urban.data/urban.data_CIs_subregions_predicted_delay_table.csv")
# # x48 <- read.csv("/mnt/Z/Jailos/new_runx/Relax_delay/new_weighted2/inc/inc_CIs_subregions_predicted_delay_table.csv")
# # x48 <- read.csv("/mnt/Z/Jailos/new_runx/Relax_delay/new_weighted2/inc/inc_CIs_subregions_predicted_delay_table.csv")
# 
# 
# 
# # Plot 1: Continent-wide comparison
# ggplot() +
#   # geom_line(data = summary_continent2, aes(x = year, y = mean_value), linetype = 1) +
#   geom_smooth(data = ruralco, aes(x = year, y = mean_value, color = "age_high"), method = "loess", se = FALSE, span = 0.4) +
#   geom_smooth(data = ruralRco, aes(x = year, y = mean_value, color = "age_high"), linetype = "dashed", method = "loess", se = FALSE, span = 0.4) +
#   geom_smooth(data = urbanco, aes(x = year, y = mean_value, color = "age_low"), method = "loess", se = FALSE, span = 0.4) +
#   geom_smooth(data = urbanRco, aes(x = year, y = mean_value, color = "age_low"), linetype = "dashed", method = "loess", se = FALSE, span = 0.4) +
#   # geom_ribbon(data = ruralc, aes(x = year, ymin = lower_ci, ymax = upper_ci), alpha = 0.3) +
#   # geom_ribbon(data = ruralRc, aes(x = year, ymin = lower_ci, ymax = upper_ci), alpha = 0.3) +
#   # geom_ribbon(data = urbanc, aes(x = year, ymin = lower_ci, ymax = upper_ci), alpha = 0.3) +
#   # geom_ribbon(data = urbanRc, aes(x = year, ymin = lower_ci, ymax = upper_ci), alpha = 0.3) +
#   # geom_point(data = ruralc, aes(x = year, y = propdelay, size = treated_total), color = "gray30") +
#   facet_wrap(~ iso3) +
#   theme_bw(base_size = 15) +
#   # scale_x_continuous(breaks = unique(ruralco$year), labels = unique(ruralco$year)) +
#   scale_x_continuous(breaks = pretty_breaks(n = 4))+
#   # coord_cartesian(ylim = c(0.2, 0.9)) +
#   coord_cartesian(ylim = c(0, 1)) +
#   labs(y = "Delay", x = "Year")
# # scale_size_continuous(name = "Total treated") +
# # guides(size = guide_legend(title = "Total treated"))
# ggsave("Delay/plots/population-weighted-young_vs_old.png", width = 15, height = 15)
