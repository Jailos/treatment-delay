
## Covariates + standardizing + Truncate extreme values

# cov.list <- c("trtseek","propurban","measles1")

# assign(paste("country.year.covariate.", cov.list[1], sep=""),matrix(NA,nrow=Ncountry,ncol=Nyears))
# for (i in 1:Ncountry) {
#   for (j in 1:Nyears) {
#     assign(as.name(noquote(paste("country.year.covariate.", cov.list[1], sep="")))[i,j],(noquote(paste0("cov.data","$",cov.list[1]))[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]))
#   }
# }

# make_matrix <- function(data, Ncountry, Nyears, covariate_name, country_list) {
#   cov_matrix <- matrix(NA,nrow=Ncountry,ncol=Nyears)
#   for (i in 1:Ncountry) {
#     for (j in 1:Nyears) {
#       cov_matrix[i,j] <- data[[covariate_name]][as.character(data$location_name)==as.character(country_list[i]) & data$year==years[j]][1]
#     }
#   }
#   cov_matrix <- (cov_matrix-mean(cov_matrix,na.rm=T))/sd(cov_matrix,na.rm=T)
#   cov_matrix[cov_matrix > 3]  <- 3
#   cov_matrix[cov_matrix < -3] <- -3
#   cov_matrix
# }
# 
# country.year.covariate.trtseek <- make_matrix(cov.data, Ncountry, Nyears, country.list, "trtseek")
# country.year.covariate.propurban <- make_matrix(cov.data, Ncountry, Nyears, country.list, "propurban")
# 
# 
# 
# 
# 
# linear.trend <- lm(colMeans(country.year.covariate.trtseek,na.rm=TRUE) ~ years)$coefficients[2]*years+lm(colMeans(country.year.covariate.trtseek,na.rm=TRUE) ~ years)$coefficients[1]
# country.year.covariate.trtseek.linear.detrended <- as.numeric(country.year.covariate.trtseek)-linear.trend[as.numeric(country.year.year.id)]
# 


country.year.covariate.trtseek <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.covariate.trtseek[i,j] <- cov.data$trtseek[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]
  }
}
country.year.covariate.trtseek <- (country.year.covariate.trtseek-mean(country.year.covariate.trtseek,na.rm=T))/sd(country.year.covariate.trtseek,na.rm=T)
country.year.covariate.trtseek[country.year.covariate.trtseek > 3]  <- 3
country.year.covariate.trtseek[country.year.covariate.trtseek < -3] <- -3


country.year.covariate.propurban <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.covariate.propurban[i,j] <- cov.data$propurban[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]
  }
}

country.year.covariate.propurban <- (country.year.covariate.propurban-mean(country.year.covariate.propurban,na.rm=T))/sd(country.year.covariate.propurban,na.rm=T)
country.year.covariate.propurban[country.year.covariate.propurban > 3]  <- 3
country.year.covariate.propurban[country.year.covariate.propurban < -3] <- -3


country.year.covariate.gdppc <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.covariate.gdppc[i,j] <- cov.data$gdppc[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]
  }
}

country.year.covariate.gdppc <- (country.year.covariate.gdppc-mean(country.year.covariate.gdppc,na.rm=T))/sd(country.year.covariate.gdppc,na.rm=T)
country.year.covariate.gdppc[country.year.covariate.gdppc > 3]  <- 3
country.year.covariate.gdppc[country.year.covariate.gdppc < -3] <- -3


country.year.covariate.measles1 <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.covariate.measles1[i,j] <- cov.data$measlescov1[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]
  }
}

country.year.covariate.measles1 <- (country.year.covariate.measles1-mean(country.year.covariate.measles1,na.rm=T))/sd(country.year.covariate.measles1,na.rm=T)
country.year.covariate.measles1[country.year.covariate.measles1 > 3]  <- 3
country.year.covariate.measles1[country.year.covariate.measles1 < -3] <- -3


country.year.covariate.measles2 <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.covariate.measles2[i,j] <- cov.data$measlescov2[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]
  }
}

country.year.covariate.measles2 <- (country.year.covariate.measles2-mean(country.year.covariate.measles2,na.rm=T))/sd(country.year.covariate.measles2,na.rm=T)
country.year.covariate.measles2[country.year.covariate.measles2 > 3]  <- 3
country.year.covariate.measles2[country.year.covariate.measles2 < -3] <- -3


country.year.covariate.anc4cov <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.covariate.anc4cov[i,j] <- cov.data$anc4cov[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]
  }
}

country.year.covariate.anc4cov <- (country.year.covariate.anc4cov-mean(country.year.covariate.anc4cov,na.rm=T))/sd(country.year.covariate.anc4cov,na.rm=T)
country.year.covariate.anc4cov[country.year.covariate.anc4cov > 3]  <- 3
country.year.covariate.anc4cov[country.year.covariate.anc4cov < -3] <- -3


country.year.covariate.anc1cov <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.covariate.anc1cov[i,j] <- cov.data$anc1cov[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]
  }
}

country.year.covariate.anc1cov <- (country.year.covariate.anc1cov-mean(country.year.covariate.anc1cov,na.rm=T))/sd(country.year.covariate.anc1cov,na.rm=T)
country.year.covariate.anc1cov[country.year.covariate.anc1cov > 3]  <- 3
country.year.covariate.anc1cov[country.year.covariate.anc1cov < -3] <- -3


country.year.covariate.dpt3cov <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.covariate.dpt3cov[i,j] <- cov.data$dpt3cov[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]
  }
}

country.year.covariate.dpt3cov <- (country.year.covariate.dpt3cov-mean(country.year.covariate.dpt3cov,na.rm=T))/sd(country.year.covariate.dpt3cov,na.rm=T)
country.year.covariate.dpt3cov[country.year.covariate.dpt3cov > 3]  <- 3
country.year.covariate.dpt3cov[country.year.covariate.dpt3cov < -3] <- -3


country.year.covariate.oopfrac <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.covariate.oopfrac[i,j] <- cov.data$oopfrac[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]
  }
}

country.year.covariate.oopfrac <- (country.year.covariate.oopfrac-mean(country.year.covariate.oopfrac,na.rm=T))/sd(country.year.covariate.oopfrac,na.rm=T)
country.year.covariate.oopfrac[country.year.covariate.oopfrac > 3]  <- 3
country.year.covariate.oopfrac[country.year.covariate.oopfrac < -3] <- -3


country.year.covariate.hcaccess <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.covariate.hcaccess[i,j] <- cov.data$hcaccess[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]
  }
}

country.year.covariate.hcaccess <- (country.year.covariate.hcaccess-mean(country.year.covariate.hcaccess,na.rm=T))/sd(country.year.covariate.hcaccess,na.rm=T)
country.year.covariate.hcaccess[country.year.covariate.hcaccess > 3]  <- 3
country.year.covariate.hcaccess[country.year.covariate.hcaccess < -3] <- -3


country.year.covariate.eduallagsx <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.covariate.eduallagsx[i,j] <- cov.data$eduallagsx[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]
  }
}


country.year.covariate.eduallagsx <- (country.year.covariate.eduallagsx-mean(country.year.covariate.eduallagsx,na.rm=T))/sd(country.year.covariate.eduallagsx,na.rm=T)
country.year.covariate.eduallagsx[country.year.covariate.eduallagsx > 3]  <- 3
country.year.covariate.eduallagsx[country.year.covariate.eduallagsx < -3] <- -3


country.year.covariate.sbacov <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.covariate.sbacov[i,j] <- cov.data$sbacov[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]
  }
}

country.year.covariate.sbacov <- (country.year.covariate.sbacov-mean(country.year.covariate.sbacov,na.rm=T))/sd(country.year.covariate.sbacov,na.rm=T)
country.year.covariate.sbacov[country.year.covariate.sbacov > 3]  <- 3
country.year.covariate.sbacov[country.year.covariate.sbacov < -3] <- -3


country.year.covariate.hecap <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.covariate.hecap[i,j] <- cov.data$hecap[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]
  }
}

country.year.covariate.hecap <- (country.year.covariate.hecap-mean(country.year.covariate.hecap,na.rm=T))/sd(country.year.covariate.hecap,na.rm=T)
country.year.covariate.hecap[country.year.covariate.hecap > 3]  <- 3
country.year.covariate.hecap[country.year.covariate.hecap < -3] <- -3


country.year.covariate.haqi <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.covariate.haqi[i,j] <- cov.data$haqi[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]
  }
}

country.year.covariate.haqi <- (country.year.covariate.haqi-mean(country.year.covariate.haqi,na.rm=T))/sd(country.year.covariate.haqi,na.rm=T)
country.year.covariate.haqi[country.year.covariate.haqi > 3]  <- 3
country.year.covariate.haqi[country.year.covariate.haqi < -3] <- -3


country.year.covariate.actyears20 <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.covariate.actyears20[i,j] <- cov.data$actyears20[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]
  }
}

country.year.covariate.actyears20 <- (country.year.covariate.actyears20-mean(country.year.covariate.actyears20,na.rm=T))/sd(country.year.covariate.actyears20,na.rm=T)
country.year.covariate.actyears20[country.year.covariate.actyears20 > 3]  <- 3
country.year.covariate.actyears20[country.year.covariate.actyears20 < -3] <- -3


country.year.covariate.logthepc <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.covariate.logthepc[i,j] <- cov.data$logthepc[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]
  }
}


country.year.covariate.logthepc <- (country.year.covariate.logthepc-mean(country.year.covariate.logthepc,na.rm=T))/sd(country.year.covariate.logthepc,na.rm=T)
country.year.covariate.logthepc[country.year.covariate.logthepc > 3]  <- 3
country.year.covariate.logthepc[country.year.covariate.logthepc < -3] <- -3


country.year.covariate.ldipc <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.covariate.ldipc[i,j] <- cov.data$ldipc[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]
  }
}

country.year.covariate.ldipc <- (country.year.covariate.ldipc-mean(country.year.covariate.ldipc,na.rm=T))/sd(country.year.covariate.ldipc,na.rm=T)
country.year.covariate.ldipc[country.year.covariate.ldipc > 3]  <- 3
country.year.covariate.ldipc[country.year.covariate.ldipc < -3] <- -3


country.year.covariate.malincid <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.covariate.malincid[i,j] <- cov.data$malincid[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]
  }
}

country.year.covariate.malincid <- (country.year.covariate.malincid-mean(country.year.covariate.malincid,na.rm=T))/sd(country.year.covariate.malincid,na.rm=T)
country.year.covariate.malincid[country.year.covariate.malincid > 3]  <- 3
country.year.covariate.malincid[country.year.covariate.malincid < -3] <- -3

country.year.covariate.indvhealth <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.covariate.indvhealth[i,j] <- cov.data$indvhealth[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]
  }
}

country.year.covariate.indvhealth <- (country.year.covariate.indvhealth-mean(country.year.covariate.indvhealth,na.rm=T))/sd(country.year.covariate.indvhealth,na.rm=T)
country.year.covariate.indvhealth[country.year.covariate.indvhealth > 3]  <- 3
country.year.covariate.indvhealth[country.year.covariate.indvhealth < -3] <- -3

##new
country.year.covariate.ifdcov <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.covariate.ifdcov[i,j] <- cov.data$ifdcov[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]
  }
}


country.year.covariate.ifdcov <- (country.year.covariate.ifdcov-mean(country.year.covariate.ifdcov,na.rm=T))/sd(country.year.covariate.ifdcov,na.rm=T)
country.year.covariate.ifdcov[country.year.covariate.ifdcov > 3]  <- 3
country.year.covariate.ifdcov[country.year.covariate.ifdcov < -3] <- -3


country.year.covariate.univcover <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.covariate.univcover[i,j] <- cov.data$univcover[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]
  }
}

country.year.covariate.univcover <- (country.year.covariate.univcover-mean(country.year.covariate.univcover,na.rm=T))/sd(country.year.covariate.univcover,na.rm=T)
country.year.covariate.univcover[country.year.covariate.univcover > 3]  <- 3
country.year.covariate.univcover[country.year.covariate.univcover < -3] <- -3



country.year.covariate.hospbeds <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.covariate.hospbeds[i,j] <- cov.data$hospbeds[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]
  }
}

country.year.covariate.hospbeds <- (country.year.covariate.hospbeds-mean(country.year.covariate.hospbeds,na.rm=T))/sd(country.year.covariate.hospbeds,na.rm=T)
country.year.covariate.hospbeds[country.year.covariate.hospbeds > 3]  <- 3
country.year.covariate.hospbeds[country.year.covariate.hospbeds < -3] <- -3

country.year.covariate.underweight <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.covariate.underweight[i,j] <- cov.data$underweight[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]
  }
}

country.year.covariate.underweight <- (country.year.covariate.underweight-mean(country.year.covariate.underweight,na.rm=T))/sd(country.year.covariate.underweight,na.rm=T)
country.year.covariate.underweight[country.year.covariate.underweight > 3]  <- 3
country.year.covariate.underweight[country.year.covariate.underweight < -3] <- -3


country.year.covariate.accessibility <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.covariate.accessibility[i,j] <- cov.data$accessibility[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]
  }
}


country.year.covariate.accessibility <- (country.year.covariate.accessibility-mean(country.year.covariate.accessibility,na.rm=T))/sd(country.year.covariate.accessibility,na.rm=T)
country.year.covariate.accessibility[country.year.covariate.accessibility > 3]  <- 3
country.year.covariate.accessibility[country.year.covariate.accessibility < -3] <- -3


country.year.covariate.educyrspc <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.covariate.educyrspc[i,j] <- cov.data$educyrspc[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]
  }
}

country.year.covariate.educyrspc <- (country.year.covariate.educyrspc-mean(country.year.covariate.educyrspc,na.rm=T))/sd(country.year.covariate.educyrspc,na.rm=T)
country.year.covariate.educyrspc[country.year.covariate.educyrspc > 3]  <- 3
country.year.covariate.educyrspc[country.year.covariate.educyrspc < -3] <- -3



country.year.covariate.viirs_nighttime <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.covariate.viirs_nighttime[i,j] <- cov.data$viirs_nighttime[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]
  }
}

country.year.covariate.viirs_nighttime <- (country.year.covariate.viirs_nighttime-mean(country.year.covariate.viirs_nighttime,na.rm=T))/sd(country.year.covariate.viirs_nighttime,na.rm=T)
country.year.covariate.viirs_nighttime[country.year.covariate.viirs_nighttime > 3]  <- 3
country.year.covariate.viirs_nighttime[country.year.covariate.viirs_nighttime < -3] <- -3

country.year.covariate.eduagestdpc <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.covariate.eduagestdpc[i,j] <- cov.data$eduagestdpc[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]
  }
}

country.year.covariate.eduagestdpc <- (country.year.covariate.eduagestdpc-mean(country.year.covariate.eduagestdpc,na.rm=T))/sd(country.year.covariate.eduagestdpc,na.rm=T)
country.year.covariate.eduagestdpc[country.year.covariate.eduagestdpc > 3]  <- 3
country.year.covariate.eduagestdpc[country.year.covariate.eduagestdpc < -3] <- -3


# country.year.covariate.ptrt_1stpopn <- matrix(NA,nrow=Ncountry,ncol=Nyears)
# for (i in 1:Ncountry) {
#   for (j in 1:Nyears) {
#     country.year.covariate.ptrt_1stpopn[i,j] <- cov.data$ptrt_1stpopn[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]
#   }
# }
# 
# country.year.covariate.ptrt_1stpopn <- (country.year.covariate.ptrt_1stpopn-mean(country.year.covariate.ptrt_1stpopn,na.rm=T))/sd(country.year.covariate.ptrt_1stpopn,na.rm=T)
# country.year.covariate.ptrt_1stpopn[country.year.covariate.ptrt_1stpopn > 3]  <- 3
# country.year.covariate.ptrt_1stpopn[country.year.covariate.ptrt_1stpopn < -3] <- -3
# 

country.year.covariate.is_act <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.covariate.is_act[i,j] <- cov.data$is_act[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]
  }
}



## Country, year and country.year index
country.year.country.id <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.country.id[i,j] <- i
  }
}
country.year.year.id <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.year.id[i,j] <- j
  }
}

# country.year.countryyear.id <- matrix(NA,nrow=Ncountry,ncol=Nyears)
# for (i in 1:Ncountry) {
#   for (j in 1:Nyears) {
#     country.year.countryyear.id[i,j] <- noquote(paste0(i,".", j))
#   }
# }

## Regional Index and covariates/identifiers
whoregions <- unique(cov.data$who_region)
country.year.whoregion.id <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.whoregion.id[i,j] <- match(as.character(cov.data$who_region[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]),as.character(whoregions))
  }
}

country.year.whoregion.afro.cov <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.whoregion.afro.cov[i,j] <- ifelse(as.character((cov.data$who_region=="AFRO")[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]),1,0)
  }
}

country.year.whoregion.emro.cov <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.whoregion.emro.cov[i,j] <- ifelse(as.character((cov.data$who_region=="EMRO")[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]),1,0)
  }
}

country.year.whoregion.euro.cov <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.whoregion.euro.cov[i,j] <- ifelse(as.character((cov.data$who_region=="EURO")[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]),1,0)
  }
}

country.year.whoregion.paho.cov <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.whoregion.paho.cov[i,j] <- ifelse(as.character((cov.data$who_region=="PAHO")[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]),1,0)
  }
}

country.year.whoregion.searo.cov <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.whoregion.searo.cov[i,j] <- ifelse(as.character((cov.data$who_region=="SEARO")[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]),1,0)
  }
}

country.year.whoregion.wpro.cov <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.whoregion.wpro.cov[i,j] <- ifelse(as.character((cov.data$who_region=="WPRO")[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]),1,0)
  }
}


## Sub_regional Index and covariates/identifiers
whosubregions <- unique(cov.data$who_subregion)
country.year.whosubregion.id <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.whosubregion.id[i,j] <- match(as.character(cov.data$who_subregion[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]),as.character(whosubregions))
  }
}

country.year.whosubregion.afro.c.cov <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.whosubregion.afro.c.cov[i,j] <- ifelse(as.character((cov.data$who_subregion=="AFRO-C")[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]),1,0)
  }
}

country.year.whosubregion.afro.e.cov <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.whosubregion.afro.e.cov[i,j] <- ifelse(as.character((cov.data$who_subregion=="AFRO-E")[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]),1,0)
  }
}

country.year.whosubregion.afro.s.cov <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.whosubregion.afro.s.cov[i,j] <- ifelse(as.character((cov.data$who_subregion=="AFRO-S")[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]),1,0)
  }
}

country.year.whosubregion.afro.w.cov <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.whosubregion.afro.w.cov[i,j] <- ifelse(as.character((cov.data$who_subregion=="AFRO-W")[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]),1,0)
  }
}


country.year.whosubregion.emro.cov <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.whosubregion.emro.cov[i,j] <- ifelse(as.character((cov.data$who_subregion=="EMRO")[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]),1,0)
  }
}

country.year.whosubregion.euro.cov <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.whosubregion.euro.cov[i,j] <- ifelse(as.character((cov.data$who_subregion=="EURO")[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]),1,0)
  }
}

country.year.whosubregion.paho.cov <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.whosubregion.paho.cov[i,j] <- ifelse(as.character((cov.data$who_subregion=="PAHO")[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]),1,0)
  }
}

country.year.whosubregion.searo.cov <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.whosubregion.searo.cov[i,j] <- ifelse(as.character((cov.data$who_subregion=="SEARO")[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]),1,0)
  }
}

country.year.whosubregion.wpro.cov <- matrix(NA,nrow=Ncountry,ncol=Nyears)
for (i in 1:Ncountry) {
  for (j in 1:Nyears) {
    country.year.whosubregion.wpro.cov[i,j] <- ifelse(as.character((cov.data$who_subregion=="WPRO")[as.character(cov.data$location_name)==as.character(country.list[i]) & cov.data$year==years[j]][1]),1,0)
  }
}


# gen iter1 = trtseek*propurban

## De-trending covariates

linear.trend <- lm(colMeans(country.year.covariate.propurban,na.rm=TRUE) ~ years)$coefficients[2]*years+lm(colMeans(country.year.covariate.propurban,na.rm=TRUE) ~ years)$coefficients[1]
country.year.covariate.propurban.linear.detrended <- as.numeric(country.year.covariate.propurban)-linear.trend[as.numeric(country.year.year.id)]

linear.trend <- lm(colMeans(country.year.covariate.measles1,na.rm=TRUE) ~ years)$coefficients[2]*years+lm(colMeans(country.year.covariate.measles1,na.rm=TRUE) ~ years)$coefficients[1]
country.year.covariate.measles1.linear.detrended <- as.numeric(country.year.covariate.measles1)-linear.trend[as.numeric(country.year.year.id)]

linear.trend <- lm(colMeans(country.year.covariate.measles2,na.rm=TRUE) ~ years)$coefficients[2]*years+lm(colMeans(country.year.covariate.measles2,na.rm=TRUE) ~ years)$coefficients[1]
country.year.covariate.measles2.linear.detrended <- as.numeric(country.year.covariate.measles2)-linear.trend[as.numeric(country.year.year.id)]

linear.trend <- lm(colMeans(country.year.covariate.trtseek,na.rm=TRUE) ~ years)$coefficients[2]*years+lm(colMeans(country.year.covariate.trtseek,na.rm=TRUE) ~ years)$coefficients[1]
country.year.covariate.trtseek.linear.detrended <- as.numeric(country.year.covariate.trtseek)-linear.trend[as.numeric(country.year.year.id)]

linear.trend <- lm(colMeans(country.year.covariate.anc4cov,na.rm=TRUE) ~ years)$coefficients[2]*years+lm(colMeans(country.year.covariate.anc4cov,na.rm=TRUE) ~ years)$coefficients[1]
country.year.covariate.anc4cov.linear.detrended <- as.numeric(country.year.covariate.anc4cov)-linear.trend[as.numeric(country.year.year.id)]

linear.trend <- lm(colMeans(country.year.covariate.anc1cov,na.rm=TRUE) ~ years)$coefficients[2]*years+lm(colMeans(country.year.covariate.anc1cov,na.rm=TRUE) ~ years)$coefficients[1]
country.year.covariate.anc1cov.linear.detrended <- as.numeric(country.year.covariate.anc1cov)-linear.trend[as.numeric(country.year.year.id)]

linear.trend <- lm(colMeans(country.year.covariate.dpt3cov,na.rm=TRUE) ~ years)$coefficients[2]*years+lm(colMeans(country.year.covariate.dpt3cov,na.rm=TRUE) ~ years)$coefficients[1]
country.year.covariate.dpt3cov.linear.detrended <- as.numeric(country.year.covariate.dpt3cov)-linear.trend[as.numeric(country.year.year.id)]

linear.trend <- lm(colMeans(country.year.covariate.oopfrac,na.rm=TRUE) ~ years)$coefficients[2]*years+lm(colMeans(country.year.covariate.oopfrac,na.rm=TRUE) ~ years)$coefficients[1]
country.year.covariate.oopfrac.linear.detrended <- as.numeric(country.year.covariate.oopfrac)-linear.trend[as.numeric(country.year.year.id)]

linear.trend <- lm(colMeans(country.year.covariate.hcaccess,na.rm=TRUE) ~ years)$coefficients[2]*years+lm(colMeans(country.year.covariate.hcaccess,na.rm=TRUE) ~ years)$coefficients[1]
country.year.covariate.hcaccess.linear.detrended <- as.numeric(country.year.covariate.hcaccess)-linear.trend[as.numeric(country.year.year.id)]

linear.trend <- lm(colMeans(country.year.covariate.eduallagsx,na.rm=TRUE) ~ years)$coefficients[2]*years+lm(colMeans(country.year.covariate.eduallagsx,na.rm=TRUE) ~ years)$coefficients[1]
country.year.covariate.eduallagsx.linear.detrended <- as.numeric(country.year.covariate.eduallagsx)-linear.trend[as.numeric(country.year.year.id)]

linear.trend <- lm(colMeans(country.year.covariate.sbacov,na.rm=TRUE) ~ years)$coefficients[2]*years+lm(colMeans(country.year.covariate.sbacov,na.rm=TRUE) ~ years)$coefficients[1]
country.year.covariate.sbacov.linear.detrended <- as.numeric(country.year.covariate.sbacov)-linear.trend[as.numeric(country.year.year.id)]

linear.trend <- lm(colMeans(country.year.covariate.hecap,na.rm=TRUE) ~ years)$coefficients[2]*years+lm(colMeans(country.year.covariate.hecap,na.rm=TRUE) ~ years)$coefficients[1]
country.year.covariate.hecap.linear.detrended <- as.numeric(country.year.covariate.hecap)-linear.trend[as.numeric(country.year.year.id)]

linear.trend <- lm(colMeans(country.year.covariate.haqi,na.rm=TRUE) ~ years)$coefficients[2]*years+lm(colMeans(country.year.covariate.haqi,na.rm=TRUE) ~ years)$coefficients[1]
country.year.covariate.haqi.linear.detrended <- as.numeric(country.year.covariate.haqi)-linear.trend[as.numeric(country.year.year.id)]

linear.trend <- lm(colMeans(country.year.covariate.actyears20,na.rm=TRUE) ~ years)$coefficients[2]*years+lm(colMeans(country.year.covariate.actyears20,na.rm=TRUE) ~ years)$coefficients[1]
country.year.covariate.actyears20.linear.detrended <- as.numeric(country.year.covariate.actyears20)-linear.trend[as.numeric(country.year.year.id)]

linear.trend <- lm(colMeans(country.year.covariate.logthepc,na.rm=TRUE) ~ years)$coefficients[2]*years+lm(colMeans(country.year.covariate.logthepc,na.rm=TRUE) ~ years)$coefficients[1]
country.year.covariate.logthepc.linear.detrended <- as.numeric(country.year.covariate.logthepc)-linear.trend[as.numeric(country.year.year.id)]

linear.trend <- lm(colMeans(country.year.covariate.ldipc,na.rm=TRUE) ~ years)$coefficients[2]*years+lm(colMeans(country.year.covariate.ldipc,na.rm=TRUE) ~ years)$coefficients[1]
country.year.covariate.ldipc.linear.detrended <- as.numeric(country.year.covariate.ldipc)-linear.trend[as.numeric(country.year.year.id)]


linear.trend <- lm(colMeans(country.year.covariate.gdppc,na.rm=TRUE) ~ years)$coefficients[2]*years+lm(colMeans(country.year.covariate.gdppc,na.rm=TRUE) ~ years)$coefficients[1]
country.year.covariate.gdppc.linear.detrended <- as.numeric(country.year.covariate.gdppc)-linear.trend[as.numeric(country.year.year.id)]

linear.trend <- lm(colMeans(country.year.covariate.malincid,na.rm=TRUE) ~ years)$coefficients[2]*years+lm(colMeans(country.year.covariate.malincid,na.rm=TRUE) ~ years)$coefficients[1]
country.year.covariate.malincid.linear.detrended <- as.numeric(country.year.covariate.malincid)-linear.trend[as.numeric(country.year.year.id)]


linear.trend <- lm(colMeans(country.year.covariate.indvhealth,na.rm=TRUE) ~ years)$coefficients[2]*years+lm(colMeans(country.year.covariate.indvhealth,na.rm=TRUE) ~ years)$coefficients[1]
country.year.covariate.indvhealth.linear.detrended <- as.numeric(country.year.covariate.indvhealth)-linear.trend[as.numeric(country.year.year.id)]

linear.trend <- lm(colMeans(country.year.covariate.ifdcov,na.rm=TRUE) ~ years)$coefficients[2]*years+lm(colMeans(country.year.covariate.ifdcov,na.rm=TRUE) ~ years)$coefficients[1]
country.year.covariate.ifdcov.linear.detrended <- as.numeric(country.year.covariate.ifdcov)-linear.trend[as.numeric(country.year.year.id)]



linear.trend <- lm(colMeans(country.year.covariate.univcover,na.rm=TRUE) ~ years)$coefficients[2]*years+lm(colMeans(country.year.covariate.univcover,na.rm=TRUE) ~ years)$coefficients[1]
country.year.covariate.univcover.linear.detrended <- as.numeric(country.year.covariate.univcover)-linear.trend[as.numeric(country.year.year.id)]

linear.trend <- lm(colMeans(country.year.covariate.hospbeds,na.rm=TRUE) ~ years)$coefficients[2]*years+lm(colMeans(country.year.covariate.hospbeds,na.rm=TRUE) ~ years)$coefficients[1]
country.year.covariate.hospbeds.linear.detrended <- as.numeric(country.year.covariate.hospbeds)-linear.trend[as.numeric(country.year.year.id)]


linear.trend <- lm(colMeans(country.year.covariate.underweight,na.rm=TRUE) ~ years)$coefficients[2]*years+lm(colMeans(country.year.covariate.underweight,na.rm=TRUE) ~ years)$coefficients[1]
country.year.covariate.underweight.linear.detrended <- as.numeric(country.year.covariate.underweight)-linear.trend[as.numeric(country.year.year.id)]

linear.trend <- lm(colMeans(country.year.covariate.accessibility,na.rm=TRUE) ~ years)$coefficients[2]*years+lm(colMeans(country.year.covariate.accessibility,na.rm=TRUE) ~ years)$coefficients[1]
country.year.covariate.accessibility.linear.detrended <- as.numeric(country.year.covariate.accessibility)-linear.trend[as.numeric(country.year.year.id)]



linear.trend <- lm(colMeans(country.year.covariate.educyrspc,na.rm=TRUE) ~ years)$coefficients[2]*years+lm(colMeans(country.year.covariate.educyrspc,na.rm=TRUE) ~ years)$coefficients[1]
country.year.covariate.educyrspc.linear.detrended <- as.numeric(country.year.covariate.educyrspc)-linear.trend[as.numeric(country.year.year.id)]

linear.trend <- lm(colMeans(country.year.covariate.eduagestdpc,na.rm=TRUE) ~ years)$coefficients[2]*years+lm(colMeans(country.year.covariate.eduagestdpc,na.rm=TRUE) ~ years)$coefficients[1]
country.year.covariate.eduagestdpc.linear.detrended <- as.numeric(country.year.covariate.eduagestdpc)-linear.trend[as.numeric(country.year.year.id)]


linear.trend <- lm(colMeans(country.year.covariate.viirs_nighttime,na.rm=TRUE) ~ years)$coefficients[2]*years+lm(colMeans(country.year.covariate.viirs_nighttime,na.rm=TRUE) ~ years)$coefficients[1]
country.year.covariate.viirs_nighttime.linear.detrended <- as.numeric(country.year.covariate.viirs_nighttime)-linear.trend[as.numeric(country.year.year.id)]

# linear.trend <- lm(colMeans(country.year.covariate.ptrt_1stpopn,na.rm=TRUE) ~ years)$coefficients[2]*years+lm(colMeans(country.year.covariate.ptrt_1stpopn,na.rm=TRUE) ~ years)$coefficients[1]
# country.year.covariate.ptrt_1stpopn.linear.detrended <- as.numeric(country.year.covariate.ptrt_1stpopn)-linear.trend[as.numeric(country.year.year.id)]


