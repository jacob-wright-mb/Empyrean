require(data.table)
require(stringr)
library(readxl)

CP_year <- '2026'
CP_month <- '11'
CP_day <- '30'

ftp_new <- read.csv("./FTP_Compare/2026/20261130/20261130_FTP.csv")


ftp_old <- read.csv("./FTP_Compare/2026/20261130/20261031_FTP.csv")


# secid_map <- read_excel("C:/Local Files/ftp_compare/20260331_ftp_secid_map.xlsx")

setDT(ftp_old)
setDT(ftp_new)
# setDT(secid_map)

ftp_old[, ':='(StableBalance = NULL,
               DepProductMn = NULL,
               FTPBeta = NULL,
               XferRateBase_NS = NULL,
               XferRateBase_FLT = NULL,
               XferDrCrBase = NULL,
               AvgBook = NULL,
               IntResetCode = NULL,
               AccruedIncExp = NULL,
               EntityID = NULL,
               EntityNum = NULL, 
               FTPUploadStatus = NULL,
               DayWtdXferDrCr = NULL,
               DayWtdXferMargin = NULL,
               XferRateBase_FX = NULL,
               XferDrCrTLP = NULL,
               XferDrCrOther = NULL,
               AnnualXferDrCr = NULL)]
ftp_new[, ':='(StableBalance = NULL,
               DepProductMn = NULL,
               FTPBeta = NULL,
               XferRateBase_NS = NULL,
               XferRateBase_FLT = NULL,
               XferDrCrBase = NULL,
               AvgBook = NULL,
               IntResetCode = NULL,
               AccruedIncExp = NULL,
               EntityID = NULL,
               EntityNum = NULL, 
               FTPUploadStatus = NULL,
               DayWtdXferDrCr = NULL,
               DayWtdXferMargin = NULL,
               XferRateBase_FX = NULL,
               XferDrCrTLP = NULL,
               XferDrCrOther = NULL,
               AnnualXferDrCr = NULL)]
# ftp_new <- merge(ftp_new, secid_map, by = 'SecID', all.x = TRUE)

# ftp_old <- merge(ftp_old, secid_map, by = 'SecID', all.x = TRUE)


# ftp_old[!is.na(Prior_SecID), SecID := Prior_SecID]
# ftp_old[, Prior_SecID := NULL]

# ftp_new[!is.na(Prior_SecID), SecID := Prior_SecID]
# ftp_new[, Prior_SecID := NULL]

ftp_merge <- merge.data.table(ftp_new, ftp_old, by = 'SecID')
ftp_merge[,ftp_dif := XferRate.x - XferRate.y]

ftp_merge <- ftp_merge[order(-rank(abs(ftp_dif)))]


head(ftp_merge[!is.na(ftp_dif)][CurrFace.x > 100000,c('SecID', 'CurrFace.x', 'ftp_dif', 'FTPModel.x','XferRate.x', 'XferRate.y', 'XferRateTLP.x', 'XferRateTLP.y',
                                                      'BaseRateDate.x', 'BaseRateDate.y', 'BaseRateEndDate.x', 'BaseRateEndDate.y')],10)

head(ftp_merge[CurrFace.x > 100000,c('SecID', 'CurrFace.x', 'ftp_dif', 'FTPModel.x','XferRate.x', 
                                     'BaseRateDate.x', 'BaseRateDate.y', 'BaseRateEndDate.x', 'BaseRateEndDate.y')][
                                       str_detect(FTPModel.x, 'Invest')],
     10)

head(ftp_merge[CurrFace.x > 5000000,c('SecID', 'CurrFace.x', 'ftp_dif', 'FTPModel.x')][str_detect(FTPModel.x, 'Loan')],10)

# mar_mar <- copy(ftp_merge)

### Compare balances month over month
ftp_new[,c(sum(CurrBook)), by = FTPModel][order(FTPModel)]
ftp_old[,c(sum(CurrBook)), by = FTPModel][order(FTPModel)]

setnames(ftp_merge, c('XferRate.x', 'XferRate.y'), c('XferRate_New_Map', 'XferRate_Old_Map'))


## Balance-weighted average difference in FTP rate
ftp_merge[, c(format(weighted.mean(XferRate_New_Map, CurrBook.x) - weighted.mean(XferRate_Old_Map, CurrBook.y), digits = 2)), by = FTPModel.x]