dta <- readRDS(file = "/Users/nelasrbecka/Desktop/prec_data.rds")
dta_t <- as.data.table(x = dta)
library(data.table)

class(x = dta)
class(dta_t)

head(x = dta)
head(x = dta_t)
#to show first rows of the frame and table
object.size(x = dta_t)
object.size(x = dta)
#shows size of objects in memry
names(x = dta)
names(x = dta_t)
#shows names colums obs they are the same
nrow(x = dta_t)
#i put only the table in the script since both values would be the same
ncol(x = dta_t)
#shows seven colums

#looking at the data table it seems obvious that the identifier variables is the STATION
# we can also assume that the the catagorical identifier would be the STATION and ELEMENT
#the colums that will need a checkup/clean up are the FLAG and X



nz <- dta_t[VALUE > 0, .(STATION, ELEMENT, DT, VALUE, QUALITY)]
#nz is an object with with all colums but flag and x all rows are dictated by the nonzero

nz[, .(
  mean = mean(VALUE),
  sd   = sd(VALUE),
  iqr  = IQR(VALUE),
  min  = min(VALUE),
  max  = max(VALUE)), 
  by = STATION]

nz[, .(
  mean = mean(x = VALUE),
  sd   = sd(x = VALUE),
  iqr  = IQR(x = VALUE),
  min  = min(x = VALUE),
  max  = max(x = VALUE)
), by = .(STATION, year = format(DT, "%Y"))]

#almost identical to what we did during class 




#duplicate analysis next

sum(duplicated(dta_t))  #there are 2846 exact duplicates
dta_t[duplicated(dta_t)][23:27] #four examples

#logical duplicate are rows that share only the same station and dt

dta_t[, .N, by = .(STATION, DT)][N > 1]
sum(dta_t[, .N, by = .(STATION, DT)]$N > 1)
dta_t[dta_t[, .I[.N > 1], by = .(STATION, DT)]$V1][1:3]

#logical duplicates could represent repeated messurements and should be investigated before removing them



dta_clean <- copy(dta_t)
dta_clean <- unique(dta_clean) #rids us of exact duplicates
dta_clean[, FLAG := ifelse(is.na(FLAG), "missing", FLAG)] #replaceses NA in flag with 'missing'
dta_clean[, QUALITY := ifelse(is.na(QUALITY), -1, QUALITY)] # adressing quality?
dta_clean[, X := NULL] #X gets the x
dta_clean[, suspicious := VALUE < 0] # colum shows no sus values

setnames(
  x = dta_clean,
  old = "FLAG",
  new = "flag",
  skip_absent = TRUE
)
dta_clean[, year := year(x = DT)] 

#changin from FLAG to flag
#also new colum to show the given year :)


st_sum <- dta_clean[, .(
  n_rows = .N,
  mean_value = mean(VALUE),
  sd_value = sd(VALUE),
  min_value = min(VALUE),
  max_value = max(VALUE),
  n_nonzero = sum(VALUE > 0),
  n_suspicious = sum(VALUE < 0 | flag != "missing")
), by = STATION]

st_sum[order(-n_suspicious, n_nonzero)][1:3] 
st_sum[order(-n_nonzero)][1:3]
st_sum[order(-n_rows)][1:3]
st_sum[order(-n_suspicious)][1:3]

#the above all show the top three stations of the assinged querys
#problematic is a bit hard to difine so i just interpreted as nonzero and sus

el_sum <- dta_clean[, .(
  n_rows = .N,
  n_stations = uniqueN(STATION),
  mean_value = mean(VALUE),
  sd_value = sd(VALUE),
  prop_missing = mean(is.na(VALUE)),
  n_flagged = sum(flag != "missing"),
  n_questionable = sum(QUALITY != 0)
), by = ELEMENT]
#the summary seems bit redundant to me as there is only one element recorded, never the less

el_sum[order(n_flagged, n_questionable)][1] #most reliable is SRA1H
el_sum[order(-n_flagged, -n_questionable)][1] #least reliable is also sadly SRA1H
el_sum[, .(ELEMENT, mean_value, sd_value)] # no way to compare
el_sum[order(n_flagged, n_questionable, -n_rows)][1] #this data trusts SRA1H with all it has
#i could have made a mistake somewhere along the way that erased all ELEMENTs but SRA1H but i did not find any




dt <- data.table(
  VALUE = 0,
  DT = seq(
    from = min(nz$DT),
    to = max(nz$DT),
    by = "hour"
  )
)
#the helper table allows us to view a complate sequance of hourly timestamps with value by zero so that all points are included 

merged <- merge(dt, nz[, .(DT, VALUE)], by = "DT", all.x = TRUE)
merged[, VALUE := fifelse(is.na(VALUE.y), 0, VALUE.y)]
merged[, VALUE.y := NULL]
#the merge allows us to veiw all time points from the helper table and match them with available observations from nz data
#this way we can have complate time series, filling in missing timestamps with zero, this could be usefull for consistancy

st_long <- melt(
  data = st_sum[, .(
    STATION,
    mean_value,
    sd_value,
    min_value,
    max_value
  )],
  id.vars = c("STATION")
)
setnames(
  x = st_long,
  old = "variable",
  new = "statistics",
  skip_absent = TRUE
)
#melt and cleanup to keep the table uncluttered




#main problems in the data were mostly with missing values, duplicates and some sus values such as negative Value entries
#X had to be removed and FLAG and QUALITY had unclear values
#i removed the exact duplicates, handling missing values in flag and quality, i also created the year coloum for easier navigation
#most uncertain was how to interpret the flag and quality variables and whether all sus values should be removed or only noted
#the most sus station was 0-20000-0-11747 acording to the analysis as it had almost four thousand more sus data then its runner up
#however more suspicious to me was that only one element was present still not sure what could have been done to change that but alas
#the most useful data.table operations were grouped summaries using 'by =', efficent column updates using :=
#counting with .N and reshaping data with melt() all these were covered in the classes

#dta = the original data
#dta_t = is the data table created from dta
#nz = is all non zero data from dta_t
#dta_clean = is data from dta_t but cleaned up the way the tasl requested
#st_sum = is data from dta_clean showing various statistics of all stations
#el_sum = is still data from dta_clean but not much statistics can be gathered from a single variable this one haunts me
#dt = is a helper table created to represent a complate sequance of timestamps to be merged with the nz data
#merged = is the dt merged with nz
#st_long = is a melt that reshaped the statioon summaty from wide form to long form as requested



