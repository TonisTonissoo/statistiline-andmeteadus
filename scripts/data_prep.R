
#Elektri tarbimine Elering andmestikust
elekter2023 = read.csv2(file = "data/raw/electricity_2023.csv", fileEncoding = "latin1")
elekter2024 = read.csv2(file = "data/raw/electricity_2024.csv", fileEncoding = "latin1")
elekter2025 = read.csv2(file = "data/raw/electricity_2025.csv", fileEncoding = "latin1")

head(elekter2025)
str(elekter2025)
dim(elekter2025)

ajaVahed = diff(elekter2025$Ajatempel..UTC.)
ajaVahed
table(ajaVahed)

colSums(is.na(elekter2023))
colSums(is.na(elekter2024))
colSums(is.na(elekter2025))

head(elekter2025[is.na(elekter2025$Tarbimine), ], 20)

elekter2025$tund = floor(elekter2025$Ajatempel..UTC. / 3600) * 3600
tail(elekter2025, 12)
dim(elekter2025)

elekter2025_tunnid = aggregate(
  x = elekter2025$Tarbimine,
  by = list(tund = elekter2025$tund),
  FUN = mean,
  na.rm = TRUE
)
head(elekter2025_tunnid)
tail(elekter2025_tunnid)
dim(elekter2025_tunnid)
colSums(is.na(elekter2025_tunnid))
elekter2025_tunnid


mootmisteArv = aggregate(
  x = !is.na(elekter2025$Tarbimine),
  by = list(tund = elekter2025$tund),
  FUN = sum
)
table(mootmisteArv$x)
names(elekter2025_tunnid)
names(elekter2025_tunnid) = c("tund", "Tarbimine")
elekter2023_tunnid = elekter2023[, c("Ajatempel..UTC.", "Tarbimine")]

elekter2024_tunnid = elekter2024[, c("Ajatempel..UTC.", "Tarbimine")]

names(elekter2023_tunnid) = c("tund", "Tarbimine")
names(elekter2024_tunnid) = c("tund", "Tarbimine")
names(elekter2023_tunnid)
names(elekter2024_tunnid)
names(elekter2025_tunnid)


elekter = rbind(elekter2023_tunnid, elekter2024_tunnid, elekter2025_tunnid)
head(elekter)
tail(elekter)
dim(elekter)
names(elekter)

elekter$kuupaev = as.Date(as.POSIXct(
  elekter$tund,
  origin = "1970-01-01",
  tz = "UTC"
))

elekter_paevad = aggregate(
  x = elekter$Tarbimine,
  by = list(kuupaev = elekter$kuupaev),
  FUN = mean,
  na.rm = TRUE
)
head(elekter_paevad)
tail(elekter_paevad)
dim(elekter_paevad)

paevaMootmisteArv = aggregate(
  x = !is.na(elekter$Tarbimine),
  by = list(kuupaev = elekter$kuupaev),
  FUN = sum
)
table(paevaMootmisteArv$x)
elekter_paevad = elekter_paevad[
  elekter_paevad$kuupaev >= as.Date("2023-01-01"), 
]
head(elekter_paevad)
dim(elekter_paevad)

names(elekter_paevad) = c("kuupaev", "Tarbimine")

#Ilma andmed Eesti Keskkonnaagentuurist (ainult temperatuur)
ilm = read.csv2(file = "data/raw/weather_2023_2025.csv", fileEncoding = "UTF-8-BOM")
head(ilm)
str(ilm)
dim(ilm)
names(ilm)

names(ilm) = c("jaam", "aasta", "kuu", "paev", "vaartus", "element", "yhik")
unique(ilm$element)
unique(ilm$jaam)
length(unique(ilm$jaam))
colSums(is.na(ilm))

ilm$kuupaev = as.Date(
  paste(ilm$aasta, ilm$kuu, ilm$paev, sep = "-"),
  format = "%Y-%m-%d"
)
head(ilm)


ilm_paevad = aggregate(
  x = ilm$vaartus,
  by = list(kuupaev = ilm$kuupaev),
  FUN = mean,
  na.rm = TRUE
)
head(ilm_paevad)
tail(ilm_paevad)
dim(ilm_paevad)
colSums(is.na(ilm_paevad))
names(ilm_paevad) = c("kuupaev", "temp")

#Andmestike yhendamine ja faili koostamine
andmed = merge(
  x = elekter_paevad,
  y = ilm_paevad,
  by = "kuupaev"
)
head(andmed)
dim(andmed)
colSums(is.na(andmed))


write.csv2(
  andmed,
  file = "data/processed/analysis_data.csv",
  row.names = FALSE
)

#Ilma andmed Eesti Keskkonnaagentuurist (rohkem tunnuseid)
ilm_suur = read.csv2(file = "data/raw/big_weather_2023_2025.csv", fileEncoding = "UTF-8-BOM")
head(ilm_suur)
str(ilm_suur)
dim(ilm_suur)
names(ilm_suur)
names(ilm_suur) = c("jaam", "aasta", "kuu", "paev", "vaartus", "element", "yhik")


unique(ilm_suur$element)
unique(ilm_suur$jaam)
length(unique(ilm_suur$jaam))
colSums(is.na(ilm_suur))


ilm_suur$kuupaev = as.Date(
  paste(ilm_suur$aasta, ilm_suur$kuu, ilm_suur$paev, sep = "-"),
  format = "%Y-%m-%d"
)
head(ilm_suur)
temp = ilm_suur[ilm_suur$element == "Air temperature (daily avg)", ]
tuul = ilm_suur[ilm_suur$element == "Wind speed (daily avg)", ]
sademed = ilm_suur[ilm_suur$element == "Precipitation (daily sum)", ]
niiskus = ilm_suur[ilm_suur$element == "Relative humidity (daily avg)", ]
paikesepaiste = ilm_suur[ilm_suur$element == "Sunshine duration (daily sum)", ]

dim(temp)
dim(tuul)
dim(sademed)
dim(niiskus)
dim(paikesepaiste)

sum(is.na(temp$vaartus))
sum(is.na(tuul$vaartus))
sum(is.na(sademed$vaartus))
sum(is.na(niiskus$vaartus))
sum(is.na(paikesepaiste$vaartus))

temp_eesti = aggregate(
  x = temp$vaartus,
  by = list(kuupaev = temp$kuupaev),
  FUN = mean,
  na.rm = TRUE
)
tuul_eesti = aggregate(
  x = tuul$vaartus,
  by = list(kuupaev = tuul$kuupaev),
  FUN = mean,
  na.rm = TRUE
)
sademed_eesti = aggregate(
  x = sademed$vaartus,
  by = list(kuupaev = sademed$kuupaev),
  FUN = mean,
  na.rm = TRUE
)
niiskus_eesti = aggregate(
  x = niiskus$vaartus,
  by = list(kuupaev = niiskus$kuupaev),
  FUN = mean,
  na.rm = TRUE
)
paikesepaiste_eesti = aggregate(
  x = paikesepaiste$vaartus,
  by = list(kuupaev = paikesepaiste$kuupaev),
  FUN = mean,
  na.rm = TRUE
)
dim(temp_eesti)
dim(tuul_eesti)
dim(sademed_eesti)
dim(niiskus_eesti)
dim(paikesepaiste_eesti)

colSums(is.na(temp_eesti))
colSums(is.na(tuul_eesti))
colSums(is.na(sademed_eesti))
colSums(is.na(niiskus_eesti))
colSums(is.na(paikesepaiste_eesti))

names(temp_eesti) = c("kuupaev", "temp")
names(tuul_eesti) = c("kuupaev", "tuul")
names(sademed_eesti) = c("kuupaev", "sademed")
names(niiskus_eesti) = c("kuupaev", "niiskus")
names(paikesepaiste_eesti) = c("kuupaev", "paikesepaiste")

head(temp_eesti)
head(tuul_eesti)
head(sademed_eesti)
head(niiskus_eesti)
head(paikesepaiste_eesti)

andmed_suur = merge(
  x = temp_eesti,
  y = tuul_eesti,
  by = "kuupaev"
)
andmed_suur = merge(
  x = andmed_suur,
  y = sademed_eesti,
  by = "kuupaev"
)
andmed_suur = merge(
  x = andmed_suur,
  y = niiskus_eesti,
  by = "kuupaev"
)
andmed_suur = merge(
  x = andmed_suur,
  y = paikesepaiste_eesti,
  by = "kuupaev"
)
head(andmed_suur)
dim(andmed_suur)
colSums(is.na(andmed_suur))


#Elektri andmetega yhendamine
andmestik = merge(
  x = elekter_paevad,
  y = andmed_suur,
  by = "kuupaev"
)
head(andmestik)
dim(andmestik)
colSums(is.na(andmestik))


write.csv2(
  andmestik,
  file = "data/processed/data_big.csv",
  row.names = FALSE
)

#Test andmed
elekter2026 = read.csv2(file = "data/raw/electicity_2026.csv", fileEncoding = "latin1")
ilm2026= read.csv2(file = "data/raw/weather_2026.csv", fileEncoding = "UTF-8-BOM")

#Elektri andmed
head(elekter2026)
str(elekter2026)
dim(elekter2026)

table(diff(elekter2026$Ajatempel..UTC.))

colSums(is.na(elekter2026))


elekter2026$tund = floor(elekter2026$Ajatempel..UTC. / 3600) * 3600
tail(elekter2026, 12)
dim(elekter2026)

elekter2026_tunnid = aggregate(
  x = elekter2026$Tarbimine,
  by = list(tund = elekter2026$tund),
  FUN = mean,
  na.rm = TRUE
)
head(elekter2026_tunnid)
tail(elekter2026_tunnid)
dim(elekter2026_tunnid)
colSums(is.na(elekter2026_tunnid))
elekter2026_tunnid


mootmisteArv = aggregate(
  x = !is.na(elekter2026$Tarbimine),
  by = list(tund = elekter2026$tund),
  FUN = sum
)
table(mootmisteArv$x)
names(elekter2026_tunnid)
names(elekter2026_tunnid) = c("tund", "Tarbimine")

names(elekter2026_tunnid)

elekter2026_tunnid$kuupaev = as.Date(as.POSIXct(
  elekter2026_tunnid$tund,
  origin = "1970-01-01",
  tz = "UTC"
))

elekter2026_paevad = aggregate(
  x = elekter2026_tunnid$Tarbimine,
  by = list(kuupaev = elekter2026_tunnid$kuupaev),
  FUN = mean,
  na.rm = TRUE
)

head(elekter2026_paevad)
tail(elekter2026_paevad)
dim(elekter2026_paevad)
colSums(is.na(elekter2026_paevad))

paevaMootmisteArv2026 = aggregate(
  x = !is.na(elekter2026_tunnid$Tarbimine),
  by = list(kuupaev = elekter2026_tunnid$kuupaev),
  FUN = sum
)

table(paevaMootmisteArv2026$x)

elekter2026_paevad = elekter2026_paevad[
  elekter2026_paevad$kuupaev >= as.Date("2026-01-01") &
    elekter2026_paevad$kuupaev <= as.Date("2026-11-30"),
]

names(elekter2026_paevad) = c("kuupaev", "Tarbimine")

head(elekter2026_paevad)
tail(elekter2026_paevad)
dim(elekter2026_paevad)


paevaMootmisteArv2026[paevaMootmisteArv2026$x < 23, ]


ilm2026 = read.csv2(file = "data/raw/weather_2026.csv", fileEncoding = "UTF-8-BOM")

head(ilm2026)
str(ilm2026)
dim(ilm2026)
names(ilm2026)

names(ilm2026) = c("jaam", "aasta", "kuu", "paev", 
                   "vaartus", "element", "yhik")

unique(ilm2026$element)
unique(ilm2026$jaam)
length(unique(ilm2026$jaam))
colSums(is.na(ilm2026))

ilm2026$kuupaev = as.Date(
  paste(ilm2026$aasta, ilm2026$kuu, ilm2026$paev, sep = "-"),
  format = "%Y-%m-%d"
)

# Korduvate mõõtmiste kontroll
sum(duplicated(ilm2026))
sum(duplicated(ilm2026[, c("jaam", "kuupaev", "element")]))

# Identsete kordusridade eemaldamine
ilm2026 = unique(ilm2026)

dim(ilm2026)
sum(duplicated(ilm2026))
sum(duplicated(ilm2026[, c("jaam", "kuupaev", "element")]))

# Erinevate väärtustega korduvate mõõtmiste keskmistamine
ilm2026 = aggregate(
  x = ilm2026$vaartus,
  by = list(
    jaam = ilm2026$jaam,
    kuupaev = ilm2026$kuupaev,
    element = ilm2026$element,
    yhik = ilm2026$yhik
  ),
  FUN = mean,
  na.rm = TRUE
)

names(ilm2026)[5] = "vaartus"

dim(ilm2026)
head(ilm2026)
sum(duplicated(ilm2026[, c("jaam", "kuupaev", "element")]))
colSums(is.na(ilm2026))

temp2026 = ilm2026[ilm2026$element == "Air temperature (daily avg)", ]
tuul2026 = ilm2026[ilm2026$element == "Wind speed (daily avg)", ]
sademed2026 = ilm2026[ilm2026$element == "Precipitation (daily sum)", ]
niiskus2026 = ilm2026[ilm2026$element == "Relative humidity (daily avg)", ]
paikesepaiste2026 = ilm2026[ilm2026$element == "Sunshine duration (daily sum)", ]

temp_eesti2026 = aggregate(
  x = temp2026$vaartus,
  by = list(kuupaev = temp2026$kuupaev),
  FUN = mean,
  na.rm = TRUE
)
tuul_eesti2026 = aggregate(
  x = tuul2026$vaartus,
  by = list(kuupaev = tuul2026$kuupaev),
  FUN = mean,
  na.rm = TRUE
)
sademed_eesti2026 = aggregate(
  x = sademed2026$vaartus,
  by = list(kuupaev = sademed2026$kuupaev),
  FUN = mean,
  na.rm = TRUE
)
niiskus_eesti2026 = aggregate(
  x = niiskus2026$vaartus,
  by = list(kuupaev = niiskus2026$kuupaev),
  FUN = mean,
  na.rm = TRUE
)
paikesepaiste_eesti2026 = aggregate(
  x = paikesepaiste2026$vaartus,
  by = list(kuupaev = paikesepaiste2026$kuupaev),
  FUN = mean,
  na.rm = TRUE
)
dim(temp_eesti2026)
dim(tuul_eesti2026)
dim(sademed_eesti2026)
dim(niiskus_eesti2026)
dim(paikesepaiste_eesti2026)

colSums(is.na(temp_eesti2026))
colSums(is.na(tuul_eesti2026))
colSums(is.na(sademed_eesti2026))
colSums(is.na(niiskus_eesti2026))
colSums(is.na(paikesepaiste_eesti2026))

names(temp_eesti2026) = c("kuupaev", "temp")
names(tuul_eesti2026) = c("kuupaev", "tuul")
names(sademed_eesti2026) = c("kuupaev", "sademed")
names(niiskus_eesti2026) = c("kuupaev", "niiskus")
names(paikesepaiste_eesti2026) = c("kuupaev", "paikesepaiste")

head(temp_eesti2026)
head(tuul_eesti2026)
head(sademed_eesti2026)
head(niiskus_eesti2026)
head(paikesepaiste_eesti2026)

andmed_suur2026 = merge(
  x = temp_eesti2026,
  y = tuul_eesti2026,
  by = "kuupaev"
)
andmed_suur2026 = merge(
  x = andmed_suur2026,
  y = sademed_eesti2026,
  by = "kuupaev"
)
andmed_suur2026 = merge(
  x = andmed_suur2026,
  y = niiskus_eesti2026,
  by = "kuupaev"
)
andmed_suur2026 = merge(
  x = andmed_suur2026,
  y = paikesepaiste_eesti2026,
  by = "kuupaev"
)
head(andmed_suur2026)
dim(andmed_suur2026)
colSums(is.na(andmed_suur2026))



#Andmestike yhendamine ja faili koostamine
test_andmed = merge(
  x = elekter2026_paevad,
  y = andmed_suur2026,
  by = "kuupaev"
)

head(test_andmed)
tail(test_andmed)
dim(test_andmed)
colSums(is.na(test_andmed))
table(diff(test_andmed$kuupaev))


write.csv2(
  test_andmed,
  file = "data/processed/test_data_2026.csv",
  row.names = FALSE
)

