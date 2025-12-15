# Installeerin paketid
install.packages(c("tidyverse", "car", "lmtest", "sandwich", "stargazer"))

# Laen paketid sisse
library(tidyverse)
library(car)
library(lmtest)
library(sandwich)
library(stargazer)

# Loen andmed sisse
ESS9 <- read.csv("ESS9e03_2.csv")

# Filtreerin andmestikust välja vaid Leedu kohta käivad andmed ja selekteerin vajaminevad muutujad
#Sõltuv muutuja (DV): happy — hetkeõnnetunne / afektiivne heaolu.  
#Põhimuutujad (IV): sclmeet — (fookus) sotsiaalsete kontaktide sagedus.  
#agea — vanus (kontroll).  
#gndr — sugu (kontroll).  
#eisced — haridus (kontroll).  
#health — subjektiivne tervis (piirab suhtlemist).  
#marsts — abielu/partnerlus (kodune toetus).  
#inprdsc — intiimsete usaldusisikute arv (võrgustiku kvaliteet). 

ESS9 %>%
  filter (cntry == "LT") %>%
  select (sclmeet, happy, agea, gndr, eisced, health, marsts, inprdsc)

# Loon andmestiku leedu_andmed ja kontrollin, kas käsklus töötas korrektselt
leedu_andmed <- ESS9 %>%
  filter (cntry == "LT") %>%
  select (sclmeet, happy, agea, gndr, eisced, health, marsts, inprdsc)
head(leedu_andmed)
view(leedu_andmed)

# Kuna andmestikus on numbriliselt kodeeritud puuduvad väärtused, siis tuvastan need, asendan need märgisega NA ja eemaldan vastavad read

# sclmeet
leedu_andmed$sclmeet[leedu_andmed$sclmeet == 77] <- NA
leedu_andmed$sclmeet[leedu_andmed$sclmeet == 88] <- NA
leedu_andmed$sclmeet[leedu_andmed$sclmeet == 99] <- NA

# happy
leedu_andmed$happy[leedu_andmed$happy == 77] <- NA
leedu_andmed$happy[leedu_andmed$happy == 88] <- NA
leedu_andmed$happy[leedu_andmed$happy == 99] <- NA

# eisced
leedu_andmed$eisced[leedu_andmed$eisced == 77] <- NA
leedu_andmed$eisced[leedu_andmed$eisced == 88] <- NA
leedu_andmed$eisced[leedu_andmed$eisced == 99] <- NA

# health
leedu_andmed$health[leedu_andmed$health == 7] <- NA
leedu_andmed$health[leedu_andmed$health == 8] <- NA
leedu_andmed$health[leedu_andmed$health == 9] <- NA

# marsts
leedu_andmed$marsts[leedu_andmed$marsts == 77] <- NA
leedu_andmed$marsts[leedu_andmed$marsts == 88] <- NA
leedu_andmed$marsts[leedu_andmed$marsts == 99] <- NA

# inprdsc
leedu_andmed$inprdsc[leedu_andmed$inprdsc == 77] <- NA
leedu_andmed$inprdsc[leedu_andmed$inprdsc == 88] <- NA
leedu_andmed$inprdsc[leedu_andmed$inprdsc == 99] <- NA

# Kontrollin, kas käsklused töötasid korrektselt
summary(leedu_andmed)
# Max väärtused on nüüd loogilised ja ei sisalda liiga suuri numbreid, mis viitaks puuduvale väärtusele
# muutuja "marsts" puhul on NA väärtusi liiga palju (862), kuna sisuliselt tähistab väärtus "66" inimesi, kes elavad partneriga

leedu_andmed$suhe <- NA

# Loon "Partneriga" grupi (koodid 1=Abielus, 66=Elab partneriga)
# Kasutame juhendi stiili: muutuja[tingimus] <- väärtus
leedu_andmed$suhe[leedu_andmed$marsts == 1] <- "Partneriga"
leedu_andmed$suhe[leedu_andmed$marsts == 66] <- "Partneriga"

# Loon "Üksik" grupi (koodid 3, 4, 5, 6 - lahus, lahutatud, lesk, vallaline)
leedu_andmed$suhe[leedu_andmed$marsts %in% c(3, 4, 5, 6)] <- "Üksik"

# Muudan uue tunnuse faktoriks
leedu_andmed$suhe <- factor(leedu_andmed$suhe,
                            levels = c("Üksik", "Partneriga"))

# Kontrollin
table(leedu_andmed$marsts, leedu_andmed$suhe, useNA = "ifany")

# Eemaldan 'marsts' andmestikust, sest 'suhe' asendab seda
leedu_andmed$marsts <- NULL 

# Eemaldan tühjad read ja lood uue andmestiku "leedu_puhas"
leedu_puhas <- na.omit(leedu_andmed)

# Kontroll
str(leedu_puhas)
summary (leedu_puhas)

# Muudan soo (gndr) ja hariduse (eisced) faktortunnusteks

# Sugu (gndr) muutmine faktortunnuseks 1 = Mees, 2 = Naine
leedu_puhas$gndr <- factor(leedu_puhas$gndr,
                           levels = c(1, 2),
                           labels = c("Mees", "Naine"),
                           ordered = FALSE)

# Haridus (eisced) muutmine faktortunnuseks
leedu_puhas$eisced <- factor(leedu_puhas$eisced,
                             levels = c(1, 2, 3, 4, 5, 6, 7),
                             labels = c("Vähem kui põhiharidus",      
                                        "Põhiharidus",                
                                        "Keskharidus (madalam tase)", 
                                        "Keskharidus (kõrgem tase)",
                                        "Kutseharidus/Keskeri",     
                                        "Bakalaureus",                
                                        "Magister/Doktor"),           
                             ordered = FALSE)

# Kontroll
str(leedu_puhas$gndr)
table(leedu_puhas$eisced)

# Teen kirjeldava statistika
# Laen vajalikud paketid ja keelan teadusliku numbriformaadi

install.packages("gtsummary", depencencies=TRUE)

library(gtsummary)
library(ggplot2)
library(dplyr)

options(scipen = 999)

andmed_kirj <- leedu_puhas %>%
  select(happy, sclmeet, agea, gndr, eisced, health, inprdsc, suhe)
# Teen tabeli, mis näitab pidevate muutujate keskmist koos standardhälbega ja kategooriliste tunnuste puhul vastusevariandi valinute arvu ja protsentuaalset jaotust.
kirj_stat <- tbl_summary(andmed_kirj,
                         statistic = list(all_continuous() ~ "{mean} ({sd})",
                                          all_categorical() ~ "{n} ({p}%)"),
                         digits = list(all_continuous() ~ 1, 
                                       all_categorical() ~ 0),
                         label = list(happy ~ "Õnnelikkus",
                                      agea ~ "Vanus",
                                      sclmeet ~ "Sotsiaalne aktiivsus",
                                      gndr ~ "Sugu",
                                      eisced ~ "Haridustase",
                                      suhe ~ "Suhtestaatus"),
                         missing = "no")
# Kontrollin tabelit
kirj_stat

# Histogramm: Õnnelikkuse jaotus, kus y näitab esinemise sagedust ja x õnnelikkuse hinnangut
h1 <- ggplot(data = leedu_puhas, aes(x = happy)) +
  geom_histogram(binwidth = 1, col = "black", fill = "navy") +
  labs(x = "Õnnelikkus (0-10)", y = "Sagedus", title = "Õnnelikkuse jaotus") +
  scale_x_continuous(breaks = 0:10) +
  theme_bw()

# Kontrollin joonist
h1

# Karp-vurrud diagramm: Õnnelikkus vs Suhtestaatus
box1 <- ggplot(data = leedu_puhas, mapping = aes(x = suhe, y = happy, color = suhe)) +
  geom_boxplot() +
  labs(x = "Suhtestaatus", y = "Õnnelikkus", title = "Õnnelikkus vastavalt suhtestaatusele") +
  theme_bw() +
  theme(legend.position = "none")

#Kontrollin joonist
box1

# Hajuvusdiagramm trendijoonega: Vanus vs Õnnelikkus
scat1 <- ggplot(data = leedu_puhas, aes(x = agea, y = happy)) +
  geom_point(position = "jitter", alpha = 0.3, color = "darkolivegreen") +
  geom_smooth(method = "lm", color = "red") +
  labs(x = "Vanus", y = "Õnnelikkus", title = "Vanuse ja õnnelikkuse seos") +
  theme_bw()

# Kontrollin joonist
scat1

# Joonis: Sotsiaalse suhtluse ja õnnelikkuse seos
scl_happy_plot <- ggplot(data = leedu_puhas, aes(x = sclmeet, y = happy)) +
  geom_jitter(width = 0.3, height = 0.3, alpha = 0.2, color = "blue") +
  geom_smooth(method = "lm", color = "red", se = TRUE) +
  labs(title = "Seos sotsiaalse atkiivsuse ja õnnelikkuse vahel",
       x = "Sotsiaalsed kohtumised (1 = Kunagi, 7 = Iga päev)",
       y = "Õnnelikkus (0-10)") +
  scale_x_continuous(breaks = 1:7) +
  theme_bw()

# Kontrollin joonist
scl_happy_plot

# Kasutan Pearsoni korrelatsioonikordajat
cor.test(leedu_puhas$sclmeet, leedu_puhas$happy)

# Püstitan esialgse regressioonmudeli (OLS)

mudel1 <- lm(
  happy ~ sclmeet + agea + gndr + eisced + health + inprdsc + suhe,
  data = leedu_puhas
)

summary(mudel1)

# Vormistame esialgse regressioonmudeli tulemuste tabeli

stargazer(
  mudel1,
  type = "text",        
  title = "Õnnelikkuse regressioonimudel Leedus",
  dep.var.labels = "Õnnelikkus (happy)",
  covariate.labels = c(
    "Sotsiaalsete kohtumiste sagedus",
    "Vanus",
    "Naine (ref: Mees)",
    "Haridus: põhiharidus",
    "Haridus: keskharidus (madalam)",
    "Haridus: keskharidus (kõrgem)",
    "Haridus: kutseharidus",
    "Haridus: bakalaureus",
    "Haridus: magister/doktor",
    "Subjektiivne tervis",
    "Intiimsete usaldusisikute arv",
    "Partneriga (ref: üksik)"
  ),
  omit.stat = c("f", "ser"),
  digits = 3,
  star.cutoffs = c(0.05, 0.01, 0.001),
  notes = c(
    "Standardvead sulgudes",
    "* p < 0.05, ** p < 0.01, *** p < 0.001",
    "Baaskategooriad: Mees, Üksik, Vähem kui põhiharidus"
  )
)

# Esialguse mudeli diagnostika

# Kontrollin heteroskedastiivsust
# H₀: Jääkide variatsioon on konstantne
# H₁ Jääkide variatsioon sõltub sõltumatute muutujate väärtustes

bptest(mudel1)

# Nullhüpotees lükatakse tagasi, 
# Heteroskedastiivsus olemas

# Kontrollin multikollineaarsust
vif(mudel1) # multikollineaarsust ei tuvastatud

# Kontrollin normaaljaotust

# Nullhüpotees (H₀): Andmed (jääkide jaotus) on normaaljaotusega.
#Alternatiivhüpotees (H₁): Andmed ei ole normaaljaotusega

jaakliikmed<-(residuals(mudel1))
shapiro.test(jaakliikmed)

# Kontrollin erindeid visuaalselt

qqnorm(residuals(mudel1))
qqline(residuals(mudel1))

# Jääkliikmed järgivad keskosas ligikaudu normaaljaotust, kuid sabades esineb kõrvalekaldeid.

# Standardiseeritud jäägid vs sobitatud väärtused
plot(mudel1, which = 1)
# Tõlgendus: Võib esineda mittelineaarsust(horisontaalne joon ei ole täiesti sirge)
# Hajuvus ei ole ühtlane, mis viitaba heteroskedastiivsusele.
# Tähistatud punktid võivad olla mõjukad vaatlused (342, 110, 910 jms)

# Mõjukad vaatlused (Cook'i kaugus)
plot(mudel1, which = 4) 
# Tõlgendus: leiduvad mõned mõjukad vaatlused (342, 510, 1561). Puuduvad väga tugeva mõjuga vaatlused, mis mudelit domineeriksid

# Leverage vs standardiseeritud jäägid
plot(mudel1, which = 5)

# Breusch–Pagani test näitas heteroskedastiivsuse esinemist regressioonmudelis (p < 0.001). 
# Seetõttu kasutame lõplikus mudelis kohandatud standardvigu (robust standard errors) 

robust_se <- vcovHC(mudel1, type = "HC1")
coeftest(mudel1, vcov = robust_se)


