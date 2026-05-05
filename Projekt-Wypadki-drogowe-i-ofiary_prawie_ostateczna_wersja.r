## WYPADKI DROGOWE I OFIARY ##
# Wiktoria Wojdyła # Julia Wandas #

#------------------------WCZYTANIE DANYCH
getwd()
setwd("D:/Julia/studia/semestr 2/programowanie w r/projekt końcowy")
library(readxl) # biblioteka do wczytania danych z pliku excel
dane <- read_xlsx("Tabela-z-danymi.xlsx")
#problem z funkcją na_if, która miała zamienić '-' na NA, 
#wykazywała wielokrotnie błąd o różnych typach wartości
dane <- replace(dane, dane == '-', NA)

#------------------------OBRÓBKA TABELI Z DANYMI

#Podzielenie na 6 mniejszych tabel: wypadki ogółem, ofiary śmiertelne i ranni 
# + podział na województwa
dane <- dane[-c(1:2),-1] #usunięcie [2 wiersza,1 kolumny]
wypadkiogolem <- dane[,c(1:24)] #wypadki ogółem
colnames(wypadkiogolem) <- c("Rejon",c(1999:2021))

ofiarysmiertelne<- dane[,c(1,25:47)] #ofiary śmiertelne
colnames(ofiarysmiertelne) <- c("Rejon",c(1999:2021))

ranni <- dane[,c(1,48:70)] #ranni
colnames(ranni) <- c("Rejon",c(1999:2021))

wojewodztwawypadki <- dane[c(2,33,57,82,97,122,145,188,201,227,245,266,303,318,340,376),c(1:24)]
colnames(wojewodztwawypadki) <- c("Województwo",c(1999:2021))

wojewodztwaofiary <- dane[c(2,33,57,82,97,122,145,188,201,227,245,266,303,318,340,376),c(1,25:47)]
colnames(wojewodztwaofiary) <- c("Województwo",c(1999:2021))

wojewodztwaranni <- dane[c(2,33,57,82,97,122,145,188,201,227,245,266,303,318,340,376),c(1,48:70)]
colnames(wojewodztwaranni) <- c("Województwo",c(1999:2021))

#------------------------OBRÓBKA DANYCH

#Województwa są już posortowane alfabetycznie

#Funkcja szukająca największą i najmniejszą liczbe wypadków dla lat 1999-2021 oraz wypisująca 
# województwo, rok i liczbę wypadów.

max_min_wypadkow_w_danym_roku <- function(ramka) {
#wyodrębnienie i pobranie z ramki kolumn z latami, nie uwzględniamy kolumny Województwa
  lata <- names(ramka)[-1]
  
#przechodzimy przez każdy rok od 1999 do 2021
  for (rok in lata) {
    
#pobranie kolumny z danymi dla danego roku
    kolumna <- ramka[[rok]]
    
#znalezienie województwa z największą liczbą wypadków
    wojewodztwo_max <- which.max(kolumna)
    wojewodztwo_min <- which.min(kolumna)
    wojewodztwo_max2 <- ramka$Województwo[wojewodztwo_max]
    wojewodztwo_min2 <- ramka$Województwo[wojewodztwo_min]
    
#pobranie liczby wypadków z kolumny z rokiem i danego województwa
    liczba_wypadkow_max <- kolumna[wojewodztwo_max]
    liczba_wypadkow_min <- kolumna[wojewodztwo_min]
    
    cat("W roku",rok,"w",wojewodztwo_max2,"było najwięcej wypadków:",liczba_wypadkow_max,
        ", najmniej było w",wojewodztwo_min2,":",liczba_wypadkow_min,"\n")
    
    cat("\n")
  }
}

max_min_wypadkow_w_danym_roku(wojewodztwawypadki)

#Funkcja wypisująca ile wynosiła średnia dzienna liczba poszkodowanych osób w wypadkach
#w danych województwie i w danym roku (województwo i rok podaje użytkownik)

ranni_w_wypadkach <- function(ramka, wojewodztwo, rok) {
  
  wybrane_wojewodztwo <- which(ramka$Województwo == wojewodztwo)
  
#Problem z typem danych- zamienienie na typ liczbowy as.numeric
#as.character zamiana na typ danych tekstowych
  liczba_rannych <- ramka[wybrane_wojewodztwo, as.character(rok)]
  liczba_rannych <- as.numeric(liczba_rannych)
  
#policzenie średniej dziennej liczby poszkodowanych + zaokrąglenie funkcją round
  sr_liczba_poszkodowanych <- liczba_rannych / 365
  sr_liczba_poszkodowanych <- round(sr_liczba_poszkodowanych)
  
  cat("W województwie", wojewodztwo, "w roku", rok, "było", liczba_rannych,
      "rannych. Średnio dziennie było około", sr_liczba_poszkodowanych,
      "poszkodowanych.\n")
}

ranni_w_wypadkach(wojewodztwaranni, "PODKARPACKIE", 2021)
ranni_w_wypadkach(wojewodztwaranni, "PODKARPACKIE", 2000)

ranni_w_wypadkach(wojewodztwaranni, "WIELKOPOLSKIE",2000)
ranni_w_wypadkach(wojewodztwaranni, "WIELKOPOLSKIE",2011)
ranni_w_wypadkach(wojewodztwaranni, "WIELKOPOLSKIE",2021)

#Zamian typu danych w ramkach wojewodztwaranni, wojewodztwawypadki, wojewodztwaofiary
str(wojewodztwaranni)

for (rok in 1999:2021){
  nazwa_kolumny <- as.character(rok)
  wojewodztwaranni[[nazwa_kolumny]] <- as.numeric(wojewodztwaranni[[nazwa_kolumny]])
}

str(wojewodztwaranni)

for (rok in 1999:2021){
  nazwa_kolumny <- as.character(rok)
  wojewodztwawypadki[[nazwa_kolumny]] <- as.numeric(wojewodztwawypadki[[nazwa_kolumny]])
}

str(wojewodztwawypadki)

for (rok in 1999:2021){
  nazwa_kolumny <- as.character(rok)
  wojewodztwaofiary[[nazwa_kolumny]] <- as.numeric(wojewodztwaofiary[[nazwa_kolumny]])
}

str(wojewodztwaofiary)

#Typ danych jest numeryczny -> OK

#------------------------WYKRESY
library(ggplot2)
library("viridis")

#Obrócenie nazwy województw w pionie las=2

barplot(wojewodztwawypadki$"2000",names.arg=wojewodztwawypadki$Województwo,col=viridis(16),
        main="Liczba wypadków w województwach w 2000 roku",ylab="Liczba wypadków",las=2,cex.axis=0.8,cex.names=0.42)

barplot(wojewodztwawypadki$"2021",names.arg=wojewodztwawypadki$Województwo,col=magma(16),
        main="Liczba wypadków w województwach w 2021 roku",ylab="Liczba wypadków",las=2,cex.axis=0.8,cex.names=0.42)

#Wykres kołowy dla danych z 2021

wartosci <- wojewodztwaranni$"2021"
wojewodztwa <- wojewodztwaranni$Województwo
pie(wartosci, wojewodztwa, main="Wykres kołowy liczby rannych dla województw", 
    col=viridis(16),cex=0.5)
#legend("topright", wojewodztwa, cex = 0.8,fill = magma(16))

library(plotly)

podkarpackiewypadki <- wojewodztwawypadki[9,]
podkarpackieranni <- wojewodztwaranni[9,]
podkarpackieofiary <- wojewodztwaofiary[9,]

#tabele dla powiatów województwa podkarpackiego
wypadkipodkarpacie <- dane[c(202:226),c(1,14:24)]
colnames(wypadkipodkarpacie) <- c("Powiat",c(2011:2021))

ofiarypodkarpacie <- dane[c(202:226),c(1,37:47)]
colnames(ofiarypodkarpacie) <- c("Powiat",c(2011:2021))

rannipodkarpacie <- dane[c(202:226),c(1,58:70)]

str(wypadkipodkarpacie)
for (rok in 2011:2021){
  nazwa_kolumny <- as.character(rok)
  wypadkipodkarpacie[[nazwa_kolumny]] <- as.numeric(wypadkipodkarpacie[[nazwa_kolumny]])
}
str(wypadkipodkarpacie)

str(ofiarypodkarpacie)
for (rok in 2011:2021){
  nazwa_kolumny <- as.character(rok)
  ofiarypodkarpacie[[nazwa_kolumny]] <- as.numeric(ofiarypodkarpacie[[nazwa_kolumny]])
}
str(ofiarypodkarpacie)

#tworzrnie iteraktywnych wykresów
library(ggplot2)
library(plotly)
library(viridis)
library(hrbrthemes)

hist(wypadkipodkarpacie$"2021", breaks=70, ylab="Powiat", xlab="Liczba wypadków",las=2,cex.names=0.42, col=terrain.colors(25))

#dwa wykresy porównujące liczbę ofiar w województwie podkarpackim na przestrzeni 10 lat
par(mfrow=c(1,2))
barplot(ofiarypodkarpacie$"2011", horiz = TRUE, las = 2,
        xlab="Liczba ofiar",names.arg=ofiarypodkarpacie$Powiat,las=2,cex.names=0.42,col=topo.colors(25),type="l",
        main="w 2011 roku")
barplot(ofiarypodkarpacie$"2021", horiz = TRUE, las = 2,
        xlab="Liczba ofiar",names.arg=ofiarypodkarpacie$Powiat,las=2,cex.names=0.42,col=topo.colors(25),type="l",
        main="w 2021 roku")

#Funkcja obliczająca w któych powiatach liczba ofiar jest większa od średniej
oblicz_powiat_ofiary <- function(ramka) {
  lata <- names(ramka)[-1]
  for (rok in lata) {
    kolumna <- ramka[[rok]]
    srednia <- mean(ramka[[kolumna]])
    powiat <- ramka$Powiat[srednia]
    dane_wieksze_od_sredniej <- powiat > srednia
    cat("W roku: ",rok,", średnia liczba ofiar wynosi: ", srednia, ", liczba ofiar powyżej średniej była w powiatach: ", powiat,"\n")
  }
}

oblicz_powiat_ofiary(ofiarypodkarpacie)
