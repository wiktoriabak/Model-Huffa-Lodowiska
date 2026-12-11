library(sf)
library(osrm)
library(dplyr)
library(readxl)
library(ggrepel)

sf_use_s2(FALSE)

# Dane dzielnice

dzielnice <- st_read("https://raw.githubusercontent.com/andilabs/krakow-dzielnice-geojson/master/krakow-dzielnice.geojson")

dzielnice <- dzielnice %>%
  mutate(
    Dzielnica = gsub("Dzielnica [IVXLCDM]+ ", "", name),
    Dzielnica = recode(Dzielnica,
                       "Biezanow-Prokocim" = "Bieżanów-Prokocim",
                       "Wzgórza Krzeszławickie" = "Wzgórza Krzesławickie"
    )
  )

srodki <- st_point_on_surface(dzielnice)

wyniki <- data.frame(
  Dzielnica = dzielnice$Dzielnica,
  Lon = st_coordinates(srodki)[,1],
  Lat = st_coordinates(srodki)[,2]
)


# Dane ludność

ludnosc <- read_excel("C:/Users/wiki2/OneDrive/Pulpit/Ludnosc.xlsx")
#ludnosc <- read_excel("C:/Users/Kinga/Desktop/Ludnosc.xlsx")

wyniki <- wyniki %>%
  left_join(ludnosc, by = "Dzielnica")


# Dane lodowiska

lodowiska <- read_excel("C:/Users/wiki2/OneDrive/Pulpit/lodowiska.xlsx")
#lodowiska <- read_excel("C:/Users/Kinga/Desktop/lodowiska.xlsx")

lodowiska_sf <- lodowiska %>%
  st_as_sf(coords = c("Lon", "Lat"), crs = 4326) %>%
  st_transform(st_crs(dzielnice))

# Wykres

ggplot() +
  geom_sf(data = dzielnice, fill = "white", color = "black") +
  geom_sf(data = srodki, shape = 16, color = "red", size = 3) +
  geom_text_repel(
    data = as.data.frame(st_coordinates(srodki)) %>%
      mutate(nazwa = wyniki$Dzielnica),
    aes(X, Y, label = nazwa),
    size = 3,
    max.overlaps = 20
  ) +
  geom_sf(data = lodowiska_sf, shape = 17, color = "blue", size = 3) +
  theme_minimal(base_size = 12) +
  ggtitle("Lodowiska w Krakowie") +
  theme(plot.title = element_text(hjust = 0.5))


# Normalizacja

lodowiska <- lodowiska %>%
  mutate(
    Ocena_Google = (Ocena_Google - min(Ocena_Google)) / (max(Ocena_Google) - min(Ocena_Google)),
    Powierzchnia_Tafli = (Powierzchnia_Tafli - min(Powierzchnia_Tafli)) / (max(Powierzchnia_Tafli) - min(Powierzchnia_Tafli)),
    Cena_Za_90_Min = (max(Cena_Za_90_Min) - Cena_Za_90_Min) / (max(Cena_Za_90_Min) - min(Cena_Za_90_Min))
  )

# Atrakcyjność

lodowiska$Sj <- (
    0.2 * lodowiska$Ocena_Google +
    0.25 * lodowiska$Cena_Za_90_Min +
    0.3 * lodowiska$Powierzchnia_Tafli +
    0.15 * lodowiska$Czy_Caloroczne +
    0.10 * lodowiska$Czy_Kryte
)

# Macierz czasów

dzielnice_mapa <- st_as_sf(wyniki, coords = c("Lon","Lat"), crs = 4326)
lodowiska_mapa <- st_as_sf(lodowiska, coords = c("Lon","Lat"), crs = 4326)

options(osrm.server = "https://router.project-osrm.org/")
options(osrm.profile = "car")

res <- osrmTable(src = dzielnice_mapa, dst = lodowiska_mapa)

macierz_czasow <- res$durations %>%
  `rownames<-`(wyniki$Dzielnica) %>%
  `colnames<-`(lodowiska$Nazwa)

# Analiza dostępności

wyniki <- wyniki %>%
  mutate(min_czas = apply(macierz_czasow, 1, min))

najdalej  <- wyniki  %>%
  arrange(desc(min_czas)) %>%
  head(5)

print(najdalej)

najblizej <- wyniki %>%
  arrange(min_czas) %>%
  head(5)

print(najblizej)


# Propozycje nowych lodowisk

# Park Zdrojowy w Swoszowicach - 49.99301475907989, 19.933481186290166
# Park Dębnicki - 50.049777553391685, 19.91702538488578
# Park im. Anny i Erazma Jerzmanowskich w Prokocimiu 50.018210440962626, 19.995105997856143

# Rozważamy w tych lokalizacjach odkryte vs kryte

nowe_lodowiska <- data.frame(
  Nazwa = c("Bieżanów-Prokocim-odkryte", "Dębniki-odkryte", "Swoszowice-odkryte", "Bieżanów-Prokocim-kryte", "Dębniki-kryte", "Swoszowice-kryte"),
  Lat = c(50.018210440962626, 50.049777553391685, 49.99301475907989, 50.018210440962626, 50.049777553391685, 49.99301475907989),
  Lon = c(19.995105997856143, 19.91702538488578, 19.933481186290166, 19.995105997856143, 19.91702538488578, 19.933481186290166),
  Czy_Caloroczne = c(0, 0, 0, 0, 0, 0),
  Czy_Kryte = c(0, 0, 0, 1, 1, 1)
)

nowe_lodowiska$Ocena_Google <- mean(lodowiska$Ocena_Google)
nowe_lodowiska$Powierzchnia_Tafli <- mean(lodowiska$Powierzchnia_Tafli)
nowe_lodowiska$Cena_Za_90_Min <- mean(lodowiska$Cena_Za_90_Min)


# Atrakcyjność

nowe_lodowiska$Sj <- (
  0.2 * nowe_lodowiska$Ocena_Google +
    0.25 * nowe_lodowiska$Cena_Za_90_Min +
    0.3 * nowe_lodowiska$Powierzchnia_Tafli +
    0.15 * nowe_lodowiska$Czy_Caloroczne +
    0.10 * nowe_lodowiska$Czy_Kryte
)

# Wykres nowy

nowe_lodowiska_sf <- nowe_lodowiska %>%
  st_as_sf(coords = c("Lon", "Lat"), crs = 4326) %>%
  st_transform(st_crs(dzielnice))

ggplot() +
  geom_sf(data = dzielnice, fill = "white", color = "black") +
  geom_sf(data = srodki, shape = 16, color = "red", size = 3) +
  geom_text_repel(
    data = srodki,
    aes(label = Dzielnica, geometry = geometry),
    stat = "sf_coordinates",
    size = 3,
    max.overlaps = 20
  ) +
  
  geom_sf(data = lodowiska_sf, shape = 17, color = "blue", size = 3) +
  geom_sf(data = nowe_lodowiska_sf, shape = 15, color = "green", size = 4) +
  
  theme_minimal(base_size = 12) +
  ggtitle("Lodowiska w Krakowie – obecne i proponowane lokalizacje") +
  theme(plot.title = element_text(hjust = 0.5))


# Model Huffa

lambda <- 2

udzialy_scenariusze <- list()

klienci_scenariusze <- data.frame(
  Scenariusz = character(),
  Klienci = numeric()
)

for(i in 1:nrow(nowe_lodowiska)){
  
  nowe <- nowe_lodowiska[i, ]
  nowe_mapa <- st_as_sf(nowe, coords = c("Lon","Lat"), crs = 4326)
  
res_new <- osrmTable(
  src = dzielnice_mapa,
  dst = bind_rows(lodowiska_mapa, nowe_mapa)
)
  
  czasy <- res_new$durations
  S <- c(lodowiska$Sj, nowe$Sj)
  
  liczniki <- matrix(0, nrow = nrow(czasy), ncol = ncol(czasy))
  
  for (r in 1:nrow(czasy)) {
    for (c in 1:ncol(czasy)) {
      liczniki[r,c] <- S[c] / (czasy[r,c]^lambda)
    }
  }
  
  udzialy <- liczniki / rowSums(liczniki)
  udzialy_proc <- round(udzialy * 100, 1)
  
  colnames(udzialy_proc) <- c(lodowiska$Nazwa, nowe$Nazwa)
  
  tabela_scenariusza <- as.data.frame(udzialy_proc)
  tabela_scenariusza <- cbind(Dzielnica = wyniki$Dzielnica, tabela_scenariusza)
  
  udzialy_scenariusze[[nowe$Nazwa]] <- tabela_scenariusza
  
  klienci_nowego <- udzialy[, ncol(udzialy)] * (wyniki$Ludnosc)
  
  klienci_scenariusze <- bind_rows(
    klienci_scenariusze,
    data.frame(
      Scenariusz = as.character(nowe$Nazwa),
      Klienci = round(sum(klienci_nowego, na.rm = TRUE))
    )
  )
}

# View(udzialy_scenariusze[["Swoszowice-kryte"]])
# View(udzialy_scenariusze[["Bieżanów-Prokocim-odkryte"]])
# View(udzialy_scenariusze[["Dębniki-odkryte"]])
# View(udzialy_scenariusze[["Swoszowice-odkryte"]])
# View(udzialy_scenariusze[["Bieżanów-Prokocim-kryte"]])
# View(udzialy_scenariusze[["Dębniki-kryte"]])
# View(udzialy_scenariusze[["Swoszowice-kryte"]])

klienci_scenariusze
