# Model Huffa – lokalizacja nowego lodowiska w Krakowie

**Autorki:** Wiktoria Bąk, Kinga Maciasz
**Narzędzia:** R (`sf`, `osrm`, `dplyr`, `readxl`, `ggrepel`)

## Opis

Celem projektu było wyznaczenie najkorzystniejszej lokalizacji nowego lodowiska
w Krakowie z wykorzystaniem grawitacyjnego modelu Huffa.

- **Dane:** 6 istniejących lodowisk (ocena w Google, powierzchnia tafli, dostępność
  całoroczna, zadaszenie, cena biletu) oraz 18 dzielnic z liczbą mieszkańców.
  Czasy dojazdu wyznaczone z użyciem pakietu `osrm`.
- **Scenariusze:** 3 proponowane lokalizacje w parkach na południu miasta
  (Dębniki, Bieżanów-Prokocim, Swoszowice), każda w wariancie krytym i odkrytym.
- **Model:** prawdopodobieństwa wyboru lodowisk przez mieszkańców dzielnic na podstawie
  atrakcyjności obiektów i czasu dojazdu, a następnie szacunek liczby potencjalnych klientów.
- **Wynik:** najkorzystniejszą lokalizacją okazało się kryte lodowisko w Swoszowicach.
