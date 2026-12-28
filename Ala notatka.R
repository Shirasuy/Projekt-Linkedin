library(naniar)
library(ggplot2)
#sprawdzenie surowych danych
sum(is.na(benefits))
#brak NA
sum(is.na(employee_counts))
#brak NA
sum(is.na(industries))
#brak NA
sum(is.na(job_industries))
#brak NA
sum(is.na(job_skills))
#brak NA
sum(is.na(postings))
#777058 NA
sum(is.na(skills))
#brak NA

#sprawdzamy dalej postings, bo tam jest najwięcej NA
#nie oznacza to, że nie ma braków, bo może nie być jakiś rekordów wcale 
gg_miss_var(postings, show_pct = TRUE)
miss_var_summary(postings)

names(postings)
str(postings)

#sprawdzamy te, które są character, ale omijamy kolumny, które zupełnie nie będą potrzebne w analizie
unique(postings$pay_period)
#występuje ""
sum(postings$pay_period == "", na.rm = TRUE)
sum(postings$location == "", na.rm = TRUE)
sum(postings$formatted_work_type == "", na.rm = TRUE)
sum(postings$formatted_experience_level == "", na.rm = TRUE)
sum(postings$skills_desc == "", na.rm = TRUE)
sum(postings$title == "", na.rm = TRUE)
sum(postings$company_name == "", na.rm = TRUE)

#dalej w raporcie będziemy przeliczać salary na normalized, a żeby to zrobić wykorzystujemy pay period
#sprawdzamy zatem zależności braków między nimi
#żeby użyć ggmiss muszą być NA, czyli zamieniamy na NA
postings_braki <- postings %>%
replace_with_na(replace = list(pay_period = ""))
gg_miss_upset(postings_braki %>%
select(pay_period, normalized_salary))
#Wszystkie braki są współwystępujące dla pay_period i normalized_salary -> czyli wszystkie obserwacje, w których nie podano okresu wynagrodzenia, charakteryzowały się również brakiem ustandaryzowanego wynagrodzenia. Czyli może być powiązanie braków z nieujawnioną informacją o wynagrodzeniach
gg_miss_upset(postings %>%
select(min_salary, max_salary))
#Wszystkie braki są współwystępujące dla min salary i max salary -> czyli wszystkie obserwacje, w których nie podano minimalnego wynagrodzenia, charakteryzowały się również brakiem maksymalnego wynagrodzenia. Czyki może być  powiązanie braków z nieujawnioną informacją o wynagrodzeniach
gg_miss_upset(postings %>%
select(min_salary, normalized_salary))
#6280 braków jest współwystępujących dla min salary i normalized salary -> Wszystkie braki w normalized_salary współwystępują z brakami w min_salary, ale nie wszystkie braki w min_salary oznaczają brak normalized_salary

gg_miss_upset(postings %>%
select(min_salary, max_salary, med_salary, normalized_salary))
#W 87 776 ogłoszeniach nie podano żadnej z czterech analizowanych informacji o wynagrodzeniu.
#W 29 793 ogłoszeniach dostępny jest przedział wynagrodzenia, ale nie podano mediany.
#W 6 280 ogłoszeniach nie podano przedziału wynagrodzenia, ale dostępna jest mediana.

gg_miss_upset(postings %>%
select(remote_allowed, applies))
#W większości przypadków braki obu zmiennych występują jednocześnie.
#Istnieją jednak ogłoszenia, w których informacja o pracy zdalnej jest niedostępna, ale znamy liczbę aplikacji.
#Występuje również sytuacja odwrotna – znamy informację o pracy zdalnej, ale nie znamy liczby aplikacji.

#PRÓBA
postings %>%
  filter(
    is.na(min_salary),
    is.na(max_salary),
    !is.na(med_salary)
  ) %>%
  mutate(
    expected_med = case_when(
      pay_period == "HOURLY" ~ med_salary * 2080,
      pay_period == "BIWEEKLY" ~ med_salary * 26,
      pay_period == "WEEKLY" ~ med_salary * 52,
      pay_period == "MONTHLY" ~ med_salary * 12,
      pay_period == "YEARLY" ~ med_salary,
      TRUE ~ NA_real_
    )
  ) %>%
  summarise(
    liczba_ogloszen = n(),
    zgodne = sum(dplyr::near(expected_med, normalized_salary), na.rm = TRUE),
    rozne = sum(
      !is.na(expected_med) &
        !is.na(normalized_salary) &
        !dplyr::near(expected_med, normalized_salary)
    )
  )
#PRÓBA2
postings %>%
  filter(
    is.na(med_salary),
    !is.na(min_salary),
    !is.na(max_salary)
  ) %>%
  mutate(
    expected_range = case_when(
      pay_period == "HOURLY" ~ (min_salary + max_salary) / 2 * 2080,
      pay_period == "BIWEEKLY" ~ (min_salary + max_salary) / 2 * 26,
      pay_period == "WEEKLY" ~ (min_salary + max_salary) / 2 * 52,
      pay_period == "MONTHLY" ~ (min_salary + max_salary) / 2 * 12,
      pay_period == "YEARLY" ~ (min_salary + max_salary) / 2,
      TRUE ~ NA_real_
    )
  ) %>%
  summarise(
    liczba_ogloszen = n(),
    zgodne = sum(dplyr::near(expected_range, normalized_salary), na.rm = TRUE),
    rozne = sum(
      !is.na(expected_range) &
        !is.na(normalized_salary) &
        !dplyr::near(expected_range, normalized_salary)
    )
  )
#sprawdzanie danych po przekształceniu
names(dane)

sum(is.na(dane))
#mamy łącznie 446956 NA w danych, czyli 446956 komórek w których nie ma informacji 
446956/(nrow(dane)*ncol(dane))*100
#czyli troszkę ponad 5% NA

miss_var_summary(dane)
#w każdej kolumnie ile jest i ile procent to braki

gg_miss_var(dane, show_pct = TRUE) # wykres odsetka NA
#industry name3 brakuje ok 90% i name2 ok 75%- wynika ze specyfiki danych
#applies nie ma 80%
#normalized salary nie ma 75%
#formatted experience level nie ma 25%
#pozostałe kilka % lub 0% NA (szczególnie dla utowrzonych zmiennych zero jedynkowych)

vis_miss(dane) 

miss_case_summary(dane)
#w każdym wierszu analogicznie
#najwięcej mamy 15,9% NA w wwierszach, czyli w 11 kolumnach brakuje informacji dla danego job posting - oceniamy, że to mało
