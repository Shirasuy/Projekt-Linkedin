#sprawdzanie danych po przekształceniu
names(dane)

sum(is.na(dane))
#mamy łącznie 614853 NA w danych, czyli 614853 komórek w których nie ma informacji 
614853/(nrow(dane)*ncol(dane))*100
#czyli troszkę ponad 7% komórek ma braki

miss_var_summary(dane)
#w każdej kolumnie ile jest i ile procent to braki
#liczba braków w applies zmniejszyła się o 13 z powodu usunięcia duplikatów lub filtrowania

gg_miss_var(dane, show_pct = TRUE) # wykres odsetka NA
#industry name3 brakuje 89,5% i name2 80,9%- wynika ze specyfiki danych (tylko jedna branża jest w ogłoszeniu w większości przypadków)
#applies nie ma 81,2%
#normalized salary nie ma 71,3%
#pay period i salary base nie ma 70,9%
#formatted experience level nie ma 23,7%
#pozostałe kilka % lub 0% NA (szczególnie dla utworzonych zmiennych zero jedynkowych)

miss_var_summary(dane %>% select(views))
#o 1 zmniejszyła się ilość braków

miss_var_summary(dane %>% select(remote_allowed))
#mamy teraz 0 braków, bo przyjęliśmy, że  brak informacji to wartość 0/FALSE

miss_var_summary(dane %>% select(formatted_experience_level))
#mieliśmy 29406 pustych wartości a teraz mamy tyle NA, bo tak je przekodowaliśmy

miss_var_summary(dane %>% select(sponsored))
#tak jak w przypadku formatted_experience_level, przyjęliśmy, że brak informacji to wartość 0/FLASE

dane %>%
  select(liczba_benefitow) %>%
  miss_var_summary()
#tak jak wyżej

dane %>%
  select(starts_with(c("bf_", "sk_"))) %>%
  miss_var_summary()
#jak wyżej


dane %>%
  select(pay_period, salary_base, normalized_salary) %>%
  gg_miss_upset()
#pay period i salary base są dostępne, ale nie ma normalized salary dla 491 obserwacji

dane %>%
  filter(
    is.na(normalized_salary),
    !is.na(salary_base),
    !is.na(pay_period)
  ) %>%
  mutate(
    expected_check = case_when(
      pay_period == "HOURLY" ~ salary_base * 2080,
      pay_period == "BIWEEKLY" ~ salary_base * 26,
      pay_period == "WEEKLY" ~ salary_base * 52,
      pay_period == "MONTHLY" ~ salary_base * 12,
      pay_period == "YEARLY" ~ salary_base,
      TRUE ~ NA_real_
    )
  ) %>%
  summarise(
    liczba = n(),
    ponizej_progu = sum(expected_check < 15000, na.rm = TRUE),
    powyzej_progu = sum(expected_check > 1000000, na.rm = TRUE),
    w_przedziale = sum(
      expected_check >= 15000 & expected_check <= 1000000,
      na.rm = TRUE
    )
  )
#Wszystkie 491 przypadków, w których normalized_salary jest brakujące, mają wyliczoną wartość roczną poza przyjętym przedziałem (odrzucenie wartości odstającyh, nieprawdopodobnych wynagrodzeń)

dane %>%
  count(formatted_experience_level, .drop = FALSE)

postings %>%
  distinct(job_id, .keep_all = TRUE) %>%
  filter(currency == "USD" | currency == "") %>%
  count(formatted_experience_level, sort = TRUE)
#z tych 2 poleceń wynikało, że mamy 1449 NA spowodowanych pominięciem kategorii internship

#zrobiliśmy zmianę kodu, tak, aby jednak uwzględnić internship - wykryliśmy swój błąd dzięki analizie NA

dane %>%
  select(starts_with("industry_name")) %>%
gg_miss_upset()
#1436 ma braki we wszystkich 3, 10649 ma braki tylko w 3, 98802 ma braki w 2 i 3
#Czyli potwierdza się, żę wynika to ze specyfiki danych (tylko jedna branża jest w ogłoszeniu w większości przypadków)

dane %>%
  select(employee_count, follower_count) %>%
  miss_var_summary()

dane %>%
  select(employee_count, follower_count, wielkosc_firmy) %>%
  gg_miss_upset()
#mamy 1716 braków (1,39%), braki w emplyee i follower count są w 100% współwystępujące
#zostały stworzone przy left_join lub jeśli ich wartości były ujemne
#Czyli wielkosc_firmy nie wprowadziła dodatkowych braków względem employee_count

dane %>%
  select(applies, views) %>%
  miss_var_summary()
dane %>%
  select(applies, views) %>%
  gg_miss_upset()
#W 98 829 ogłoszeniach brakuje wyłącznie liczby applies.
#W 1687 ogłoszeniach nie ma ani liczby applies, ani liczby views
#Tylko w 1 ogłoszeniu brakuje tylko liczby views

