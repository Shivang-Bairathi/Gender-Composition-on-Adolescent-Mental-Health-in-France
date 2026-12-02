# ========================================================================================
# 1_Load_Data
# ========================================================================================

library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)
library(readxl)
library(tidyverse)
library(fixest)

# Load HBSC survey rounds
hbsc_2001 <- read_csv("/Users/shlokpanpalia/Downloads/Allrounds_CSV/HBSC2001OAed1.0_F4.csv")
hbsc_2006 <- read_csv("/Users/shlokpanpalia/Downloads/Allrounds_CSV/HBSC2006OAed1.0_F1.csv")
hbsc_2010 <- read_csv("/Users/shlokpanpalia/Downloads/Allrounds_CSV/HBSC2010OAed1.0_F4.csv")
hbsc_2014 <- read_csv2("/Users/shlokpanpalia/Downloads/Allrounds_CSV/HBSC2014OAed2.0.csv", na = c("", " ", "."),
                       col_types = cols(emailfr_spec_txt = col_character()))
hbsc_2018 <- read_csv2("/Users/shlokpanpalia/Downloads/Allrounds_CSV/HBSC2018OAed1.1.csv", na = c("", " ", "."))
hbsc_2022 <- read_csv2("/Users/shlokpanpalia/Downloads/Allrounds_CSV/HBSC2022OAed1.0.csv", na = c("", " ", "."))

# Stack all rounds for France (countryno 250000); variables missing from a round become NA
# Names are lowercased so the same variable lines up across rounds (e.g. "COUNTRYno" in 2014)
france <- list(hbsc_2001, hbsc_2006, hbsc_2010, hbsc_2014, hbsc_2018, hbsc_2022) %>%
  lapply(function(d) d %>% rename_with(tolower) %>% filter(countryno == 250000)) %>%
  bind_rows()

stopifnot(all(france$surveyyear %in% c(2002, 2006, 2010, NA)),
          all(france$hbsc %in% c(2014, 2018, 2022, NA)))


# ========================================================================================
# Adam's 2_Create_Measures
# ========================================================================================

# === 1. Merge columns that were renamed across survey rounds ===
# Each merge: old name (2002-2010) + new name (2014-2022) -> one new column.
# Check no row has both, merge, then check no row was left empty (0).

# 1a. year = surveyyear + hbsc
stopifnot(!any(!is.na(france$surveyyear) & !is.na(france$hbsc)))
france <- france %>% mutate(year = coalesce(surveyyear, hbsc, 0))
stopifnot(france$year != 0)

# 1b. schoolid = schoolno + id2
stopifnot(!any(!is.na(france$schoolno) & !is.na(france$id2)))
france <- france %>% mutate(schoolid = coalesce(schoolno, id2, 0))
stopifnot(france$schoolid != 0)

# 1c. classid = classno + id3
stopifnot(!any(!is.na(france$classno) & !is.na(france$id3)))
france <- france %>% mutate(classid = coalesce(classno, id3, 0))
stopifnot(france$classid != 0)

# 1d-1g. Family affluence (FAS) items: old name (2002-2010) + fas name (2014-2022)
# Both rounds use the same codes:
#   car: 1-3   bedroom: 1-2   computers: 1-4   holidays: 1-4
# Unlike 1a-1c, students can skip these questions, so NA is allowed after the merge.
# Instead we check that no row has both, and that no answer is lost in the merge.

# 1d. fas_car = famcar + fasfamcar
stopifnot(!any(!is.na(france$famcar) & !is.na(france$fasfamcar)))
france <- france %>% mutate(fas_car = coalesce(famcar, fasfamcar))
stopifnot(sum(!is.na(france$fas_car)) == sum(!is.na(france$famcar)) + sum(!is.na(france$fasfamcar)),
          all(france$fas_car %in% c(1:3, NA)))

# 1e. fas_bedroom = bedroom + fasbedroom
stopifnot(!any(!is.na(france$bedroom) & !is.na(france$fasbedroom)))
france <- france %>% mutate(fas_bedroom = coalesce(bedroom, fasbedroom))
stopifnot(sum(!is.na(france$fas_bedroom)) == sum(!is.na(france$bedroom)) + sum(!is.na(france$fasbedroom)),
          all(france$fas_bedroom %in% c(1:2, NA)))

# 1f. fas_computers = computers + fascomputers
stopifnot(!any(!is.na(france$computers) & !is.na(france$fascomputers)))
france <- france %>% mutate(fas_computers = coalesce(computers, fascomputers))
stopifnot(sum(!is.na(france$fas_computers)) == sum(!is.na(france$computers)) + sum(!is.na(france$fascomputers)),
          all(france$fas_computers %in% c(1:4, NA)))

# 1g. fas_holidays = holidays + fasholidays
stopifnot(!any(!is.na(france$holidays) & !is.na(france$fasholidays)))
france <- france %>% mutate(fas_holidays = coalesce(holidays, fasholidays))
stopifnot(sum(!is.na(france$fas_holidays)) == sum(!is.na(france$holidays)) + sum(!is.na(france$fasholidays)),
          all(france$fas_holidays %in% c(1:4, NA)))

# Drop the old columns and put the merged ones first
france <- france %>%
  select(year, countryno, schoolid, classid, everything(),
         -surveyyear, -hbsc, -schoolno, -id2, -classno, -id3)

# === 2a. Create sister_ratio variable (includes second home) ===
# Share of GIRLS among siblings, as the brief asks for the share of girls among classmates.
france <- france %>%
  mutate(n_bro = coalesce(brothernum, brothershome1 + coalesce(brothershome2, 0)),
         n_sis = coalesce(sisternum,  sistershome1  + coalesce(sistershome2, 0)),
         n_sib = n_bro + n_sis,
         sister_ratio = n_sis / n_sib)
stopifnot(all(is.na(france$n_sib[france$year == 2018])))
stopifnot(all(france$sister_ratio >= 0 & france$sister_ratio <= 1, na.rm = TRUE))

# === 2b. Create sister_ratio variable (excludes second home) ===
france <- france %>%
  mutate(n_sib_first_home_only = brothershome1 + sistershome1,
         sister_ratio_first_home_only = sistershome1 / n_sib_first_home_only)
stopifnot(all(is.na(france$n_sib[france$year == 2018])))
stopifnot(all(is.na(france$n_sib_first_home_only[france$year == 2022])))
stopifnot(all(france$sister_ratio_first_home_only >= 0 & france$sister_ratio_first_home_only <= 1, na.rm = TRUE))

# ========================================================================
# WE DROP 46 PEOPLE WHO HAVE SEX AS NA HERE!!!
# ========================================================================
france_sexNA <- france %>% filter(!is.na(sex))

stopifnot(nrow(france) - nrow(france_sexNA) == 46)

# === 3a. Create number of classmate measure, number_classmate ===
# Each classid belongs to only one school within a year
stopifnot(all(france_sexNA %>%
                group_by(year, classid) %>%
                summarise(n_school = n_distinct(schoolid), .groups = "drop") %>%
                pull(n_school) == 1))

# Number of students with the same classid in the same year (excludes the student)
france_sexNA <- france_sexNA %>%
  group_by(year, classid) %>%
  mutate(number_classmate = n() - 1) %>%
  ungroup()
stopifnot(!any(is.na(france_sexNA$number_classmate)))
stopifnot(all(france_sexNA$number_classmate >= 0 & france_sexNA$number_classmate <= 50))

# === 3b. Create number of classmates who are girls, number_classmate_girls (excludes the student) ===
# sex: 1 = boy, 2 = girl. Girls in the class, minus 1 if the student is a girl
france_sexNA <- france_sexNA %>%
  group_by(year, classid) %>%
  mutate(number_classmate_girls = sum(sex == 2) - (sex == 2)) %>%
  ungroup()
stopifnot(!any(is.na(france_sexNA$number_classmate_girls)))
stopifnot(all(france_sexNA$number_classmate_girls >= 0 &
                france_sexNA$number_classmate_girls <= france_sexNA$number_classmate))


# === 3c. Create classmate gender ratio measure, c_gender_ratio = share of GIRLS among classmates ===
france_sexNA <- france_sexNA %>%
  mutate(c_gender_ratio = if_else(number_classmate == 0, NA_real_, number_classmate_girls / number_classmate))
stopifnot(all(france_sexNA$c_gender_ratio >= 0 & france_sexNA$c_gender_ratio <= 1, na.rm = TRUE))
stopifnot(all(is.na(france_sexNA$c_gender_ratio) == (france_sexNA$number_classmate == 0)))

# NOTE: france_sexNA is the full France sample. The regressions further down rebuild
# the same measures on their own, smaller samples (sibling_no2018 and classroom), and
# the balance tests are run on those regression samples. A cross-check below confirms
# that classroom$peer_girl_ratio equals c_gender_ratio here.


# ========================================================================================
# Adam taking Shivang's code to make siblings for regression
# ========================================================================================

france <- list(hbsc_2001, hbsc_2006, hbsc_2010, hbsc_2014, hbsc_2018, hbsc_2022) %>%
  lapply(function(d) d %>% rename_with(tolower) %>% filter(countryno == 250000)) %>%
  bind_rows()

stopifnot(all(france$surveyyear %in% c(2002, 2006, 2010, NA)),
          all(france$hbsc %in% c(2014, 2018, 2022, NA)))

# 1a. year = surveyyear + hbsc
stopifnot(!any(!is.na(france$surveyyear) & !is.na(france$hbsc)))
france <- france %>% mutate(year = coalesce(surveyyear, hbsc, 0))
stopifnot(france$year != 0)

# 1b. schoolid = schoolno + id2
stopifnot(!any(!is.na(france$schoolno) & !is.na(france$id2)))
france <- france %>% mutate(schoolid = coalesce(schoolno, id2, 0))
stopifnot(france$schoolid != 0)

# 1c. classid = classno + id3
stopifnot(!any(!is.na(france$classno) & !is.na(france$id3)))
france <- france %>% mutate(classid = coalesce(classno, id3, 0))
stopifnot(france$classid != 0)


Sibling <- france |> 
  select(
    year, sex, agecat, schoolid, grade, monthbirth, yearbirth, lifesat, feellow, irritable, nervous, sleepdifficulty, sleepdificulty, headache,
    stomachache, backache, dizzy, famcar, fasfamcar, bedroom, fasbedroom, computers, fascomputers, holidays, fasholidays, occupsesfa, occupsesmo,
    employfa, employmo, brothershome1, sistershome1, brothershome2, sistershome2, brothernum, sisternum, classid
  )   # yearbirth added (balance tests); brothershome2/sistershome2 added (second-home siblings)

#combining the multiple vars of the same thing

Sibling <- Sibling |> 
  mutate(sleep = coalesce(sleepdifficulty, sleepdificulty)) |> 
  select(-sleepdifficulty, -sleepdificulty) |> 
  mutate(car = coalesce(famcar, fasfamcar)) |> 
  mutate(bedrooms = coalesce(bedroom, fasbedroom)) |> 
  mutate(computer = coalesce(computers, fascomputers)) |> 
  mutate(holiday = coalesce(holidays, fasholidays)) |> 
  select(-famcar, -fasfamcar) |> 
  select(-bedroom, -fasbedroom) |> 
  select(-computers, -fascomputers) |> 
  select(-holidays, -fasholidays) |> 
  # Sibling counts INCLUDE siblings in a second home (2002-2010; not asked in 2014),
  # same definition as n_bro / n_sis in section 2a. 2022 asks one total question (brothernum).
  mutate(brothernumber = coalesce(brothernum, brothershome1 + coalesce(brothershome2, 0))) |> 
  select(-brothershome1, -brothershome2, -brothernum) |> 
  mutate(sisternumber = coalesce(sisternum, sistershome1 + coalesce(sistershome2, 0))) |> 
  select(-sistershome1, -sistershome2, -sisternum)
# Cross-check against section 2a (france_sexNA has the same pupils, in the same order,
# once the 46 pupils without a sex are left out)
stopifnot(isTRUE(all.equal(Sibling$brothernumber[!is.na(Sibling$sex)], france_sexNA$n_bro)),
          isTRUE(all.equal(Sibling$sisternumber[!is.na(Sibling$sex)],  france_sexNA$n_sis)))

# remove 2018  
sibling_no2018 <- Sibling |> 
  filter(year != 2018)

# seeing how many non-responses in each column
colSums(is.na(sibling_no2018))

# remove all observations with N/A for important vars

sibling_no2018 <- sibling_no2018 |>
  filter(!is.na(sisternumber), !is.na(brothernumber), !is.na(sex), !is.na(agecat), !is.na(monthbirth), 
         !is.na(lifesat), !is.na(feellow), !is.na(irritable), !is.na(nervous), !is.na(headache),
         !is.na(stomachache), !is.na(backache), !is.na(dizzy), !is.na(sleep), !is.na(car), !is.na(bedrooms), 
         !is.na(computer), !is.na(holiday)
  )

# creating mental health index: psychosomatic complaints score, 0-32, higher = more complaints
symp_items <- c("feellow", "irritable", "nervous", "sleep",
                "headache", "stomachache", "backache", "dizzy")

sapply(sibling_no2018[symp_items], range)

sibling_no2018 <- sibling_no2018 |> 
  mutate(across(all_of(symp_items), ~ 5 - .x))   # HBSC codes 1 = about every day ... 5 = rarely or never;
# reversed so that 0 = never, 4 = every day: HIGHER = MORE complaints

sibling_no2018 <- sibling_no2018 |> 
  mutate(symptoms = rowSums(across(all_of(symp_items))))

sibling_no2018 <- sibling_no2018 |> 
  mutate(z_symp = as.numeric(scale(symptoms)))

#test alpha
alpha_symp <- psych::alpha(sibling_no2018[, symp_items])
alpha_symp

# creating fasindex
sibling_no2018 <- sibling_no2018 |> 
  mutate(fas_score = (car - 1) + (bedrooms - 1) + (computer - 1) + (holiday - 1))

#shivang version
sibling_no2018 <- sibling_no2018 |> 
  mutate(shiv_z_fas = as.numeric(scale(fas_score)))

#ADAM version
sibling_no2018 <- sibling_no2018 |> 
  group_by(year) |> 
  mutate(adam_fas_z = (fas_score - mean(fas_score, na.rm = TRUE)) / sd(fas_score, na.rm = TRUE)) |> 
  ungroup()

#create sibling number and sister ratio (share of GIRLS among siblings) - keep in mind some are NaN for those without siblings
sibling_no2018 <- sibling_no2018 |> 
  mutate(siblingnum = brothernumber + sisternumber) |> 
  mutate(sisterratio = sisternumber/(brothernumber + sisternumber))
stopifnot(all(sibling_no2018$sisterratio >= 0 & sibling_no2018$sisterratio <= 1, na.rm = TRUE))



# making 2 dummies for faemploy and moemploy, 1 = employed, 0 = unemployed

#first cleaning occupsesfa and ma - remove 10s and combine 11,8 and 7 as unemployed
sibling_no2018 <- sibling_no2018 |>
  filter(is.na(occupsesfa) | occupsesfa != 10) |> 
  filter(is.na(occupsesmo) | occupsesmo != 10)


sibling_no2018 <- sibling_no2018 |> 
  mutate(occupsesfa = case_when(
    occupsesfa %in% c(7, 8, 11)             ~ 0,
    occupsesfa %in% c(1, 2, 3, 4, 5, 6, 9, 12)  ~ 1
  ))

sibling_no2018 <- sibling_no2018 |> 
  mutate(occupsesmo = case_when(
    occupsesmo %in% c(7, 8, 11)             ~ 0,
    occupsesmo %in% c(1, 2, 3, 4, 5, 6, 9, 12)  ~ 1
  ))

# cleaning employfa and mo - remove all 3s and change 2 and 4 to 0
sibling_no2018 <- sibling_no2018 |>
  filter(is.na(employfa) | employfa != 3) |> 
  filter(is.na(employmo) | employmo != 3)

sibling_no2018 <- sibling_no2018 |> 
  mutate(employfa = case_when(
    employfa %in% c(2, 4)             ~ 0,
    employfa %in% c(1)  ~ 1
  ))
sibling_no2018 <- sibling_no2018 |> 
  mutate(employmo = case_when(
    employmo %in% c(2, 4)             ~ 0,
    employmo %in% c(1)  ~ 1
  ))

# Adding 2 dummies for employ mo and fo
sibling_no2018 <- sibling_no2018 |> 
  mutate(faemploy = coalesce(employfa, occupsesfa)) |> 
  mutate(moemploy = coalesce(employmo, occupsesmo))

# Removing NA faemploy and maemploy
sibling_no2018 <- sibling_no2018 |>
  filter(!is.na(faemploy), !is.na(moemploy)
  )


# ========================================================================================
# Shlok's 4_Balance_Tests_Sibling_Ratio  (sex, year of birth, month of birth, school, FAS)
# ========================================================================================
# Each test is run on all pupils and then separately by number of siblings
# (1, 2, 3, 4, 5 or more). Every regression includes survey-round fixed effects,
# so pupils are only compared with others in the same round.
#
# Sample: sibling_no2018, i.e. exactly the sample used in the sisterratio regressions
# below (2018 removed, no missing symptoms/FAS/employment), minus only-children, who
# have no sisterratio. New data frame: sibling_bal.
# Variable names follow Final_Code.R: year, schoolid, sisterratio, siblingnum, adam_fas_z.

sibling_bal <- sibling_no2018 |>
  filter(!is.na(sisterratio)) |>                     # drops only-children (0/0 = NaN)
  mutate(sib_group = pmin(siblingnum, 5))             # 5 = five or more siblings
stopifnot(!any(sibling_bal$year == 2018),
          all(sibling_bal$sib_group %in% 1:5),
          all(sibling_bal$sisterratio >= 0 & sibling_bal$sisterratio <= 1))
table(sibling_bal$sib_group)

# Helper: same regression on all pupils and once per sibling group
sib_labels  <- c("All", "1 sibling", "2 siblings", "3 siblings", "4 siblings", "5+ siblings")
bal_samples <- c(list(sibling_bal), lapply(1:5, function(k) filter(sibling_bal, sib_group == k)))
names(bal_samples) <- sib_labels
bal_by_sib <- function(fml) {
  lapply(bal_samples, function(d) feols(fml, data = d, vcov = "iid", notes = FALSE))
}

# === 1. Sex (girl is the reference group) ===
bal_sex <- bal_by_sib(sisterratio ~ i(sex, ref = 2) | year)
etable(bal_sex, digits = 4)

# === 2. Year of birth ===
bal_yearbirth <- bal_by_sib(sisterratio ~ yearbirth | year)
etable(bal_yearbirth, digits = 4)

# === 3. Month of birth (January is the reference; joint test of all 11 months) ===
bal_monthbirth <- bal_by_sib(sisterratio ~ i(monthbirth, ref = 1) | year)
etable(bal_monthbirth, digits = 4)
sapply(bal_monthbirth, function(m) wald(m, keep = "monthbirth", print = FALSE)$p)   # joint p-values

# === 4. School ===
# F-test: does adding a fixed effect for each school (in each round) explain more
# than survey-round fixed effects alone? School ids are reused across rounds, so a
# school is year^schoolid.
school_f_test <- function(d) {
  restricted   <- feols(sisterratio ~ 1 | year,          data = d, notes = FALSE)
  unrestricted <- feols(sisterratio ~ 1 | year^schoolid, data = d, notes = FALSE, fixef.rm = "none")
  stopifnot(nobs(restricted) == nobs(unrestricted))
  schools <- unrestricted$fixef_sizes[[1]]
  df1 <- schools - restricted$fixef_sizes[[1]]
  df2 <- nobs(unrestricted) - schools
  f   <- ((sum(resid(restricted)^2) - sum(resid(unrestricted)^2)) / df1) /
    (sum(resid(unrestricted)^2) / df2)
  c(F = f, p = pf(f, df1, df2, lower.tail = FALSE), schools = schools, pupils = nobs(unrestricted))
}
bal_school <- sapply(bal_samples, school_f_test)
round(bal_school, 4)

# === 5. Family affluence (FAS index, standardised within round) ===
bal_fas <- bal_by_sib(sisterratio ~ adam_fas_z | year)
etable(bal_fas, digits = 4)
# 5b. Same, controlling for the pupil's own sex (boys report slightly higher FAS)
bal_fas_sex <- bal_by_sib(sisterratio ~ adam_fas_z + i(sex, ref = 2) | year)
etable(bal_fas_sex, digits = 4)

# === 6. Average and distribution of the sister ratio vs. random sex at birth ===
# (brief, "Are these variables as good as random?", second bullet)
# If each sibling's sex were an independent draw, then (a) the mean share of sisters
# would equal the share of girls at birth, 100/205 = 0.488, in every family size, and
# (b) within a family size k the number of sisters would be Binomial(k, 0.488).
# Departures point to parental stopping rules (son preference, or wanting one of each),
# which would make the sibling ratio non-random. Sample: sibling_bal (regression sample).
p_natural <- 100 / 205   # natural share of girls at birth (105 boys are born per 100 girls)

# 6a. Mean sister ratio (boys and girls pooled) by number of siblings, t-test vs 0.488
sib_mean <- sibling_bal |>
  group_by(sib_group) |>
  summarise(n = n(), mean_sister_ratio = mean(sisterratio), se = sd(sisterratio) / sqrt(n()),
            p_vs_natural = t.test(sisterratio, mu = p_natural)$p.value, .groups = "drop")
as.data.frame(sib_mean)
t.test(sibling_bal$sisterratio, mu = p_natural)                    # all pupils with siblings

# 6b. Number of sisters vs Binomial(k, 0.488), for k = 1 to 4 siblings
# (5+ siblings mixes family sizes, so it has no single binomial benchmark)
sib_binom <- do.call(rbind, lapply(1:4, function(k) {
  d     <- filter(sibling_bal, siblingnum == k)
  obs   <- tabulate(as.integer(d$sisternumber) + 1, nbins = k + 1)    # counts of 0, 1, ..., k sisters
  exp_p <- dbinom(0:k, k, p_natural)
  gof   <- chisq.test(obs, p = exp_p)
  data.frame(siblings = k, sisters = 0:k, observed = obs,
             expected = round(sum(obs) * exp_p, 1),
             obs_share = round(obs / sum(obs), 3), exp_share = round(exp_p, 3),
             chisq_p = round(gof$p.value, 4))
}))
sib_binom


# ========================================================================================
# Adam's 5_z_symp regression on sisterratio (share of girls among siblings)
# ========================================================================================

# === 1. Main regression (full sample, good controls) ===

main_reg <- feols(z_symp ~ sisterratio + i(sex, ref = 2) + i(monthbirth, ref = 1) + agecat |
                    year^schoolid,
                  data = sibling_no2018,
                  cluster = ~ year^schoolid)


# === 2. Regressions by number of siblings (good controls) ===
# Same specification as the main regression, restricted by siblingnum.
# Only children (siblingnum = 0) have no sisterratio, so they are already excluded.

# 2a. 1 sibling
reg_sib1 <- feols(z_symp ~ sisterratio + i(sex, ref = 2) + i(monthbirth, ref = 1) + agecat |
                    year^schoolid,
                  data = filter(sibling_no2018, siblingnum == 1),
                  cluster = ~ year^schoolid)

# 2b. 2 siblings
reg_sib2 <- feols(z_symp ~ sisterratio + i(sex, ref = 2) + i(monthbirth, ref = 1) + agecat |
                    year^schoolid,
                  data = filter(sibling_no2018, siblingnum == 2),
                  cluster = ~ year^schoolid)

# 2c. 3 siblings
reg_sib3 <- feols(z_symp ~ sisterratio + i(sex, ref = 2) + i(monthbirth, ref = 1) + agecat |
                    year^schoolid,
                  data = filter(sibling_no2018, siblingnum == 3),
                  cluster = ~ year^schoolid)

# 2d. 4 siblings
reg_sib4 <- feols(z_symp ~ sisterratio + i(sex, ref = 2) + i(monthbirth, ref = 1) + agecat |
                    year^schoolid,
                  data = filter(sibling_no2018, siblingnum == 4),
                  cluster = ~ year^schoolid)

# 2e. 5 or more siblings
reg_sib5plus <- feols(z_symp ~ sisterratio + i(sex, ref = 2) + i(monthbirth, ref = 1) + agecat |
                        year^schoolid,
                      data = filter(sibling_no2018, siblingnum >= 5),
                      cluster = ~ year^schoolid)


# === 3. Regressions with family controls (parents' employment, FAS) ===
# Same as sections 1-2, adding faemploy, moemploy and adam_fas_z.

# 3a. Full sample
main_reg_ctrl <- feols(z_symp ~ sisterratio + i(sex, ref = 2) + i(monthbirth, ref = 1) + agecat +
                         i(faemploy) + i(moemploy) + adam_fas_z |
                         year^schoolid,
                       data = sibling_no2018,
                       cluster = ~ year^schoolid)

# 3b. 1 sibling
reg_sib1_ctrl <- feols(z_symp ~ sisterratio + i(sex, ref = 2) + i(monthbirth, ref = 1) + agecat +
                         i(faemploy) + i(moemploy) + adam_fas_z |
                         year^schoolid,
                       data = filter(sibling_no2018, siblingnum == 1),
                       cluster = ~ year^schoolid)

# 3c. 2 siblings
reg_sib2_ctrl <- feols(z_symp ~ sisterratio + i(sex, ref = 2) + i(monthbirth, ref = 1) + agecat +
                         i(faemploy) + i(moemploy) + adam_fas_z |
                         year^schoolid,
                       data = filter(sibling_no2018, siblingnum == 2),
                       cluster = ~ year^schoolid)

# 3d. 3 siblings
reg_sib3_ctrl <- feols(z_symp ~ sisterratio + i(sex, ref = 2) + i(monthbirth, ref = 1) + agecat +
                         i(faemploy) + i(moemploy) + adam_fas_z |
                         year^schoolid,
                       data = filter(sibling_no2018, siblingnum == 3),
                       cluster = ~ year^schoolid)

# 3e. 4 siblings
reg_sib4_ctrl <- feols(z_symp ~ sisterratio + i(sex, ref = 2) + i(monthbirth, ref = 1) + agecat +
                         i(faemploy) + i(moemploy) + adam_fas_z |
                         year^schoolid,
                       data = filter(sibling_no2018, siblingnum == 4),
                       cluster = ~ year^schoolid)

# 3f. 5 or more siblings
reg_sib5plus_ctrl <- feols(z_symp ~ sisterratio + i(sex, ref = 2) + i(monthbirth, ref = 1) + agecat +
                             i(faemploy) + i(moemploy) + adam_fas_z |
                             year^schoolid,
                           data = filter(sibling_no2018, siblingnum >= 5),
                           cluster = ~ year^schoolid)


# === 4. Sex interaction: separate sisterratio slope for boys and girls ===

# 4a. Good controls
main_reg_bysex <- feols(z_symp ~ i(sex, sisterratio) + i(sex, ref = 2) + i(monthbirth, ref = 1) + agecat |
                          year^schoolid,
                        data = sibling_no2018,
                        cluster = ~ year^schoolid)

# 4b. Family controls (possible bad controls)
main_reg_bysex_ctrl <- feols(z_symp ~ i(sex, sisterratio) + i(sex, ref = 2) + i(monthbirth, ref = 1) + agecat +
                               i(faemploy) + i(moemploy) + adam_fas_z |
                               year^schoolid,
                             data = sibling_no2018,
                             cluster = ~ year^schoolid)


# === 5. Results tables ===

# 5a. Good controls
etable(main_reg, main_reg_bysex, reg_sib1, reg_sib2, reg_sib3, reg_sib4, reg_sib5plus,
       headers = c("Full sample", "Full sample with sex interaction",
                   "1 sibling", "2 siblings", "3 siblings", "4 siblings", "5+ siblings"),
       keep = "sisterratio",
       fitstat = ~ n + r2 + wr2)

# 5b. Family controls
etable(main_reg_ctrl, main_reg_bysex_ctrl, reg_sib1_ctrl, reg_sib2_ctrl, reg_sib3_ctrl, reg_sib4_ctrl, reg_sib5plus_ctrl,
       headers = c("Full sample", "Full sample with sex interaction",
                   "1 sibling", "2 siblings", "3 siblings", "4 siblings", "5+ siblings"),
       keep = "sisterratio",
       fitstat = ~ n + r2 + wr2)


# ========================================================================================
# Adam's 6_lifesat regression on sisterratio (share of girls among siblings)
# ========================================================================================


# === 1. Main regression (full sample, good controls) ===

main_reg_lifesat <- feols(lifesat ~ sisterratio + i(sex, ref = 2) + i(monthbirth, ref = 1) + agecat |
                            year^schoolid,
                          data = sibling_no2018,
                          cluster = ~ year^schoolid)


# === 2. Regressions by number of siblings (good controls) ===
# Same specification as the main regression, restricted by siblingnum.
# Only children (siblingnum = 0) have no sisterratio, so they are already excluded.

# 2a. 1 sibling
reg_sib1_lifesat <- feols(lifesat ~ sisterratio + i(sex, ref = 2) + i(monthbirth, ref = 1) + agecat |
                            year^schoolid,
                          data = filter(sibling_no2018, siblingnum == 1),
                          cluster = ~ year^schoolid)

# 2b. 2 siblings
reg_sib2_lifesat <- feols(lifesat ~ sisterratio + i(sex, ref = 2) + i(monthbirth, ref = 1) + agecat |
                            year^schoolid,
                          data = filter(sibling_no2018, siblingnum == 2),
                          cluster = ~ year^schoolid)

# 2c. 3 siblings
reg_sib3_lifesat <- feols(lifesat ~ sisterratio + i(sex, ref = 2) + i(monthbirth, ref = 1) + agecat |
                            year^schoolid,
                          data = filter(sibling_no2018, siblingnum == 3),
                          cluster = ~ year^schoolid)

# 2d. 4 siblings
reg_sib4_lifesat <- feols(lifesat ~ sisterratio + i(sex, ref = 2) + i(monthbirth, ref = 1) + agecat |
                            year^schoolid,
                          data = filter(sibling_no2018, siblingnum == 4),
                          cluster = ~ year^schoolid)

# 2e. 5 or more siblings
reg_sib5plus_lifesat <- feols(lifesat ~ sisterratio + i(sex, ref = 2) + i(monthbirth, ref = 1) + agecat |
                                year^schoolid,
                              data = filter(sibling_no2018, siblingnum >= 5),
                              cluster = ~ year^schoolid)


# === 3. Regressions with family controls (parents' employment, FAS) ===
# Same as sections 1-2, adding faemploy, moemploy and adam_fas_z.

# 3a. Full sample
main_reg_lifesat_ctrl <- feols(lifesat ~ sisterratio + i(sex, ref = 2) + i(monthbirth, ref = 1) + agecat +
                                 i(faemploy) + i(moemploy) + adam_fas_z |
                                 year^schoolid,
                               data = sibling_no2018,
                               cluster = ~ year^schoolid)

# 3b. 1 sibling
reg_sib1_lifesat_ctrl <- feols(lifesat ~ sisterratio + i(sex, ref = 2) + i(monthbirth, ref = 1) + agecat +
                                 i(faemploy) + i(moemploy) + adam_fas_z |
                                 year^schoolid,
                               data = filter(sibling_no2018, siblingnum == 1),
                               cluster = ~ year^schoolid)

# 3c. 2 siblings
reg_sib2_lifesat_ctrl <- feols(lifesat ~ sisterratio + i(sex, ref = 2) + i(monthbirth, ref = 1) + agecat +
                                 i(faemploy) + i(moemploy) + adam_fas_z |
                                 year^schoolid,
                               data = filter(sibling_no2018, siblingnum == 2),
                               cluster = ~ year^schoolid)

# 3d. 3 siblings
reg_sib3_lifesat_ctrl <- feols(lifesat ~ sisterratio + i(sex, ref = 2) + i(monthbirth, ref = 1) + agecat +
                                 i(faemploy) + i(moemploy) + adam_fas_z |
                                 year^schoolid,
                               data = filter(sibling_no2018, siblingnum == 3),
                               cluster = ~ year^schoolid)

# 3e. 4 siblings
reg_sib4_lifesat_ctrl <- feols(lifesat ~ sisterratio + i(sex, ref = 2) + i(monthbirth, ref = 1) + agecat +
                                 i(faemploy) + i(moemploy) + adam_fas_z |
                                 year^schoolid,
                               data = filter(sibling_no2018, siblingnum == 4),
                               cluster = ~ year^schoolid)

# 3f. 5 or more siblings
reg_sib5plus_lifesat_ctrl <- feols(lifesat ~ sisterratio + i(sex, ref = 2) + i(monthbirth, ref = 1) + agecat +
                                     i(faemploy) + i(moemploy) + adam_fas_z |
                                     year^schoolid,
                                   data = filter(sibling_no2018, siblingnum >= 5),
                                   cluster = ~ year^schoolid)


# === 4. Sex interaction: separate sisterratio slope for boys and girls ===

# 4a. Good controls
main_reg_lifesat_bysex <- feols(lifesat ~ i(sex, sisterratio) + i(sex, ref = 2) + i(monthbirth, ref = 1) + agecat |
                                  year^schoolid,
                                data = sibling_no2018,
                                cluster = ~ year^schoolid)

# 4b. Family controls (possible bad controls)
main_reg_lifesat_ctrl_bysex <- feols(lifesat ~ i(sex, sisterratio) + i(sex, ref = 2) + i(monthbirth, ref = 1) + agecat +
                                       i(faemploy) + i(moemploy) + adam_fas_z |
                                       year^schoolid,
                                     data = sibling_no2018,
                                     cluster = ~ year^schoolid)


# === 5. Results tables ===

# 5a. Good controls
etable(main_reg_lifesat, main_reg_lifesat_bysex, reg_sib1_lifesat, reg_sib2_lifesat, reg_sib3_lifesat,
       reg_sib4_lifesat, reg_sib5plus_lifesat,
       headers = c("Full sample", "Full sample with sex interaction term",
                   "1 sibling", "2 siblings", "3 siblings", "4 siblings", "5+ siblings"),
       keep = "sisterratio",
       fitstat = ~ n + r2 + wr2)

# 5b. Family controls
etable(main_reg_lifesat_ctrl, main_reg_lifesat_ctrl_bysex, reg_sib1_lifesat_ctrl, reg_sib2_lifesat_ctrl, reg_sib3_lifesat_ctrl,
       reg_sib4_lifesat_ctrl, reg_sib5plus_lifesat_ctrl,
       headers = c("Full sample", "Full sample with sex interaction term",
                   "1 sibling", "2 siblings", "3 siblings", "4 siblings", "5+ siblings"),
       keep = "sisterratio",
       fitstat = ~ n + r2 + wr2)


# Making the classroom effects dataset - class ratio doesnt include the observer
classroom <- france |> 
  select(
    year, sex, agecat, schoolid, grade, monthbirth, yearbirth, lifesat, feellow, irritable, nervous, sleepdifficulty, sleepdificulty, headache,
    stomachache, backache, dizzy, famcar, fasfamcar, bedroom, fasbedroom, computers, fascomputers, holidays, fasholidays, occupsesfa, occupsesmo,
    employfa, employmo, classid
  )   # yearbirth added: needed for the class balance tests below

#combining the multiple vars of the same thing

classroom <- classroom |> 
  mutate(sleep = coalesce(sleepdifficulty, sleepdificulty)) |> 
  select(-sleepdifficulty, -sleepdificulty) |> 
  mutate(car = coalesce(famcar, fasfamcar)) |> 
  mutate(bedrooms = coalesce(bedroom, fasbedroom)) |> 
  mutate(computer = coalesce(computers, fascomputers)) |> 
  mutate(holiday = coalesce(holidays, fasholidays)) |> 
  select(-famcar, -fasfamcar) |> 
  select(-bedroom, -fasbedroom) |> 
  select(-computers, -fascomputers) |> 
  select(-holidays, -fasholidays)

# seeing how many non-responses in each column
colSums(is.na(classroom))



#Making the class peer ratio: share of GIRLS among classmates (the student is left out)
# Computed on every pupil with a known sex, BEFORE any other filter, so that classmates
# with a missing age category or missing outcomes still count towards the ratio.
# (Filtering on agecat first changed the ratio for 1,948 pupils in 170 classes.)
classroom <- classroom |>
  filter(!is.na(sex), !is.na(classid))

classroom <- classroom |>
  group_by(year, classid) |>
  mutate(
    class_girls = sum(sex == 2, na.rm = TRUE),
    class_boys  = sum(sex == 1, na.rm = TRUE),
    class_size  = class_girls + class_boys,
    peer_girl_ratio = (class_girls - (sex == 2)) / (class_size - 1)
  ) |>
  ungroup()
stopifnot(all(classroom$peer_girl_ratio >= 0 & classroom$peer_girl_ratio <= 1, na.rm = TRUE))

# Cross-check: identical to c_gender_ratio built in section 2 on france_sexNA
# (same pupils in the same order, class_size - 1 = number_classmate)
stopifnot(nrow(classroom) == nrow(france_sexNA),
          all(classroom$class_size - 1 == france_sexNA$number_classmate),
          isTRUE(all.equal(classroom$peer_girl_ratio, france_sexNA$c_gender_ratio)))

# School type (single-sex or mixed), also computed before any further filter
classroom <- classroom |>
  group_by(year, schoolid) |>
  mutate(school_type = case_when(all(sex == 1) ~ "boys_only",
                                 all(sex == 2) ~ "girls_only",
                                 TRUE          ~ "mixed")) |>
  ungroup()
stopifnot(!any(is.na(classroom$school_type)))
table(classroom$year, classroom$school_type)

# remove all observations with N/A for important vars

classroom <- classroom |>
  filter(!is.na(sex), !is.na(agecat), !is.na(monthbirth), 
         !is.na(lifesat), !is.na(feellow), !is.na(irritable), !is.na(nervous), !is.na(headache),
         !is.na(stomachache), !is.na(backache), !is.na(dizzy), !is.na(sleep), !is.na(car), !is.na(bedrooms), 
         !is.na(computer), !is.na(holiday)
  )

# Age subsets are created further down (classroom_11, classroom_11_13, classroom_15),
# after the symptom and FAS indices are built. The whole-sample filter(agecat == 1)
# that used to sit here made the "11, 13 and 15 yr olds" regressions (m5-m8) run on
# 11-year-olds only, so factor(agecat) had a single level and feols stopped with an error.

# making 2 dummies for faemploy and moemploy, 1 = employed

#first cleaning occupsesfa and ma - remove 10s and combine 11,8 and 7 as unemployed
classroom <- classroom |>
  filter(is.na(occupsesfa) | occupsesfa != 10) |> 
  filter(is.na(occupsesmo) | occupsesmo != 10)


classroom <- classroom |> 
  mutate(occupsesfa = case_when(
    occupsesfa %in% c(7, 8, 11)             ~ 0,
    occupsesfa %in% c(1, 2, 3, 4, 5, 6, 9, 12)  ~ 1
  ))

classroom <- classroom |> 
  mutate(occupsesmo = case_when(
    occupsesmo %in% c(7, 8, 11)             ~ 0,
    occupsesmo %in% c(1, 2, 3, 4, 5, 6, 9, 12)  ~ 1
  ))

# cleaning employfa and mo - remove all 3s and change 2 and 4 to 0
classroom <- classroom |>
  filter(is.na(employfa) | employfa != 3) |> 
  filter(is.na(employmo) | employmo != 3)

classroom <- classroom |> 
  mutate(employfa = case_when(
    employfa %in% c(2, 4)             ~ 0,
    employfa %in% c(1)  ~ 1
  ))
classroom <- classroom |> 
  mutate(employmo = case_when(
    employmo %in% c(2, 4)             ~ 0,
    employmo %in% c(1)  ~ 1
  ))

# Adding 2 dummies for employ mo and fo
classroom <- classroom |> 
  mutate(faemploy = coalesce(employfa, occupsesfa)) |> 
  mutate(moemploy = coalesce(employmo, occupsesmo))

# Removing NA faemploy and maemploy
classroom <- classroom |>
  filter(!is.na(faemploy), !is.na(moemploy)
  )

# creating mental health index: psychosomatic complaints score, 0-32, higher = more complaints
symp_items <- c("feellow", "irritable", "nervous", "sleep",
                "headache", "stomachache", "backache", "dizzy")

sapply(classroom[symp_items], range)

classroom <- classroom |> 
  mutate(across(all_of(symp_items), ~ 5 - .x))   # HBSC codes 1 = about every day ... 5 = rarely or never;
# reversed so that 0 = never, 4 = every day: HIGHER = MORE complaints

classroom <- classroom |> 
  mutate(symptoms = rowSums(across(all_of(symp_items))))

classroom <- classroom |> 
  mutate(z_symp = as.numeric(scale(symptoms)))

#test alpha
alpha_symp <- psych::alpha(classroom[, symp_items])
alpha_symp

# Creating Fas Index
classroom <- classroom |> 
  mutate(fas_score = (car - 1) + (bedrooms - 1) + (computer - 1) + (holiday - 1))

#shivang version
classroom <- classroom |> 
  mutate(shiv_z_fas = as.numeric(scale(fas_score)))

#ADAM version
classroom <- classroom |> 
  group_by(year) |> 
  mutate(adam_fas_z = (fas_score - mean(fas_score, na.rm = TRUE)) / sd(fas_score, na.rm = TRUE)) |> 
  ungroup()

classroom_11_13 <- classroom |> filter(agecat %in% c(1, 2))   # 11 and 13 yr olds
classroom_15    <- classroom |> filter(agecat == 3)           # 15 yr olds
classroom_11    <- classroom |> filter(agecat == 1)           # 11 yr olds
stopifnot(nrow(classroom_11) + nrow(classroom_15) + sum(classroom$agecat == 2) == nrow(classroom))
classroom_13    <- classroom |> filter(agecat == 2)           # 13 yr olds


# ========================================================================================
# Adam's 3_Balance_Test  (moved here: now run on the classroom REGRESSION sample)
# ========================================================================================
# Balance tests on peer_girl_ratio (share of girls among classmates), separately for
# each age group. Sample = classroom, i.e. exactly the pupils in regressions m1-m8
# (all rounds incl. 2018, no missing symptoms/FAS/employment/monthbirth). Previously
# these ran on france_sexNA (the full France sample), not on the regression sample.
#
# agecat: 1 = age 11, 2 = age 13, 3 = age 15.
# If classmate gender composition is as good as random, none of these characteristics
# should predict peer_girl_ratio.
#
# Structure: one section per characteristic, one subsection per age group:
#   1. Sex            -> 1a. age 11   1b. age 13   1c. age 15   1d. all ages
#   2. Year of birth  -> 2a. age 11   2b. age 13   2c. age 15   2d. all ages
#                        2e. all ages with school FE (SEs clustered by school)
#                        2f. all ages with boys-only / girls-only school dummies
#   3. Month of birth -> 3a. age 11   3b. age 13   3c. age 15   3d. all ages
#   4. Family affluence (all FAS items together, all years pooled) -> 4a. age 11   4b. all ages
#                        4c. FAS index (year FE)   4d. FAS index (school FE), each for age 11 and all ages
#                        4e. FAS index (school FE + sex control), age 11 and all ages
#
# fsplit = ~ year runs each regression on all years together ("Full sample")
# and then on each year (2002, 2006, 2010, 2014, 2018, 2022) separately.

age11 <- classroom_11
age13 <- classroom_13
age15 <- classroom_15

# Distribution of peer_girl_ratio by age group
ggplot(classroom %>% filter(!is.na(peer_girl_ratio)), aes(x = peer_girl_ratio)) +
  geom_histogram(binwidth = 0.05, boundary = 0) +
  labs(x = "Share of classmates who are girls", y = "Number of students") +
  facet_wrap(~ agecat, labeller = labeller(agecat = c(`1` = "Age 11", `2` = "Age 13", `3` = "Age 15")))


# === 1. Sex (girl is the reference group) ===
# Note: because the student is left out of their own class count, a boy's classmates
# include every girl in the class while a girl's exclude herself, so within a class
# boys mechanically have a HIGHER peer_girl_ratio than girls (about +0.06).
# 1a. Age 11
balance_sex_age11 <- feols(peer_girl_ratio ~ i(sex, ref = 2), data = age11, fsplit = ~ year)
etable(balance_sex_age11)

# 1b. Age 13
balance_sex_age13 <- feols(peer_girl_ratio ~ i(sex, ref = 2), data = age13, fsplit = ~ year)
etable(balance_sex_age13)

# 1c. Age 15
balance_sex_age15 <- feols(peer_girl_ratio ~ i(sex, ref = 2), data = age15, fsplit = ~ year)
etable(balance_sex_age15)

# 1d. All Ages
balance_sex_all_ages <- feols(peer_girl_ratio ~ i(sex, ref = 2), data = classroom, fsplit = ~ year)
etable(balance_sex_all_ages)

etable(balance_sex_age11[[1]], balance_sex_age13[[1]], balance_sex_age15[[1]], balance_sex_all_ages[[1]],
       headers = c("Age 11", "Age 13", "Age 15", "All ages"))

# Same but cluster at school level
# === 1. Sex (girl is the reference group) ===
# Standard errors clustered at the school level. schoolid is reused across
# survey years, so clusters are defined by year^schoolid.

# 1a. Age 11
balance_sex_age11_cluster <- feols(peer_girl_ratio ~ i(sex, ref = 2), data = age11,
                                   fsplit = ~ year, cluster = ~ year^schoolid)
etable(balance_sex_age11_cluster)

# 1b. Age 13
balance_sex_age13_cluster <- feols(peer_girl_ratio ~ i(sex, ref = 2), data = age13,
                                   fsplit = ~ year, cluster = ~ year^schoolid)
etable(balance_sex_age13_cluster)

# 1c. Age 15
balance_sex_age15_cluster <- feols(peer_girl_ratio ~ i(sex, ref = 2), data = age15,
                                   fsplit = ~ year, cluster = ~ year^schoolid)
etable(balance_sex_age15_cluster)

# 1d. All Ages
balance_sex_all_ages_cluster <- feols(peer_girl_ratio ~ i(sex, ref = 2), data = classroom,
                                      fsplit = ~ year, cluster = ~ year^schoolid)
etable(balance_sex_all_ages_cluster)

etable(balance_sex_age11_cluster[[1]], balance_sex_age13_cluster[[1]],
       balance_sex_age15_cluster[[1]], balance_sex_all_ages_cluster[[1]],
       headers = c("Age 11", "Age 13", "Age 15", "All ages"))


# === 2. Year of birth ===
# 2a. Age 11
balance_yearbirth_age11 <- feols(peer_girl_ratio ~ yearbirth, data = age11, fsplit = ~ year)
etable(balance_yearbirth_age11)

# 2b. Age 13
balance_yearbirth_age13 <- feols(peer_girl_ratio ~ yearbirth, data = age13, fsplit = ~ year)
etable(balance_yearbirth_age13)

# 2c. Age 15
balance_yearbirth_age15 <- feols(peer_girl_ratio ~ yearbirth, data = age15, fsplit = ~ year)
etable(balance_yearbirth_age15)

# 2d. All Ages
balance_year_all_ages <- feols(peer_girl_ratio ~ yearbirth, data = classroom, fsplit = ~ year)
etable(balance_year_all_ages)

# 2e. All ages, with school fixed effects (compares students within the same school)
# schoolid numbers are reused across rounds, so a school is year^schoolid.
# SEs clustered by school: students in the same school share almost the same peer_girl_ratio.
balance_year_all_ages_schoolFE <- feols(peer_girl_ratio ~ yearbirth | year^schoolid, data = classroom,
                                        fsplit = ~ year, cluster = ~ year^schoolid)
etable(balance_year_all_ages_schoolFE)

etable(balance_yearbirth_age11[[1]], balance_yearbirth_age13[[1]], balance_yearbirth_age15[[1]], balance_year_all_ages[[1]], balance_year_all_ages_schoolFE[[1]],
       headers = c("Age 11", "Age 13", "Age 15", "All ages", "All ages with school FE"))

# 2f. All ages, controlling for single-sex schools instead of school FE
# (school_type was built above, before any pupil was dropped for missing outcomes)
balance_year_all_ages_singlesex <- feols(peer_girl_ratio ~ yearbirth + i(school_type, ref = "mixed"),
                                         data = classroom, fsplit = ~ year, cluster = ~ year^schoolid)
etable(balance_year_all_ages_singlesex)

# Compare: no controls vs single-sex, all years pooled
etable(balance_year_all_ages[[1]], balance_year_all_ages_singlesex[[1]], cluster = ~ year^schoolid)


# === 3. Month of birth (January is the reference) ===

# 3a. Age 11
balance_monthbirth_age11 <- feols(peer_girl_ratio ~ i(monthbirth, ref = 1), data = age11, fsplit = ~ year)
etable(balance_monthbirth_age11)
sapply(balance_monthbirth_age11, function(m) wald(m, print = FALSE)$p)

# 3b. Age 13
balance_monthbirth_age13 <- feols(peer_girl_ratio ~ i(monthbirth, ref = 1), data = age13, fsplit = ~ year)
etable(balance_monthbirth_age13)
sapply(balance_monthbirth_age13, function(m) wald(m, print = FALSE)$p)

# 3c. Age 15
balance_monthbirth_age15 <- feols(peer_girl_ratio ~ i(monthbirth, ref = 1), data = age15, fsplit = ~ year)
etable(balance_monthbirth_age15)
sapply(balance_monthbirth_age15, function(m) wald(m, print = FALSE)$p)

# 3d. All ages
balance_monthbirth_all_ages <- feols(peer_girl_ratio ~ i(monthbirth, ref = 1), data = classroom, fsplit = ~ year)
etable(balance_monthbirth_all_ages)
sapply(balance_monthbirth_all_ages, function(m) wald(m, print = FALSE)$p)

etable(balance_monthbirth_age11[[1]], balance_monthbirth_all_ages[[1]],
       headers = c("Age 11", "All ages"))

# === 4. Family affluence (FAS items, all four together) ===
# One regression with all four items; each is categorical, so i() makes a dummy per answer
# (lowest answer is the reference). wald() tests all FAS dummies jointly.
# All years pooled only. Year FE because the holidays question changed in 2014
# and computer ownership rises over time. SEs clustered by school.
# FAS items in this data frame are called car, bedrooms, computer, holiday.
# 4a. Age 11
balance_fas_age11 <- feols(peer_girl_ratio ~ i(car) + i(bedrooms) + i(computer) + i(holiday) | year,
                           data = age11, cluster = ~ year^schoolid)
etable(balance_fas_age11)
wald(balance_fas_age11)

# 4b. All ages
balance_fas_all_ages <- feols(peer_girl_ratio ~ i(car) + i(bedrooms) + i(computer) + i(holiday) | year,
                              data = classroom, cluster = ~ year^schoolid)
etable(balance_fas_all_ages)
wald(balance_fas_all_ages)

# --- FAS index: adam_fas_z (built above, standardised within each year) ---
# 4c. FAS index, year FE (compares students across schools)
balance_fas_index_age11 <- feols(peer_girl_ratio ~ adam_fas_z | year,
                                 data = age11, cluster = ~ year^schoolid)
balance_fas_index_all_ages <- feols(peer_girl_ratio ~ adam_fas_z | year,
                                    data = classroom, cluster = ~ year^schoolid)
etable(balance_fas_index_age11, balance_fas_index_all_ages, headers = c("Age 11", "All ages"))

# 4d. FAS index, school FE (compares students within the same school)
balance_fas_index_age11_schoolFE <- feols(peer_girl_ratio ~ adam_fas_z | year^schoolid,
                                          data = age11, cluster = ~ year^schoolid)
balance_fas_index_all_ages_schoolFE <- feols(peer_girl_ratio ~ adam_fas_z | year^schoolid,
                                             data = classroom, cluster = ~ year^schoolid)
etable(balance_fas_index_age11_schoolFE, balance_fas_index_all_ages_schoolFE, headers = c("Age 11", "All ages"))

# 4e. FAS index, school FE + control for the student's own sex
# peer_girl_ratio leaves the student out of their own count, so within a class boys
# mechanically have a higher value than girls (about +0.06). Boys also report slightly
# higher affluence, so without a sex control, 4d picks up this mechanical sex effect.
balance_fas_index_age11_schoolFE_sex <- feols(peer_girl_ratio ~ adam_fas_z + i(sex, ref = 2) | year^schoolid,
                                              data = age11, cluster = ~ year^schoolid)
balance_fas_index_all_ages_schoolFE_sex <- feols(peer_girl_ratio ~ adam_fas_z + i(sex, ref = 2) | year^schoolid,
                                                 data = classroom, cluster = ~ year^schoolid)
etable(balance_fas_index_age11_schoolFE_sex, balance_fas_index_all_ages_schoolFE_sex, headers = c("Age 11", "All ages"))


# === 5. Variation of the share of girls across classes vs. random allocation ===
# (brief, "Are these variables as good as random?", second bullet)
# Class-level data: every class in the regression sample with its FULL composition
# (class_girls and class_size were computed before any pupil was dropped).
# A class's age group is the most common agecat among its pupils.
class_level <- classroom |>
  group_by(year, schoolid, classid) |>
  summarise(class_girls = first(class_girls), class_size = first(class_size),
            agecat = as.numeric(names(which.max(table(agecat)))), .groups = "drop") |>
  mutate(share_girls = class_girls / class_size) |>
  filter(class_size >= 2)        # one-pupil classes have no peer ratio and are not in the regressions

# 5a. Dispersion test against the binomial benchmark.
# If pupils were allocated to classes at random, the number of girls in a class of
# size n would be Binomial(n, p). The statistic sum((girls - n p)^2 / (n p (1 - p)))
# over classes is chi-square with (classes - number of p's estimated) degrees of freedom.
# dispersion_ratio = statistic / df: 1 = classes vary exactly as much as chance would
# make them; above 1 = classes are more gender-segregated than chance.
# Two benchmarks:
#   "school": p = the school's share of girls in that round (random allocation WITHIN
#             school). Only schools with 2+ sampled classes carry information, and HBSC
#             often samples one class per school, so this test has little power early on.
#   "round":  p = the round's share of girls (random allocation across ALL sampled
#             classes). Also picks up differences between schools.
# Single-sex schools are left out of both: they are real but not a random-allocation issue.
disp_test <- function(cl, benchmark = "school") {
  cl <- cl |>
    group_by(year, schoolid) |>
    mutate(p_school = sum(class_girls) / sum(class_size)) |>
    ungroup() |>
    filter(p_school > 0, p_school < 1)
  if (benchmark == "school") {
    cl <- cl |> mutate(p = p_school)
    n_groups <- n_distinct(paste(cl$year, cl$schoolid))
  } else {
    cl <- cl |> group_by(year) |> mutate(p = sum(class_girls) / sum(class_size)) |> ungroup()
    n_groups <- n_distinct(cl$year)
  }
  chi <- sum((cl$class_girls - cl$class_size * cl$p)^2 / (cl$class_size * cl$p * (1 - cl$p)))
  df  <- nrow(cl) - n_groups
  c(classes = nrow(cl), groups = n_groups,
    dispersion_ratio = if (df > 0) chi / df else NA_real_,
    p_value          = if (df > 0) pchisq(chi, df, lower.tail = FALSE) else NA_real_,
    sd_share_girls   = sd(cl$share_girls))
}
age_splits <- list(`Age 11`   = filter(class_level, agecat == 1),
                   `Age 13`   = filter(class_level, agecat == 2),
                   `Age 15`   = filter(class_level, agecat == 3),
                   `All ages` = class_level)
class_disp_school <- sapply(age_splits, disp_test, benchmark = "school")   # within school
class_disp_round  <- sapply(age_splits, disp_test, benchmark = "round")    # across all classes
round(class_disp_school, 4)
round(class_disp_round, 4)

# 5b. Permutation check: reallocate pupils to classes at random within each school and
# round (sex reshuffled across the school's pupils, class sizes unchanged), 200 times,
# and compare the spread (SD) of the class share of girls with the spread we observe.
# p_value = share of random allocations with at least the observed spread.
# Uses the full roster of each class (france_sexNA), restricted to classes in the sample.
roster <- france_sexNA |>
  select(year, schoolid, classid, sex) |>
  inner_join(select(class_level, year, schoolid, classid, agecat), by = c("year", "schoolid", "classid"))
stopifnot(nrow(roster) == sum(class_level$class_size))
sd_by_age <- function(r) {
  r |>
    group_by(agecat, year, schoolid, classid) |>
    summarise(share = mean(sex == 2), .groups = "drop") |>
    group_by(agecat) |>
    summarise(sd = sd(share), .groups = "drop") |>
    pull(sd)
}
observed_sd <- sd_by_age(roster)
set.seed(2026)
perm_sd <- replicate(200, sd_by_age(roster |> group_by(year, schoolid) |> mutate(sex = sample(sex)) |> ungroup()))
class_perm <- data.frame(age = c("Age 11", "Age 13", "Age 15"),
                         observed_sd    = round(observed_sd, 4),
                         random_sd_mean = round(rowMeans(perm_sd), 4),
                         random_sd_97.5 = round(apply(perm_sd, 1, quantile, 0.975), 4),
                         p_value        = rowMeans(perm_sd >= observed_sd))
class_perm


# running regressions for classroom effects
library(fixest)

# Fixed effects and clustering: schoolid and classid numbers are REUSED across survey
# rounds (709 of 1,297 classid values and 387 of 1,255 schoolid values appear in more
# than one round), so a school is year^schoolid and a class is year^classid, as in the
# sibling regressions and the balance tests. "| schoolid + year" with cluster = ~classid
# treated different schools/classes in different rounds as the same unit.

# 11 olds regression with school-by-round fixed effects

# All controls
# z_symp as dependant
reg_1 <- classroom_11 |> filter(!is.na(peer_girl_ratio))
m1 <- feols(z_symp ~ peer_girl_ratio + factor(sex, levels = c(2, 1)) + monthbirth +
              faemploy + moemploy + adam_fas_z + factor(class_size) | year^schoolid,
            data = reg_1, cluster = ~ year^classid)
summary(m1)

# life satisfaction as dependant
m2 <- feols(lifesat ~ peer_girl_ratio + factor(sex, levels = c(2, 1)) + monthbirth +
              faemploy + moemploy + adam_fas_z + factor(class_size) | year^schoolid,
            data = reg_1, cluster = ~ year^classid)
summary(m2)

etable(m1, m2)

# Only good controls, no fa or moemploy
# Z_symp as dependant
m3 <- feols(z_symp ~ peer_girl_ratio + factor(sex, levels = c(2, 1)) + monthbirth
            + adam_fas_z + factor(class_size) | year^schoolid,
            data = reg_1, cluster = ~ year^classid)
summary(m3)

# life satisfaction as dependant
m4 <- feols(lifesat ~ peer_girl_ratio + factor(sex, levels = c(2, 1)) + monthbirth
            + adam_fas_z + factor(class_size) | year^schoolid,
            data = reg_1, cluster = ~ year^classid)
summary(m4)

etable(m3, m4)


# 11, 13 and 15 yr olds with school-by-round fixed effects
# all controls
reg_2 <- classroom |> filter(!is.na(peer_girl_ratio))
m5 <- feols(z_symp ~ peer_girl_ratio + factor(agecat) + factor(sex, levels = c(2, 1)) + monthbirth +
              faemploy + moemploy + adam_fas_z + factor(class_size) | year^schoolid,
            data = reg_2, cluster = ~ year^classid)
summary(m5)

# life satisfaction as dependant
m6 <- feols(lifesat ~ peer_girl_ratio + factor(agecat) + factor(sex, levels = c(2, 1)) + monthbirth +
              faemploy + moemploy + adam_fas_z + factor(class_size) | year^schoolid,
            data = reg_2, cluster = ~ year^classid)
summary(m6)

etable(m5, m6)

# Only good controls
m7<- feols(z_symp ~ peer_girl_ratio + factor(agecat) + factor(sex, levels = c(2, 1)) + monthbirth
           + adam_fas_z + factor(class_size) | year^schoolid,
           data = reg_2, cluster = ~ year^classid)
summary(m7)

# life satisfaction as dependant
m8 <- feols(lifesat ~ peer_girl_ratio + factor(agecat) + factor(sex, levels = c(2, 1)) + monthbirth
            + adam_fas_z + factor(class_size) | year^schoolid,
            data = reg_2, cluster = ~ year^classid)
summary(m8)

etable(m7, m8)


# 11 and 13 yr olds only: the ages at which class composition passes the randomness
# checks (balance tests and dispersion/permutation tests above). Same specifications.
reg_3 <- classroom_11_13 |> filter(!is.na(peer_girl_ratio))

# Only good controls
m9 <- feols(z_symp ~ peer_girl_ratio + factor(agecat) + factor(sex, levels = c(2, 1)) + monthbirth
            + adam_fas_z + factor(class_size) | year^schoolid,
            data = reg_3, cluster = ~ year^classid)
m10 <- feols(lifesat ~ peer_girl_ratio + factor(agecat) + factor(sex, levels = c(2, 1)) + monthbirth
             + adam_fas_z + factor(class_size) | year^schoolid,
             data = reg_3, cluster = ~ year^classid)
etable(m9, m10)

# All controls
m11 <- feols(z_symp ~ peer_girl_ratio + factor(agecat) + factor(sex, levels = c(2, 1)) + monthbirth +
               faemploy + moemploy + adam_fas_z + factor(class_size) | year^schoolid,
             data = reg_3, cluster = ~ year^classid)
m12 <- feols(lifesat ~ peer_girl_ratio + factor(agecat) + factor(sex, levels = c(2, 1)) + monthbirth +
               faemploy + moemploy + adam_fas_z + factor(class_size) | year^schoolid,
             data = reg_3, cluster = ~ year^classid)
etable(m11, m12)


# Sex interaction: separate share-of-girls slope for boys and girls (good controls),
# age 11 and ages 11-13. Mirrors section 4 of the sibling regressions.
m13 <- feols(z_symp ~ i(sex, peer_girl_ratio) + factor(sex, levels = c(2, 1)) + monthbirth
             + adam_fas_z + factor(class_size) | year^schoolid,
             data = reg_1, cluster = ~ year^classid)
m14 <- feols(lifesat ~ i(sex, peer_girl_ratio) + factor(sex, levels = c(2, 1)) + monthbirth
             + adam_fas_z + factor(class_size) | year^schoolid,
             data = reg_1, cluster = ~ year^classid)
m15 <- feols(z_symp ~ i(sex, peer_girl_ratio) + factor(agecat) + factor(sex, levels = c(2, 1)) + monthbirth
             + adam_fas_z + factor(class_size) | year^schoolid,
             data = reg_3, cluster = ~ year^classid)
m16 <- feols(lifesat ~ i(sex, peer_girl_ratio) + factor(agecat) + factor(sex, levels = c(2, 1)) + monthbirth
             + adam_fas_z + factor(class_size) | year^schoolid,
             data = reg_3, cluster = ~ year^classid)
etable(m13, m14, m15, m16, headers = c("Age 11", "Age 11", "Ages 11-13", "Ages 11-13"),
       keep = "peer_girl_ratio")

# Summary tables
etable(m3, m1, m9, m11, m7, m5, headers = c("Age 11", "Age 11", "Ages 11-13", "Ages 11-13", "All ages", "All ages"),
       keep = "peer_girl_ratio", fitstat = ~ n + r2 + wr2)
etable(m4, m2, m10, m12, m8, m6, headers = c("Age 11", "Age 11", "Ages 11-13", "Ages 11-13", "All ages", "All ages"),
       keep = "peer_girl_ratio", fitstat = ~ n + r2 + wr2)

# ------------------------------------------------------------------------------
# Converting tables to LaTeX form
# ------------------------------------------------------------------------------
dir.create("tables", showWarnings = FALSE)

# ---- helpers ---------------------------------------------------------------------------
star  <- function(p) ifelse(is.na(p), "", ifelse(p < .01, "***", ifelse(p < .05, "**", ifelse(p < .1, "*", ""))))
fnum  <- function(x, d = 3) ifelse(is.na(x), "--", formatC(x, format = "f", digits = d, big.mark = ","))
fint  <- function(x) formatC(x, format = "d", big.mark = ",")
# coefficient cell: "b***" and "(se)" as two rows
bse   <- function(m, v, d = 3) c(paste0(fnum(coef(m)[v], d), star(pvalue(m)[v])), paste0("(", fnum(se(m)[v], d), ")"))
row   <- function(label, cells) paste0(label, " & ", paste(cells, collapse = " & "), " \\\\")
two_rows <- function(label, cellmat) {   # cellmat: 2 x k matrix (coef row, se row)
  paste0(row(label, cellmat[1, ]), "\n", row("", cellmat[2, ]))
}
write_tab <- function(lines, file) writeLines(lines, file.path("tables", file))
# p-value that two coefficients in one model are equal
p_diff <- function(m, a, b) {
  V <- vcov(m); d <- coef(m)[a] - coef(m)[b]
  s <- sqrt(V[a, a] + V[b, b] - 2 * V[a, b]); 2 * pnorm(-abs(d / s))
}
cronbach <- function(X) { X <- as.matrix(X); k <- ncol(X); k / (k - 1) * (1 - sum(apply(X, 2, var)) / var(rowSums(X))) }

symp_items <- c("feellow", "irritable", "nervous", "sleep", "headache", "stomachache", "backache", "dizzy")

# ========================================================================================
# Samples by survey round                      -> tables/tab_samples.tex (appendix)
# ========================================================================================
cls_n <- reg_2 |> group_by(year) |> summarise(pupils = n(), classes = n_distinct(classid), schools = n_distinct(schoolid))
sib_n <- sibling_bal |> group_by(year) |> summarise(pupils = n(), schools = n_distinct(schoolid))
years <- c(2002, 2006, 2010, 2014, 2018, 2022)
lines <- c("\\begin{tabular}{lcccc}", "\\toprule",
           " & \\multicolumn{3}{c}{Class sample} & Sibling sample \\\\",
           "\\cmidrule(lr){2-4} \\cmidrule(lr){5-5}",
           "Survey round & Pupils & Classes & Schools & Pupils \\\\", "\\midrule")
for (y in years) {
  c1 <- cls_n[cls_n$year == y, ]; s1 <- sib_n[sib_n$year == y, ]
  lines <- c(lines, row(y, c(fint(c1$pupils), fint(c1$classes), fint(c1$schools),
                             if (nrow(s1)) fint(s1$pupils) else "--")))
}
lines <- c(lines, "\\midrule",
           row("Total", c(fint(sum(cls_n$pupils)), fint(sum(cls_n$classes)), fint(sum(cls_n$schools)), fint(sum(sib_n$pupils)))),
           "\\bottomrule", "\\end{tabular}")
write_tab(lines, "tab_samples.tex")

# ========================================================================================
# Descriptive statistics and Cronbach's alpha   -> tables/tab_desc.tex
# ========================================================================================
desc <- function(d, has_sib = FALSE) {
  c(fint(nrow(d)),
    paste0(fnum(mean(d$sex == 2) * 100, 1)),
    if (has_sib) "--" else paste0(fnum(mean(d$peer_girl_ratio, na.rm = TRUE), 3), " (", fnum(sd(d$peer_girl_ratio, na.rm = TRUE), 3), ")"),
    if (has_sib) paste0(fnum(mean(d$sisterratio), 3), " (", fnum(sd(d$sisterratio), 3), ")") else "--",
    if (has_sib) paste0(fnum(mean(d$siblingnum), 2), " (", fnum(sd(d$siblingnum), 2), ")") else "--",
    paste0(fnum(mean(d$symptoms), 2), " (", fnum(sd(d$symptoms), 2), ")"),
    fnum(cronbach(d[symp_items]), 3),
    paste0(fnum(mean(d$lifesat), 2), " (", fnum(sd(d$lifesat), 2), ")"),
    paste0(fnum(mean(d$adam_fas_z), 2), " (", fnum(sd(d$adam_fas_z), 2), ")"))
}
sib_desc <- sibling_bal |> mutate(peer_girl_ratio = NA_real_)
D <- cbind(desc(reg_1), desc(reg_3), desc(reg_2), desc(sib_desc, TRUE))
labs <- c("Pupils", "Girls (\\%)", "Share of girls among classmates", "Share of girls among siblings",
          "Number of siblings", "Psychosomatic complaints (0--32)", "\\quad Cronbach's $\\alpha$ (8 items)",
          "Life satisfaction (0--10)", "Family affluence (z)")
lines <- c("\\begin{tabular}{lcccc}", "\\toprule",
           " & \\multicolumn{3}{c}{Class sample} & Sibling sample \\\\", "\\cmidrule(lr){2-4} \\cmidrule(lr){5-5}",
           " & Age 11 & Ages 11--13 & All ages & All ages \\\\", "\\midrule")
for (i in seq_along(labs)) lines <- c(lines, row(labs[i], D[i, ]))
lines <- c(lines, "\\bottomrule", "\\end{tabular}")
write_tab(lines, "tab_desc.tex")

# ========================================================================================
# Balance tests, share of girls among classmates, by age group -> tables/tab_class_balance.tex
# (all rows re-estimated here with SEs clustered by school x round, so the table is uniform)
# ========================================================================================
age_data <- list(`Age 11` = reg_1, `Age 13` = filter(reg_2, agecat == 2), `Age 15` = filter(reg_2, agecat == 3), `All ages` = reg_2)
bal_cls <- lapply(age_data, function(d) list(
  sex  = feols(peer_girl_ratio ~ i(sex, ref = 2), d, cluster = ~ year^schoolid),
  yob  = feols(peer_girl_ratio ~ yearbirth, d, cluster = ~ year^schoolid),
  mob  = feols(peer_girl_ratio ~ i(monthbirth, ref = 1), d, cluster = ~ year^schoolid),
  fas  = feols(peer_girl_ratio ~ adam_fas_z | year, d, cluster = ~ year^schoolid),
  fas2 = feols(peer_girl_ratio ~ adam_fas_z + i(sex, ref = 2) | year^schoolid, d, cluster = ~ year^schoolid)))
lines <- c("\\begin{tabular}{lcccc}", "\\toprule",
           " & Age 11 & Age 13 & Age 15 & All ages \\\\", "\\midrule",
           two_rows("Boy (ref. girl)",            sapply(bal_cls, function(b) bse(b$sex, "sex::1", 3))),
           two_rows("Year of birth",              sapply(bal_cls, function(b) bse(b$yob, "yearbirth", 4))),
           row("Month of birth: joint $p$-value", sapply(bal_cls, function(b) fnum(wald(b$mob, print = FALSE)$p, 3))),
           two_rows("Family affluence (z), round FE", sapply(bal_cls, function(b) bse(b$fas, "adam_fas_z", 4))),
           two_rows("Family affluence (z), school FE + sex", sapply(bal_cls, function(b) bse(b$fas2, "adam_fas_z", 4))),
           "\\midrule",
           row("Pupils", sapply(bal_cls, function(b) fint(nobs(b$sex)))),
           "\\bottomrule", "\\end{tabular}")
write_tab(lines, "tab_class_balance.tex")

# ========================================================================================
# Is the spread of the class share of girls what random allocation would give? -> tables/tab_class_random.tex
# ========================================================================================
cs <- class_disp_school; cr <- class_disp_round
pm <- class_perm
lines <- c("\\begin{tabular}{lcccc}", "\\toprule",
           " & Age 11 & Age 13 & Age 15 & All ages \\\\", "\\midrule",
           row("Classes", fint(cs["classes", ])),
           row("Schools", fint(cs["groups", ])),
           "\\addlinespace",
           "\\multicolumn{5}{l}{\\textit{Binomial dispersion test (ratio = 1 under random allocation)}} \\\\",
           row("Within school: dispersion ratio", paste0(fnum(cs["dispersion_ratio", ], 3), star(cs["p_value", ]))),
           row("\\quad $p$-value", fnum(cs["p_value", ], 3)),
           row("Across round: dispersion ratio", paste0(fnum(cr["dispersion_ratio", ], 3), star(cr["p_value", ]))),
           row("\\quad $p$-value", fnum(cr["p_value", ], 3)),
           "\\addlinespace",
           "\\multicolumn{5}{l}{\\textit{Permutation test (200 random re-allocations within school and round)}} \\\\",
           row("SD of class share of girls: observed", c(fnum(pm$observed_sd, 3), "--")),
           row("SD under random allocation: mean", c(fnum(pm$random_sd_mean, 3), "--")),
           row("SD under random allocation: 97.5th percentile", c(fnum(pm$random_sd_97.5, 3), "--")),
           row("$p$-value (share of re-allocations with SD $\\geq$ observed)", c(fnum(pm$p_value, 3), "--")),
           "\\bottomrule", "\\end{tabular}")
write_tab(lines, "tab_class_random.tex")

# Figure: distribution of the class share of girls by age group -> tables/fig_class_share.pdf (appendix)
p <- ggplot(reg_2, aes(x = peer_girl_ratio)) +
  geom_histogram(binwidth = 0.05, boundary = 0, fill = "grey40", colour = "white") +
  facet_wrap(~ agecat, labeller = labeller(agecat = c(`1` = "Age 11", `2` = "Age 13", `3` = "Age 15"))) +
  labs(x = "Share of girls among classmates", y = "Pupils") + theme_minimal(base_size = 11)
ggsave("tables/fig_class_share.pdf", p, width = 7, height = 2.6)

# ========================================================================================
# Balance tests, share of girls among siblings, by number of siblings -> tables/tab_sib_balance.tex
# ========================================================================================
lines <- c("\\begin{tabular}{lcccccc}", "\\toprule",
           " & All & 1 sibling & 2 siblings & 3 siblings & 4 siblings & 5+ siblings \\\\", "\\midrule",
           two_rows("Boy (ref. girl)", sapply(bal_sex, function(m) bse(m, "sex::1", 3))),
           two_rows("Year of birth",   sapply(bal_yearbirth, function(m) bse(m, "yearbirth", 4))),
           row("Month of birth: joint $p$-value", sapply(bal_monthbirth, function(m) fnum(wald(m, keep = "monthbirth", print = FALSE)$p, 3))),
           row("School fixed effects: $F$-test $p$-value", fnum(bal_school["p", ], 3)),
           two_rows("Family affluence (z)", sapply(bal_fas, function(m) bse(m, "adam_fas_z", 4))),
           two_rows("Family affluence (z), with sex control", sapply(bal_fas_sex, function(m) bse(m, "adam_fas_z", 4))),
           "\\midrule",
           row("Pupils", sapply(bal_sex, function(m) fint(nobs(m)))),
           "\\bottomrule", "\\end{tabular}")
write_tab(lines, "tab_sib_balance.tex")

# Average and distribution of the share of sisters vs random sex at birth -> tables/tab_sib_random.tex
gof_p <- sapply(1:4, function(k) sib_binom$chisq_p[sib_binom$siblings == k][1])
same  <- sapply(2:4, function(k) { r <- sib_binom[sib_binom$siblings == k, ]
c(obs = sum(r$observed[r$sisters %in% c(0, k)]) / sum(r$observed), exp = sum(r$exp_share[r$sisters %in% c(0, k)])) })
allt <- t.test(sibling_bal$sisterratio, mu = p_natural)
lines <- c("\\begin{tabular}{lcccccc}", "\\toprule",
           " & 1 sibling & 2 siblings & 3 siblings & 4 siblings & 5+ siblings & All \\\\", "\\midrule",
           row("Pupils", c(fint(sib_mean$n), fint(nrow(sibling_bal)))),
           row("Mean share of girls among siblings", c(paste0(fnum(sib_mean$mean_sister_ratio, 3), star(sib_mean$p_vs_natural)), paste0(fnum(allt$estimate, 3), star(allt$p.value)))),
           row("\\quad $p$-value vs 0.488", c(fnum(sib_mean$p_vs_natural, 3), fnum(allt$p.value, 3))),
           row("Binomial goodness-of-fit $p$-value", c(fnum(gof_p, 3), "--", "--")),
           row("All-same-sex sibling sets: observed share", c("--", fnum(same["obs", ], 3), "--", "--")),
           row("\\quad expected share under binomial", c("--", fnum(same["exp", ], 3), "--", "--")),
           "\\bottomrule", "\\end{tabular}")
write_tab(lines, "tab_sib_random.tex")

# ========================================================================================
# Sibling regressions (Panel A complaints, Panel B life satisfaction) -> tables/tab_sib_reg.tex,
# and with family controls -> tables/tab_sib_reg_ctrl.tex (appendix)
# ========================================================================================
sib_tab <- function(mods_s, mods_l, file) {
  hdr <- c("\\begin{tabular}{lcccccc}", "\\toprule",
           " & Full sample & 1 sibling & 2 siblings & 3 siblings & 4 siblings & 5+ siblings \\\\", "\\midrule")
  body <- function(mods, panel) c(
    paste0("\\multicolumn{7}{l}{\\textit{", panel, "}} \\\\"),
    two_rows("Share of girls among siblings", sapply(mods, function(m) bse(m, "sisterratio", 3))),
    row("Pupils", sapply(mods, function(m) fint(nobs(m)))),
    row("Within $R^2$", sapply(mods, function(m) fnum(r2(m, "wr2"), 3))))
  write_tab(c(hdr, body(mods_s, "Panel A: psychosomatic complaints (z-score)"), "\\addlinespace",
              body(mods_l, "Panel B: life satisfaction (0--10)"), "\\bottomrule", "\\end{tabular}"), file)
}
sib_tab(list(main_reg, reg_sib1, reg_sib2, reg_sib3, reg_sib4, reg_sib5plus),
        list(main_reg_lifesat, reg_sib1_lifesat, reg_sib2_lifesat, reg_sib3_lifesat, reg_sib4_lifesat, reg_sib5plus_lifesat),
        "tab_sib_reg.tex")
sib_tab(list(main_reg_ctrl, reg_sib1_ctrl, reg_sib2_ctrl, reg_sib3_ctrl, reg_sib4_ctrl, reg_sib5plus_ctrl),
        list(main_reg_lifesat_ctrl, reg_sib1_lifesat_ctrl, reg_sib2_lifesat_ctrl, reg_sib3_lifesat_ctrl, reg_sib4_lifesat_ctrl, reg_sib5plus_lifesat_ctrl),
        "tab_sib_reg_ctrl.tex")

# Sibling regressions by own sex -> tables/tab_sib_reg_bysex.tex
bysex <- list(main_reg_bysex, main_reg_bysex_ctrl, main_reg_lifesat_bysex, main_reg_lifesat_ctrl_bysex)
lines <- c("\\begin{tabular}{lcccc}", "\\toprule",
           " & \\multicolumn{2}{c}{Complaints (z)} & \\multicolumn{2}{c}{Life satisfaction} \\\\",
           "\\cmidrule(lr){2-3} \\cmidrule(lr){4-5}", " & (1) & (2) & (3) & (4) \\\\", "\\midrule",
           two_rows("Share of girls among siblings $\\times$ boy",  sapply(bysex, function(m) bse(m, "sex::1:sisterratio", 3))),
           two_rows("Share of girls among siblings $\\times$ girl", sapply(bysex, function(m) bse(m, "sex::2:sisterratio", 3))),
           row("$p$-value: boy = girl", sapply(bysex, function(m) fnum(p_diff(m, "sex::1:sisterratio", "sex::2:sisterratio"), 3))),
           "\\midrule",
           row("Family controls", c("No", "Yes", "No", "Yes")),
           row("Pupils", sapply(bysex, function(m) fint(nobs(m)))),
           "\\bottomrule", "\\end{tabular}")
write_tab(lines, "tab_sib_reg_bysex.tex")

# ========================================================================================
# Class regressions (Panel A complaints, Panel B life satisfaction) -> tables/tab_class_reg.tex
# ========================================================================================
cls_s <- list(m3, m1, m9, m11, m7, m5); cls_l <- list(m4, m2, m10, m12, m8, m6)
body <- function(mods, panel) c(
  paste0("\\multicolumn{7}{l}{\\textit{", panel, "}} \\\\"),
  two_rows("Share of girls among classmates", sapply(mods, function(m) bse(m, "peer_girl_ratio", 3))),
  row("Pupils", sapply(mods, function(m) fint(nobs(m)))),
  row("Within $R^2$", sapply(mods, function(m) fnum(r2(m, "wr2"), 3))))
lines <- c("\\begin{tabular}{lcccccc}", "\\toprule",
           " & \\multicolumn{2}{c}{Age 11} & \\multicolumn{2}{c}{Ages 11--13} & \\multicolumn{2}{c}{All ages} \\\\",
           "\\cmidrule(lr){2-3} \\cmidrule(lr){4-5} \\cmidrule(lr){6-7}",
           " & (1) & (2) & (3) & (4) & (5) & (6) \\\\", "\\midrule",
           body(cls_s, "Panel A: psychosomatic complaints (z-score)"), "\\addlinespace",
           body(cls_l, "Panel B: life satisfaction (0--10)"), "\\midrule",
           row("Family controls", rep(c("No", "Yes"), 3)),
           "\\bottomrule", "\\end{tabular}")
write_tab(lines, "tab_class_reg.tex")

# Class regressions by own sex -> tables/tab_class_reg_bysex.tex
cb <- list(m13, m14, m15, m16)
lines <- c("\\begin{tabular}{lcccc}", "\\toprule",
           " & \\multicolumn{2}{c}{Age 11} & \\multicolumn{2}{c}{Ages 11--13} \\\\",
           "\\cmidrule(lr){2-3} \\cmidrule(lr){4-5}",
           " & Complaints (z) & Life sat. & Complaints (z) & Life sat. \\\\", "\\midrule",
           two_rows("Share of girls $\\times$ boy",  sapply(cb, function(m) bse(m, "sex::1:peer_girl_ratio", 3))),
           two_rows("Share of girls $\\times$ girl", sapply(cb, function(m) bse(m, "sex::2:peer_girl_ratio", 3))),
           row("$p$-value: boy = girl", sapply(cb, function(m) fnum(p_diff(m, "sex::1:peer_girl_ratio", "sex::2:peer_girl_ratio"), 3))),
           "\\midrule",
           row("Pupils", sapply(cb, function(m) fint(nobs(m)))),
           "\\bottomrule", "\\end{tabular}")
write_tab(lines, "tab_class_reg_bysex.tex")

cat("Tables written to tables/:\n"); print(list.files("tables"))