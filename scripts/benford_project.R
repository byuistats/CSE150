###  Me working aout the analysis and results for the Benford project
#

pacman::p_load(tidyverse, benford.analysis)
pacman::p_load_current_gh("byuidatascience/data4benfords")

##



#### Benford's Tests ###

data4benfords::benford_accounting %>%
  filter(data == "gm") %>%
  chisq.test(x = .$n, p = .$benford_percent, y = NULL)

data4benfords::benford_accounting %>%
  filter(data == "government") %>%
  chisq.test(x = .$n, p = .$benford_percent, y = NULL)

# not significant
data4benfords::benford_accounting %>%
  filter(data == "sino") %>%
  chisq.test(x = .$n, p = .$benford_percent, y = NULL)

data4benfords::benford_accounting %>%
  filter(data == "utility") %>%
  chisq.test(x = .$n, p = .$benford_percent, y = NULL)


# not significant
data4benfords::benford %>%
  filter(data == "cities", country == "Fiction") %>%
  chisq.test(x = .$n, p = .$benford_percent, y = NULL, simulate.p.value = TRUE)

# not significant
data4benfords::benford %>%
  filter(data == "cities", country == "US") %>%
  chisq.test(x = .$n, p = .$benford_percent, y = NULL)


data4benfords::benford %>%
  filter(data == "waitlist", country == "Spain") %>%
  chisq.test(x = .$n, p = .$benford_percent, y = NULL)

# not significant
data4benfords::benford %>%
  filter(data == "elections", country == "Iran") %>%
  chisq.test(x = .$n, p = .$benford_percent, y = NULL)

data4benfords::benford %>%
  filter(data == "elections", country == "Iran") %>%
  select(n) %>%
  clipr::write_clip()
  
data4benfords::benford %>%
  filter(data == "elections", country == "Iran") %>%
  select(benford_percent) %>%
  clipr::write_clip()

data4benfords::benford_accounting %>%
  filter(data == "gm") %>%
  select(n) %>%
  clipr::write_clip()

# not significant
data4benfords::benford %>%
  filter(data == "elections", country == "US") %>%
  chisq.test(x = .$n, p = .$benford_percent, y = NULL)

data4benfords::benford %>%
  filter(data == "cities", country == "US") %>%
  select(n) %>%
  clipr::write_clip()
  
  


### Last Digit Test ###

data4benfords::last_digit %>%
  filter(data == "cities", country == "US") %>%
  chisq.test(x = .$n, p = rep(.1, 10), y = NULL)

data4benfords::last_digit %>%
  filter(data == "waitlist", country == "Spain") %>%
  chisq.test(x = .$n, p = rep(.1, 10), y = NULL)

data4benfords::last_digit %>%
  filter(data == "waitlist", country == "Finland") %>%
  chisq.test(x = .$n, p = rep(.1, 10), y = NULL)

(dat_random <- tibble(number = sample(10000000, 100000, replace = TRUE)) %>%
  separate(number, into = c("junk", "last"), sep = -1, remove = FALSE) %>%
  separate(number, into = "first", sep = 1, remove = FALSE) %>%
  select(-junk) %>%
  count(last) %>%
  mutate(percent = n/sum(n)))

chisq.test(x = pull(dat_random, n), p = rep(.10, 10), y = NULL)



## Random numbers distribution
## 


(dat_random <- tibble(number = sample(10000000, 100000, replace = TRUE)) %>%
    separate(number, into = c("junk", "last"), sep = -1, remove = FALSE) %>%
    separate(number, into = "first", sep = 1, remove = FALSE) %>%
    select(-junk) %>%
    count(first) %>%
    mutate(percent = n/sum(n)))

chisq.test(x = pull(dat_random, n), p = rep(1/9, 9), y = NULL)
