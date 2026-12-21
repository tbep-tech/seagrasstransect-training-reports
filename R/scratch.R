library(tidyverse)
library(seagrade)

tmp <- anlz_calibrate(trndat)

yr <- 2020
tv <- anlz_consvar(trndat, yr)
tmp <- anlz_allgrpscr(trndat, yr, tv, raw_diff = TRUE)
