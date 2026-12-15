# ГАЗПРОМНЕФТЬ | ЕДИНЫЙ ВОСПРОИЗВОДИМЫЙ АНАЛИЗ
# Источник: «Кейс_Ретейл и маркетинг_Дополнительные данные (1) (1).xlsx»

# install.packages(c('readxl','dplyr','tidyr','readr','ggplot2','lubridate','Matrix','scales','fixest'))
library(readxl)
library(dplyr)
library(tidyr)
library(readr)
library(ggplot2)
library(lubridate)
library(Matrix)

file <- 'data/dataset.xlsx'
out <- 'GPN_R_results'
dir.create(out, showWarnings = FALSE)

# 0. Загрузка

raw <- read_xlsx(file, sheet = 'Данные')
month_values <- raw[[4]]
if (inherits(month_values, 'Date') || inherits(month_values, 'POSIXt')) {
  parsed_month <- as.Date(month_values)
} else {
  parsed_month <- as.Date(as.numeric(month_values), origin = '1899-12-30')
}

q <- tibble(
  client = as.character(raw[[1]]),
  station = as.character(raw[[2]]),
  fuel = as.character(raw[[3]]),
  month = parsed_month,
  volume = as.numeric(raw[[5]]),
  price_own = as.numeric(raw[[6]]),
  price_comp = as.numeric(raw[[7]]),
  gap_original = as.numeric(raw[[8]]),
  region = as.character(raw[[15]]),
  density_source = as.numeric(raw[[16]])
) %>%
  mutate(
    valid_price = !is.na(price_own) & price_own > 0 &
                  !is.na(price_comp) & price_comp > 0,
    gap = if_else(valid_price, price_own - price_comp, NA_real_),
    purchase = case_when(
      is.na(volume) ~ NA_integer_,
      volume > 0 ~ 1L,
      TRUE ~ 0L
    ),
    month_lbl = format(month, '%Y-%m'),
    month_seq = year(month) * 12L + lubridate::month(month)
  ) %>%
  arrange(client, month)

stopifnot(all(!is.na(q$month)))
stopifnot(all(is.na(q$volume) | q$volume >= 0))

# Справочники
st_raw <- read_xlsx(file, sheet = 'Информация об АЗС')
st <- tibble(
  station = as.character(st_raw[[1]]),
  station_type = as.character(st_raw[[2]]),
  management = as.character(st_raw[[3]]),
  station_format = as.character(st_raw[[4]]),
  hours = as.character(st_raw[[5]]),
  division = as.character(st_raw[[6]]),
  location_segment = as.character(st_raw[[7]])
)

crm_raw <- read_xlsx(file, sheet = 'Информация о клиентах')
crm <- tibble(
  client = as.character(crm_raw[[1]]),
  first_purchase_raw = as.character(crm_raw[[2]]),
  email_ok = as.character(crm_raw[[3]]) == 'Y',
  sms_ok = as.character(crm_raw[[4]]) == 'Y',
  app = as.character(crm_raw[[5]]) == 'Y',
  bonus_status = as.character(crm_raw[[6]]),
  push_ok = as.character(crm_raw[[7]]) == 'Y'
) %>% mutate(can_push = app & push_ok,
             reachable = email_ok | sms_ok | can_push)

nf_raw <- read_xlsx(file, sheet = 'Покупки сопутствующих товаров')
nf <- tibble(
  client = as.character(nf_raw[[1]]),
  nonfuel_active_months = as.numeric(nf_raw[[2]]),
  nonfuel_receipts = as.numeric(nf_raw[[3]]),
  nonfuel_gross_rub = as.numeric(nf_raw[[4]]),
  nonfuel_net_rub = as.numeric(nf_raw[[5]])
)

margin_raw <- read_xlsx(file, sheet = 'Маржа')
margin <- tibble(
  fuel = as.character(margin_raw[[1]]),
  region = as.character(margin_raw[[2]]),
  margin_rub_per_t = as.numeric(margin_raw[[3]]),
  opex_rub_per_t = as.numeric(margin_raw[[4]])
)

rho_raw <- read_xlsx(file, sheet = 'Плотность')
rho <- tibble(fuel = as.character(rho_raw[[1]]),
              density_kg_per_l = as.numeric(rho_raw[[2]]))

q <- q %>%
  left_join(st, by = 'station') %>%
  left_join(margin, by = c('fuel', 'region')) %>%
  left_join(rho, by = 'fuel') %>%
  mutate(
    fuel_contribution_rub = volume * density_kg_per_l / 1000 *
                            (margin_rub_per_t - opex_rub_per_t)
  )


# 1. Анализ качества данных

quality <- tibble(
  metric = c('Наблюдений', 'Клиентов', 'Месяцев', 'Нулевых объёмов',
    'Непригодных цен', 'Несовпадений gap с own-comp',
    'Нет АЗС в справочнике', 'Нет маржи/OPEX', 'Нет плотности',
    'Клиентов с неполной историей (не 9 месяцев)',
    'Клиентов с несколькими основными АЗС',
    'Клиентов с несколькими видами топлива'),
  value = c(nrow(q), n_distinct(q$client), n_distinct(q$month),
    sum(q$volume == 0, na.rm = TRUE),
    sum(!q$valid_price),
    sum(q$valid_price & abs(q$gap_original - q$gap) > 1e-3, na.rm = TRUE),
    sum(is.na(q$station_type)),
    sum(is.na(q$margin_rub_per_t) | is.na(q$opex_rub_per_t)),
    sum(is.na(q$density_kg_per_l)),
    q %>% count(client) %>% filter(n != 9L) %>% nrow(),
    q %>% distinct(client, station) %>% count(client) %>% filter(n > 1) %>% nrow(),
    q %>% distinct(client, fuel) %>% count(client) %>% filter(n > 1) %>% nrow())
)
write_csv(quality, file.path(out, '00_quality.csv'))


# 2. Динамика

monthly <- q %>% group_by(month_lbl) %>%
  summarise(
    n = n(), active = sum(purchase == 1, na.rm = TRUE),
    zero = sum(purchase == 0, na.rm = TRUE),
    share_zero = zero / n,
    liters = sum(volume, na.rm = TRUE),
    avg_liters = mean(volume, na.rm = TRUE),
    price_valid_n = sum(valid_price),
    price_invalid_n = sum(!valid_price),
    price_own = mean(price_own[valid_price]),
    price_comp = mean(price_comp[valid_price]),
    gap = mean(gap, na.rm = TRUE),
    share_unfavorable = mean(gap > 0, na.rm = TRUE),
    fuel_contribution_rub = sum(fuel_contribution_rub, na.rm = TRUE),
    .groups = 'drop'
  )
write_csv(monthly, file.path(out, '01_monthly.csv'))


# 3. Переходы: 1->0 означает отсутствие покупок у нас

q <- q %>% group_by(client) %>% arrange(month, .by_group = TRUE) %>%
  mutate(
    prev_purchase = lag(purchase),
    prev_month_seq = lag(month_seq),
    is_next_month = !is.na(prev_month_seq) & month_seq == prev_month_seq + 1L,
    exit = case_when(
      is_next_month & prev_purchase == 1L & purchase == 0L ~ 1L,
      is_next_month & prev_purchase == 1L & purchase == 1L ~ 0L,
      TRUE ~ NA_integer_
    ),
    return_event = case_when(
      is_next_month & prev_purchase == 0L & purchase == 1L ~ 1L,
      is_next_month & prev_purchase == 0L & purchase == 0L ~ 0L,
      TRUE ~ NA_integer_
    )
  ) %>% ungroup()

monthly_events <- q %>% filter(valid_price) %>% group_by(month_lbl) %>%
  summarise(
    risk_n = sum(!is.na(exit)),
    exits = sum(exit == 1L, na.rm = TRUE),
    exit_rate = if_else(risk_n > 0, exits/risk_n, NA_real_),
    prev_nonbuyers = sum(!is.na(return_event)),
    returns = sum(return_event == 1L, na.rm = TRUE),
    return_rate = if_else(prev_nonbuyers > 0, returns/prev_nonbuyers, NA_real_),
    .groups = 'drop'
  )
write_csv(monthly_events, file.path(out, '02_transitions_by_month.csv'))


# 4. Риск ухода по ценовым интервалам

risk <- q %>% filter(!is.na(exit), valid_price) %>%
  mutate(gap_band = cut(gap,
    breaks = c(-Inf, -1, -0.5, 0, 0.5, 1, 2, Inf),
    labels = c('<=-1', '(-1,-0.5]', '(-0.5,0]', '(0,0.5]',
               '(0.5,1]', '(1,2]', '>2'), include.lowest = TRUE))

hazard_bands <- risk %>% group_by(gap_band, .drop = FALSE) %>%
  summarise(at_risk = n(), exits = sum(exit),
    exit_rate = mean(exit), mean_gap = mean(gap), .groups = 'drop')
write_csv(hazard_bands, file.path(out, '03_price_gap_exit_bands.csv'))

risk_monthly <- risk %>%
  mutate(price_state = if_else(gap > 0, 'невыгодно', 'выгодно/равно')) %>%
  group_by(month_lbl, price_state) %>%
  summarise(at_risk = n(), exits = sum(exit),
            exit_rate = mean(exit), .groups = 'drop')
write_csv(risk_monthly, file.path(out, '08_exit_by_month_price.csv'))


# 5. Разрезы региона, вида топлива и типа АЗС

region_table <- q %>% group_by(region) %>%
  summarise(clients = n_distinct(client), n = n(),
            liters = sum(volume), share_zero = mean(purchase == 0),
            share_unfavorable = mean(gap > 0, na.rm = TRUE),
            avg_gap = mean(gap, na.rm = TRUE), .groups = 'drop') %>%
  arrange(desc(liters))
write_csv(region_table, file.path(out, '04_regions.csv'))

fuel_table <- q %>% group_by(fuel) %>%
  summarise(clients = n_distinct(client), n = n(), liters = sum(volume),
            share_zero = mean(purchase == 0),
            avg_gap = mean(gap, na.rm = TRUE), .groups = 'drop')
write_csv(fuel_table, file.path(out, '05_fuel.csv'))

station_table <- q %>% group_by(station_type) %>%
  summarise(clients = n_distinct(client), n = n(), liters = sum(volume),
            share_zero = mean(purchase == 0), .groups = 'drop')
write_csv(station_table, file.path(out, '06_station_types.csv'))


# 6. Клиентские характеристики, контакты, прибыльность, сопутствующие продажи

clients <- q %>% group_by(client) %>%
  summarise(liters = sum(volume, na.rm = TRUE),
            contribution = sum(fuel_contribution_rub, na.rm = TRUE),
            active_months = sum(purchase == 1, na.rm = TRUE),
            zero_months = sum(purchase == 0, na.rm = TRUE),
            had_exit = any(exit == 1, na.rm = TRUE),
            had_return = any(return_event == 1, na.rm = TRUE),
            price_good_months = sum(valid_price & gap <= 0),
            price_bad_months = sum(valid_price & gap > 0),
            .groups = 'drop') %>%
  left_join(crm, by = 'client') %>% left_join(nf, by = 'client')

client_economics <- tibble(
  indicator = c('Суммарный объём, л', 'Средний объём клиента, л за 9 мес.',
                'Медианный объём клиента, л за 9 мес.',
                'Суммарный топливный вклад, руб.',
                'Медианный топливный вклад, руб.',
                'Доля вклада топ 10% клиентов',
                'Выручка СТиУ нетто с НДС, руб.'),
  value = c(sum(clients$liters), mean(clients$liters), median(clients$liters),
      sum(clients$contribution), median(clients$contribution),
      sum(sort(clients$contribution, decreasing = TRUE)[seq_len(round(nrow(clients) * 0.1))]) / sum(clients$contribution),
      sum(clients$nonfuel_net_rub, na.rm = TRUE))
)
write_csv(client_economics, file.path(out, '07_client_economics.csv'))

marketing_coverage <- clients %>% summarise(
  all_clients = n(), crm_matched = sum(!is.na(bonus_status)),
  reachable = sum(reachable, na.rm = TRUE),
  sms_eligible = sum(sms_ok, na.rm = TRUE),
  push_eligible = sum(can_push, na.rm = TRUE),
  nonfuel_buyers = sum(!is.na(nonfuel_net_rub)),
  had_any_zero = sum(zero_months > 0),
  all_months_active = sum(zero_months == 0),
  had_exit = sum(had_exit), had_return = sum(had_return),
  price_both_regimes = sum(price_good_months > 0 & price_bad_months > 0),
  price_only_unfavorable = sum(price_good_months == 0 & price_bad_months > 0),
  price_only_favorable = sum(price_good_months > 0 & price_bad_months == 0)
)
write_csv(marketing_coverage, file.path(out, '10_marketing_coverage.csv'))


# 7. Графики

p1 <- ggplot(monthly, aes(month_lbl, liters / 1e6, group=1)) +
  geom_line() + geom_point() + labs(title='Динамика объёма заправок',
    x='Месяц', y='Млн литров') + theme_minimal()
ggsave(file.path(out, 'chart_01_volume.png'), p1, width=9, height=4.7, dpi=160)

price_long <- monthly %>% select(month_lbl, price_own, price_comp) %>%
  pivot_longer(-month_lbl, names_to='price', values_to='rub_l')
p2 <- ggplot(price_long, aes(month_lbl, rub_l, group=price, color=price)) +
  geom_line() + geom_point() + labs(title='Средние цены на АЗС и у конкурентов',
    x='Месяц', y='Руб./л', color='') + theme_minimal()
ggsave(file.path(out, 'chart_02_prices.png'), p2, width=9, height=4.7, dpi=160)

p3 <- ggplot(monthly, aes(month_lbl, share_zero * 100, group=1)) +
  geom_line() + geom_point() + labs(title='Доля клиентских месяцев без покупок',
     x='Месяц', y='Проценты') + theme_minimal()
ggsave(file.path(out, 'chart_03_zero.png'), p3, width=9, height=4.7, dpi=160)

p4 <- ggplot(hazard_bands, aes(gap_band, exit_rate * 100)) +
  geom_col() + labs(title='Частота ухода по ценовым интервалам',
    x='Разница цен, руб./л', y='Проценты месяцев риска') + theme_minimal()
ggsave(file.path(out, 'chart_04_exit_by_gap.png'), p4, width=9, height=4.7, dpi=160)


# 8. Контроль важных фактов перед выбором сегментации

cat('\n=== КАЧЕСТВО ===\n');print(quality, n=Inf)
cat('\n=== ДИНАМИКА ===\n');print(monthly, n=Inf)
cat('\n=== ПЕРЕКЛЮЧЕНИЯ ===\n');print(monthly_events, n=Inf)
cat('\n=== ЦЕНА × УХОД ===\n');print(hazard_bands, n=Inf)
cat('\n=== ОХВАТ ===\n');print(marketing_coverage)
cat('\nЭтап EDA завершён. Дальше: модель и экономика.\n')


# 9. Диагностические показатели для предварительных гипотез

client_price_compare <- q %>% filter(valid_price) %>% group_by(client) %>%
  summarise(
    n_good=sum(gap<=0), n_bad=sum(gap>0),
    avg_liters_good=if (any(gap<=0)) mean(volume[gap<=0]) else NA_real_,
    avg_liters_bad=if (any(gap>0)) mean(volume[gap>0]) else NA_real_,
    difference_bad_minus_good=avg_liters_bad-avg_liters_good,
    relative_difference_pct=if_else(is.finite(avg_liters_good) & avg_liters_good>0,
                        100*(avg_liters_bad-avg_liters_good)/avg_liters_good,
                        NA_real_),
    .groups="drop")
write_csv(client_price_compare,file.path(out,"09_client_price_regime_volume.csv"))
client_month_change <- q %>% group_by(client) %>% arrange(month,.by_group=TRUE) %>%
  mutate(delta_liters=volume-lag(volume),
         delta_gap=gap-lag(gap),
         relative_liters_change_pct=if_else(lag(volume)>0,
                            100*delta_liters/lag(volume),NA_real_)) %>%
  ungroup() %>% select(client,month,volume,gap,delta_liters,delta_gap,
                      relative_liters_change_pct)
write_csv(client_month_change,file.path(out,"09b_client_month_changes.csv"))
regime_summary <- client_price_compare %>%
  summarise(clients_with_both=sum(n_good>0 & n_bad>0),
            mean_volume_difference_both=mean(difference_bad_minus_good,na.rm=TRUE),
            median_volume_difference_both=median(difference_bad_minus_good,na.rm=TRUE),
            mean_relative_pct_both=mean(relative_difference_pct,na.rm=TRUE))
write_csv(regime_summary,file.path(out,"09c_regime_summary.csv"))

if (requireNamespace("fixest",quietly=TRUE)) {
  fe_volume <- fixest::feols(volume ~ gap | client + month,
     data=q %>% filter(valid_price),vcov=~station)
  capture.output(summary(fe_volume),file=file.path(out,"09d_panel_volume_FE.txt"))
}


# ЭТАП 2. ЦЕНOВАЯ ЧУВСТВИТЕЛЬНОСТЬ: ЛОГИСТИЧЕСКАЯ МОДЕЛЬ + EB

RUN_ROLLING_VALIDATION <- TRUE
SIGMA_INTERCEPT <- 0.8
SIGMA_SLOPE <- 0.38
SIGMA_SLOPE_ALTERNATIVES <- c(0.15, 0.7)
REGULARIZATION_C <- 0.6

streak_run <- function(x) {
  out <- integer(length(x)); run <- 0L
  for (k in seq_along(x)) {
    run <- if (isTRUE(x[k] == 1L)) run + 1L else 0L
    out[k] <- run
  }
  out
}
q <- q %>% group_by(client) %>% arrange(month, .by_group=TRUE) %>%
  mutate(previous_volume=lag(volume),
         previous_streak=lag(streak_run(purchase)),
         previous_active_share=lag(cummean(purchase == 1L))) %>% ungroup()

risk <- q %>% filter(!is.na(exit),valid_price,
                     is.finite(previous_volume),previous_volume>0) %>%
  mutate(log_previous_volume=log1p(previous_volume),
         previous_streak=coalesce(as.numeric(previous_streak),0),
         previous_active_share=coalesce(previous_active_share,0))
if (!"bonus_status" %in% names(q)) {
  q <- q %>% left_join(crm %>% select(client,bonus_status),by="client")
}
if (!"bonus_status" %in% names(risk)) {
  risk <- risk %>% left_join(crm %>% select(client,bonus_status),by="client")
}
risk <- risk %>% mutate(bonus_status=coalesce(as.character(bonus_status),"Неизвестно"))

risk <- risk %>% mutate(
  prev_norm=(log_previous_volume-mean(log_previous_volume)) /
    sqrt(mean((log_previous_volume-mean(log_previous_volume))^2)),
  streak_norm=(previous_streak-3)/3,
  active_share_norm=(previous_active_share-0.85)/0.15,
  month_factor=format(month,"%Y-%m")
)

make_dummies <- function(x) {
  x <- as.character(x); x[is.na(x)] <- "Неизвестно"
  levels <- sort(unique(x))
  sparseMatrix(i=seq_along(x), j=match(x,levels), x=rep(1,length(x)),
               dims=c(length(x),length(levels)),
               dimnames=list(NULL,levels))
}
M <- nrow(risk)
Dmonth <- make_dummies(risk$month_factor)
Dfuel <- make_dummies(risk$fuel)
Dregion <- make_dummies(risk$region)
Dloyal <- make_dummies(risk$bonus_status)
Dstation <- make_dummies(risk$station)
B <- cbind(Matrix(cbind(rep(1,M),risk$prev_norm,risk$streak_norm,
                        risk$active_share_norm),sparse=TRUE),
           Dmonth,Dfuel,Dregion,Dloyal,Dstation)
S <- cbind(Matrix(matrix(rep(1,M),ncol=1),sparse=TRUE),
           Dfuel,Dregion,Dloyal,
           Matrix(matrix(risk$prev_norm,ncol=1),sparse=TRUE))
Sgap <- as(S,"dgCMatrix")
Sgap@x <- Sgap@x * risk$gap[Sgap@i+1L]
X <- as(cbind(B,Sgap),"dgCMatrix")
B <- as(B,"dgCMatrix"); S <- as(S,"dgCMatrix")
y <- as.numeric(risk$exit)

fit_L2_logit <- function(x, y, rows=rep(TRUE,length(y)), C=0.6,
                         maxit=300) {
  xx <- x[rows,,drop=FALSE]; yy <- y[rows]
  K <- ncol(xx)
  obj <- function(z) {
    eta <- as.vector(z[1]+xx%*%z[-1])
    sum(pmax(eta,0)+log1p(exp(-abs(eta)))-yy*eta) +
      sum(z[-1]^2)/(2*C)
  }
  gr <- function(z) {
    eta <- as.vector(z[1]+xx%*%z[-1])
    p <- plogis(eta); r <- p-yy
    c(sum(r),as.vector(crossprod(xx,r))+z[-1]/C)
  }
  z0 <- c(qlogis(min(.999,max(.001,mean(yy)))),rep(0,K))
  fit <- optim(z0,obj,gr,method="L-BFGS-B",
               control=list(maxit=maxit,factr=5e7,pgtol=1e-5))
  list(intercept=fit$par[1],beta=fit$par[-1],convergence=fit$convergence,
       objective=fit$value,iterations=fit$counts[["function"]])
}
link <- function(mod, x) as.vector(mod$intercept+x%*%mod$beta)
auc <- function(y,p) {
  if (length(unique(y))!=2) return(NA_real_)
  r <- rank(p,ties.method="average")
  n1 <- sum(y==1); n0 <- sum(y==0)
  (sum(r[y==1])-n1*(n1+1)/2)/(n1*n0)
}
validate <- function(yr,pr) tibble(n=length(yr),actual=mean(yr),
  predicted=mean(pr),AUC=auc(yr,pr),
  Brier=mean((yr-pr)^2),
  LogLoss=-mean(yr*log(pmax(pr,1e-12))+
                (1-yr)*log(pmax(1-pr,1e-12))))

last_month <- max(risk$month)
train <- risk$month<last_month
price_cv <- fit_L2_logit(X,y,train,REGULARIZATION_C,maxit=260)
base_cv <- fit_L2_logit(B,y,train,REGULARIZATION_C,maxit=260)
validation <- bind_rows(
  validate(y[!train],plogis(link(price_cv,X[!train,,drop=FALSE]))) %>%
    mutate(model="С относительной ценой"),
  validate(y[!train],plogis(link(base_cv,B[!train,,drop=FALSE]))) %>%
    mutate(model="Без цены"))
write_csv(validation,file.path(out,"11_holdout_comparison.csv"))
print(validation)

# Расширенная поквартальная/помесячная проверка: train <= t-1,
# test = t; используется новая оценка коэффициентов на каждом шаге.
if (RUN_ROLLING_VALIDATION) {
  check_months <- tail(sort(unique(risk$month)),3)
  rolling <- lapply(check_months,function(mo) {
    train <- risk$month<mo; test <- risk$month==mo
    pp <- fit_L2_logit(X,y,train,REGULARIZATION_C,260)
    pn <- fit_L2_logit(B,y,train,REGULARIZATION_C,260)
    bind_rows(
      validate(y[test],plogis(link(pp,X[test,,drop=FALSE]))) %>%
        mutate(model="С ценой"),
      validate(y[test],plogis(link(pn,B[test,,drop=FALSE]))) %>%
        mutate(model="Без цены")) %>% mutate(month=format(mo,"%Y-%m"))
  }) %>% bind_rows()
  write_csv(rolling,file.path(out,"12_rolling_validation.csv"))
  print(rolling)
}

# Окончательная оценка общей модели на всех 9 месяцах
fit <- fit_L2_logit(X,y,rep(TRUE,M),REGULARIZATION_C,maxit=300)
NB <- ncol(B)
base_eta <- as.vector(fit$intercept+B%*%fit$beta[seq_len(NB)])
pooled_slope <- as.vector(S%*%fit$beta[(NB+1):length(fit$beta)])
eta <- base_eta+risk$gap*pooled_slope

profiles <- clients %>% left_join(q %>% distinct(client,station,fuel,region),by="client") %>%
  mutate(client=as.character(client)) %>%
  arrange(as.numeric(client)) %>%
  mutate(nonfuel_net_rub=coalesce(nonfuel_net_rub,0),
         bonus_status=coalesce(as.character(bonus_status),"Неизвестно"),
         can_push=coalesce(can_push,FALSE),
         reachable=coalesce(reachable,FALSE),
         sms_ok=coalesce(sms_ok,FALSE))
N <- nrow(profiles)
idx <- match(risk$client,profiles$client)
stopifnot(!anyNA(idx))
sum_group <- function(v) {
  a <- rowsum(as.numeric(v),idx,reorder=TRUE)
  out <- numeric(N)
  out[as.integer(rownames(a))] <- as.vector(a[,1])
  out
}
counts <- tabulate(idx,nbins=N)
mean_gap <- sum_group(risk$gap)/pmax(1,counts)
xdev <- risk$gap-mean_gap[idx]

EB <- function(siga=0.8,sigb=0.38) {
  ua <- numeric(N); ub <- numeric(N)
  pa <- 1/siga^2; pb <- 1/sigb^2
  for (k in 1:12) {
    pp <- plogis(eta+ua[idx]+ub[idx]*xdev)
    residual <- pp-y;w <- pp*(1-pp)
    ga <- sum_group(residual)+pa*ua
    gb <- sum_group(residual*xdev)+pb*ub
    haa <- sum_group(w)+pa
    hab <- sum_group(w*xdev)
    hbb <- sum_group(w*xdev*xdev)+pb
    det <- haa*hbb-hab^2
    da <- (ga*hbb-gb*hab)/det
    db <- (gb*haa-ga*hab)/det
    ua <- ua-pmax(-1,pmin(1,da))
    ub <- ub-pmax(-0.6,pmin(0.6,db))
    if (max(abs(da),abs(db))<1e-5) break
  }
  list(a=ua,b=ub,sd_b=sqrt(haa/det))
}

get_scores <- function(eb) {
  z0 <- base_eta+eb$a[idx]-eb$b[idx]*mean_gap[idx]
  p0 <- plogis(z0)
  p05 <- plogis(z0+0.5*(pooled_slope+eb$b[idx]))
  out <- tibble(
    p_exit_equal=sum_group(p0)/pmax(counts,1),
    p_exit_plus050=sum_group(p05)/pmax(counts,1),
    sensitivity_pp=100*sum_group(p05-p0)/pmax(counts,1),
    n_risk=counts
  )
  no_risk <- which(counts==0)
  if (length(no_risk)>0) {
    fuel_region <- profiles %>% transmute(key=paste(fuel,region,sep="__"))
    for (ii in no_risk) {
      peer <- which(fuel_region$key==fuel_region$key[ii] & counts>0)
      if (length(peer)==0) peer <- which(counts>0)
      out$p_exit_equal[ii] <- median(out$p_exit_equal[peer])
      out$p_exit_plus050[ii] <- median(out$p_exit_plus050[peer])
      out$sensitivity_pp[ii] <- median(out$sensitivity_pp[peer])
    }
  }
  out
}
base_eb <- EB(SIGMA_INTERCEPT,SIGMA_SLOPE)
scores <- get_scores(base_eb)
margin_cut <- median(profiles$contribution,na.rm=TRUE)
sensitivity_cut <- as.numeric(quantile(scores$sensitivity_pp,0.70,na.rm=TRUE))

profiles <- bind_cols(profiles, scores) %>%
  mutate(margin_group=if_else(contribution>=margin_cut,"High","Low"),
         sensitivity_group=if_else(sensitivity_pp>=sensitivity_cut &
                                     sensitivity_pp>0,"High","Low"),
         segment_code=case_when(
           margin_group=="High" & sensitivity_group=="High" ~ "A",
           margin_group=="High" & sensitivity_group=="Low"  ~ "B",
           margin_group=="Low"  & sensitivity_group=="High" ~ "C",
           TRUE ~ "D"),
         confidence=if_else(n_risk>=5 & price_good_months>=2 &
             price_bad_months>=2, "higher", "limited"))
# Дополнительный фильтр для высокой уверенности: SD цены >=0.4 руб.
price_sd <- q %>% group_by(client) %>%
  summarise(sd_gap=sqrt(mean((gap[!is.na(gap)]-
                             mean(gap[!is.na(gap)]))^2)),.groups="drop")
profiles <- profiles %>% left_join(price_sd,by="client") %>%
  mutate(confidence=if_else(confidence=="higher" & is.finite(sd_gap) &
                            sd_gap>=0.4,"higher","limited"))

segment_summary <- profiles %>% group_by(segment_code) %>%
  summarise(clients=n(),share_clients=clients/N,
    contribution_rub=sum(contribution,na.rm=TRUE),
    mean_sensitivity_pp=mean(sensitivity_pp),
    mean_risk_equal=mean(p_exit_equal),
    mean_risk_plus050=mean(p_exit_plus050),
    contact_n=sum(reachable),push_n=sum(can_push),
    higher_confidence_n=sum(confidence=="higher"),
    .groups="drop") %>% mutate(share_contribution=contribution_rub/
                                     sum(contribution_rub))
write_csv(profiles,file.path(out,"13_clients_segmented.csv"))
write_csv(segment_summary,file.path(out,"14_segments_summary.csv"))
print(segment_summary)

robustness <- tibble(client=profiles$client, segment_base=profiles$segment_code)
for (sb in SIGMA_SLOPE_ALTERNATIVES) {
  alt <- get_scores(EB(SIGMA_INTERCEPT,sb))$sensitivity_pp
  cut_alt <- as.numeric(quantile(alt,0.70,na.rm=TRUE))
  hi <- alt>=cut_alt & alt>0
  code <- if_else(profiles$margin_group=="High",
                  if_else(hi,"A","B"), if_else(hi,"C","D"))
  robustness[[paste0("segment_sigma_",gsub("\\.","_",as.character(sb)))]] <- code
}
robustness <- robustness %>% mutate(stable_A=segment_base=="A" &
             segment_sigma_0_15=="A" & segment_sigma_0_7=="A")
write_csv(robustness,file.path(out,"15_sensitivity_robustness.csv"))
cat("Стабильный A во всех трёх настройках:",sum(robustness$stable_A),"\n")

quintile <- profiles %>% mutate(quintile=ntile(sensitivity_pp,5)) %>%
  select(client,quintile,sensitivity_pp)
quintile_check <- risk %>% select(client,exit) %>%
  left_join(quintile,by="client") %>% group_by(quintile) %>%
  summarise(months_at_risk=n(), exits=sum(exit),
            observed_exit_rate=mean(exit),.groups="drop")
write_csv(quintile_check,file.path(out,"16_score_quintiles.csv"))

seg_label <- c(A="A: ценные/чувств.",B="B: ценные/устойчив.",
               C="C: менее ценные/чувств.",D="D: менее ценные/устойчив.")
g5 <- profiles %>% mutate(segment=factor(segment_code,levels=c("A","B","C","D"))) %>%
  ggplot(aes(contribution,sensitivity_pp,color=segment)) +
  geom_point(alpha=.20,size=.5) +
  geom_vline(xintercept=margin_cut,linetype=2) +
  geom_hline(yintercept=sensitivity_cut,linetype=2) +
  scale_x_continuous(labels=scales::label_number(big.mark=" ")) +
  coord_cartesian(xlim=c(0,quantile(profiles$contribution,.97)),
                  ylim=c(quantile(profiles$sensitivity_pp,.02),
                         quantile(profiles$sensitivity_pp,.98))) +
  labs(title="Сегментация: вклад и ценовая чувствительность",
       x="Маржинальный вклад за 9 мес., руб.",
       y="Δ риска ухода при +0.50 руб., п.п.") + theme_minimal()
ggsave(file.path(out,"chart_05_segments.png"),g5,width=9,height=5,dpi=170)


# ЭТАП 3. МАРКЕТИНГ: КОГОРТЫ ПИЛОТА И УСЛОВНАЯ ЭКОНОМИКА

last_two <- tail(sort(unique(q$month)),2)
prev <- q %>% filter(month==last_two[1]) %>%
  select(client,prior_purchase=purchase,prior_gap=gap,
         prior_own=price_own,prior_comp=price_comp)
cur <- q %>% filter(month==last_two[2]) %>%
  select(client,current_purchase=purchase,current_gap=gap,
         current_own=price_own,current_comp=price_comp)
active_history <- profiles %>% mutate(
  cm_active_month=if_else(active_months>0,contribution/active_months,0))
selected <- active_history %>%
  left_join(prev,by="client") %>% left_join(cur,by="client") %>%
  mutate(valid_pair=is.finite(prior_own) & prior_own>0 &
           is.finite(prior_comp) & prior_comp>0 &
           is.finite(current_own) & current_own>0 &
           is.finite(current_comp) & current_comp>0,
         eligible=can_push & valid_pair & case_when(
           segment_code=="A" ~ prior_purchase==1L & current_gap>0,
           segment_code=="B" ~ prior_purchase==1L,
           segment_code=="C" ~ prior_purchase==0L &
                                  (prior_gap-current_gap)>=0.5,
           segment_code=="D" ~ prior_purchase==1L & nonfuel_net_rub==0,
           TRUE ~ FALSE)) %>% filter(eligible)
cohorts <- selected %>% group_by(segment_code) %>%
  summarise(N=n(),p_buy=mean(current_purchase),
            CM_active=mean(cm_active_month),
            n_high_confidence=sum(confidence=="higher"),
            .groups="drop")
stopifnot(all(c("A","B","C","D") %in% cohorts$segment_code))
write_csv(cohorts,file.path(out,"17_pilot_cohorts.csv"))
write_csv(selected,file.path(out,"18_pilot_clients.csv"))

c_strict <- selected %>% filter(segment_code=="C",prior_gap>0,current_gap<=0)
cat("C: число с реальным восстановлением выгодного положения:",nrow(c_strict),"\n")

nf_d <- profiles %>% filter(segment_code=="D") %>%
  summarise(nonfuel_receipts=sum(nonfuel_receipts,na.rm=TRUE),
            nonfuel_net=sum(nonfuel_net_rub,na.rm=TRUE))
avg_nonfuel_receipt <- nf_d$nonfuel_net / nf_d$nonfuel_receipts

bonus_A <- 25.0            # руб. за состоявшуюся заправку
perk_B <- 2.0              # руб. на адресата B
cost_push <- .20           # условная тех. стоимость контакта (не тариф ГПН)
cost_sms <- 10.0           # стоимость смс
nonfuel_CM_share <- .25    # условная маржинальность нетопливных товаров
fixed_cost <- c(A=0,B=0,C=0,D=0) # неизвестные расходы внедрения = 0 для сценария

uplifts <- tribble(
  ~scenario,~A,~B,~C,~D,
  "Осторожный", .005, .0005, .005, .02,
  "Базовый", .015, .002, .015, .05,
  "Оптимистичный", .03, .005, .03, .10
) %>% pivot_longer(cols=A:D,names_to="segment_code",values_to="uplift")

economics <- cohorts %>% crossing(scenario=unique(uplifts$scenario)) %>%
  left_join(uplifts,by=c("scenario","segment_code")) %>%
  mutate(
    extra_events=if_else(segment_code=="D",N*p_buy*uplift,N*uplift),
    CM_per_extra_event=if_else(segment_code=="D",
               avg_nonfuel_receipt*nonfuel_CM_share,CM_active),
    extra_CM=extra_events*CM_per_extra_event,
    incentive_cost=case_when(
      segment_code=="A" ~ N*(p_buy+uplift)*bonus_A,
      segment_code=="B" ~ N*perk_B,
      TRUE ~ 0),
    communication_cost=N*cost_push,
    implementation_cost=fixed_cost[segment_code],
    net_effect=extra_CM-incentive_cost-communication_cost-implementation_cost,
    break_even_uplift=case_when(
      segment_code=="A" ~ (p_buy*bonus_A+cost_push+
                                implementation_cost/N)/(CM_active-bonus_A),
      segment_code=="B" ~ (perk_B+cost_push+
                                implementation_cost/N)/CM_active,
      segment_code=="C" ~ (cost_push+
                                implementation_cost/N)/CM_active,
      segment_code=="D" ~ (cost_push+
                                implementation_cost/N)/(p_buy*CM_per_extra_event)),
    ROMI=net_effect/(incentive_cost+communication_cost+implementation_cost)
  ) %>% arrange(factor(scenario,levels=c("Осторожный","Базовый","Оптимистичный")),
                segment_code)
scenario_totals <- economics %>% group_by(scenario) %>%
  summarise(extra_CM=sum(extra_CM),incentives=sum(incentive_cost),
            communication=sum(communication_cost),
            implementation=sum(implementation_cost),
            net_effect=sum(net_effect),.groups="drop")
write_csv(economics,file.path(out,"19_scenarios_by_segment.csv"))
write_csv(scenario_totals,file.path(out,"20_total_scenarios.csv"))

power <- cohorts %>% mutate(
  p_event=if_else(segment_code=="D",.20,p_buy),
  n_arm=floor(N/2),
  approximate_MDE_pp=100*(qnorm(.975)+qnorm(.80))*
                 sqrt(2*p_event*(1-p_event)/n_arm))
write_csv(power,file.path(out,"21_AB_power.csv"))

p_econ <- ggplot(economics,aes(scenario,net_effect/1000,fill=segment_code)) +
  geom_col() + labs(title="Сценарный чистый эффект одной месячной волны",
                   x="Сценарий",y="Тысячи руб.",fill="Сегмент") +
  theme_minimal()
ggsave(file.path(out,"chart_06_scenario_economics.png"),p_econ,width=9,height=4.8,dpi=170)

cat("\n--- ПАРАМЕТРЫ СЕГМЕНТАЦИИ ---\n")
cat("Медиана исторического вклада:",round(margin_cut,2),"руб.\n")
cat("70-й процентиль чувствительности:",round(sensitivity_cut,4),"п.п.\n")
cat("\n--- МАРКЕТИНГОВЫЕ КОГОРТЫ ---\n");print(cohorts)
cat("\n--- ЭКОНОМИКА СЦЕНАРИЕВ ---\n");print(scenario_totals)
cat("\n--- ПРИБЛИЖЕННЫЙ MDE ---\n");print(power)
cat("\nПОЛНЫЙ АНАЛИЗ ЗАВЕРШЁН. CSV и графики:",normalizePath(out),"\n")
