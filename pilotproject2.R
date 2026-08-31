# install.packages('gridExtra')
# install.packages("ggbreak")
library(ggplot2)
library(gridExtra)
library(ggbreak)
library(treemap)

options(scipen = 999) # 지수 표기법 끄기

getwd()
f <- c('부산교통공사_월별_역별_권종별_승하차_정보_20241231.csv')
ds <- read.csv(f, header = T)

ds$year <- as.character(substr(ds$연월, 1, 5))
ds$month <- as.character(substr(ds$연월, 7, 9))
ds$season <- NA
ds$season[ds$month %in% c('3월', '4월', '5월')] <- '봄'
ds$season[ds$month %in% c('6월', '7월', '8월')] <- '여름'
ds$season[ds$month %in% c('9월', '10월', '11월')] <- '가을'
ds$season[ds$month %in% c('12월', '1월', '2월')] <- '겨울'
str(ds)
head(ds, 24)


### 10년간 승하차 인원 증감율
# 역 전체 기준
ds.year.geton  <- aggregate(ds[, '승차'], by = list(year = ds$year), 'sum')
ds.year.getoff <- aggregate(ds[, '하차'], by = list(year = ds$year), 'sum')
ds.year <- aggregate(ds[c('승차', '하차')], by = list(year = ds$year), 'sum')

ds.year$mean <- ((ds.year$승차 + ds.year$하차) / 2) / 10000
ds.year

ggplot(ds.year, aes(x = year, y = mean))+
  geom_line(aes(group = 1), colour = "steelblue")+
  geom_point(aes(colour = factor(year)), size = 6, shape = 19, alpha = 0.5)+
  labs(
    title = '10년간 부산광역시 지하철 승하차 인원 증감율 추이',
    x = '연도',
    y = '인원 (1만 명)',
    caption = '출처: 부산교통공사 공공데이터',
    color = '연도'
  )


# 호선별
ds.line.geton  <- aggregate(ds['승차'], by = list(year = ds$year, line = ds$호선), 'sum')
ds.line.getoff <- aggregate(ds['하차'], by = list(year = ds$year, line = ds$호선), 'sum')
ds.line <- aggregate(ds[c('승차', '하차')], by = list(year = ds$year, line = ds$호선), 'sum')

ds.line$mean <- ((ds.line$승차 + ds.line$하차) / 2) / 10000
ds.line

ggplot(ds.line, aes(x = year, y = mean, group = factor(line), colour = factor(line)))+
  geom_line()+
  geom_point(size = 6, shape = 19, alpha = 0.5)+
  labs(
    title = '10년간 부산광역시 지하철 호선별 승하차 인원 증감 추이',
    x = '연도',
    y = '인원 (1만 명)',
    caption = '출처: 부산교통공사 공공데이터',
    color = '호선'
  )

### 권종별 비중 (원 그래프)
## 어린이, 청소년 비중
# 지하철 전체 연도 통합 어린이, 청소년 비중
ds.ticket <- aggregate(ds[c('승차', '어린이', '청소년')], by = list(year = ds$year), 'sum')
ds.ticket[, 2:4] <- ds.ticket[, 2:4] / 10000
ds.ticket

ticket.vals <- c(NA, NA, NA)
ticket.pers <- c(NA, NA, NA)
names_vec <- c('성인', '어린이', '청소년')
for (i in 1:3) {
  ticket.vals[i] <- mean(ds.ticket[, i + 1])
}

total <- ticket.vals[1]
ticket.vals[1] <- ticket.vals[1] - (ticket.vals[2] + ticket.vals[3])

for(i in 1:3) {
  ticket.pers[i] <- ticket.vals[i] / total * 100
}
ticket.pers <- round(ticket.pers, digits = 2)


pie(ticket.vals, 
    labels = paste0(names_vec, ' (', ticket.pers, '%)'),              
    col = c("#E64B35", "#4DBBD5", "#00A087"),
    border = "white",
    radius = 1,
    main = "2014~2024년 권종 비율")

symbols(0, 0, circles = 0.6, add = TRUE, bg = "white", inches = FALSE) # 가운데 구멍 뚫기 (원 겹쳐 그리기)

# 연도별 어린이, 청소년 비중
ds.ticket$성인 <- ds.ticket[, 2] - (ds.ticket[, 3] + ds.ticket[, 4])
ds.ticket.per <- data.frame(matrix(NA, nrow = 33, ncol = 4))
colnames(ds.ticket.per) <- c('year', '승차', '비율', '권종')
for(i in 0:(nrow(ds.ticket) - 1)) {
  ds.ticket.per$year[(i * 3 + 1):(i * 3 + 3)] <- ds.ticket$year[i + 1]
  ds.ticket.per$승차[(i * 3 + 1):(i * 3 + 3)] <- ds.ticket$승차[i + 1]
  
  ds.ticket.per$비율[i * 3 + 1] <- round(ds.ticket$어린이[i + 1] / ds.ticket$승차[i + 1] * 100, digits = 2)
  ds.ticket.per$비율[i * 3 + 2] <- round(ds.ticket$청소년[i + 1] / ds.ticket$승차[i + 1] * 100, digits = 2)
  ds.ticket.per$비율[i * 3 + 3] <- round(ds.ticket$성인[i + 1] / ds.ticket$승차[i + 1] * 100, digits = 2)
  
  ds.ticket.per$권종[i * 3 + 1] <- '어린이'
  ds.ticket.per$권종[i * 3 + 2] <- '청소년'
  ds.ticket.per$권종[i * 3 + 3] <- '성인'
}
ds.ticket.per

ggplot(ds.ticket.per, aes(x = factor(year), y = 비율, fill = 권종)) +
  geom_col()+
  scale_y_break(c(10, 95), space = 0.3)+              # 중간에 생략
  scale_y_continuous(breaks = c(0, 5, 10, 95, 100))+  # 칸 조정
  labs(title = "2014~2024년 연도별 권종 비율",
       x = "연도", 
       y = "비율(%)")

## 무임승차 비중
# 연도별 무임승차 비중
ds.free.year <- aggregate(ds[c('승차', '무임')], by = list(year = ds$year), 'sum')
ds.free.year[, 2:3] <- ds.free.year[, 2:3] / 10000
ds.free.year$유임 <- ds.free.year$승차 - ds.free.year$무임
ds.free.year

ds.free.year.per <- data.frame(matrix(NA, nrow = 22, ncol = 3))
colnames(ds.free.year.per) <- c('year', '비율', '요금')
for(i in 0:(nrow(ds.free.year) - 1)) {
  ds.free.year.per$year[(i * 2 + 1):(i * 2 + 2)] <- ds.free.year$year[i + 1]
  
  ds.free.year.per$비율[i * 2 + 1] <- round(ds.free.year$무임[i + 1] / ds.free.year$승차[i + 1] * 100, digits = 2)
  ds.free.year.per$비율[i * 2 + 2] <- round(ds.free.year$유임[i + 1] / ds.free.year$승차[i + 1] * 100, digits = 2)
  
  ds.free.year.per$요금[i * 2 + 1] <- '무임'
  ds.free.year.per$요금[i * 2 + 2] <- '지불'
}
ds.free.year.per

ggplot(ds.free.year.per, aes(x = factor(year), y = 비율, fill = 요금)) +
  geom_col()+
  labs(title = '2014~2024년 연도별 무임승차 비율',
       x = '연도', 
       y = '비율(%)')

# 역별 무임승차 인원 (연평균)
ds.free.station <- aggregate(ds[c('승차', '무임')], by = list(station = ds$역명), 'mean')
ds.free.station[, 2:3] <- ds.free.station[, 2:3]
ds.free.station$유임 <- ds.free.station$승차 - ds.free.station$무임

ds.free.station.top <- ds.free.station[order(ds.free.station$무임, decreasing = T), ]
ds.free.station.top <- head(ds.free.station.top, 5)
ds.free.station.bottom <- ds.free.station[order(ds.free.station$무임, decreasing = T), ]
ds.free.station.bottom <- tail(ds.free.station.bottom, 5)

ds.free.station.rank <- rbind(ds.free.station.top, ds.free.station.bottom)
ds.free.station.rank$rank <- NA
ds.free.station.rank$rank[1:5] <- '상위'
ds.free.station.rank$rank[6:10] <- '하위'

p1 <- ggplot(ds.free.station.rank, aes(reorder(x = station, -무임), y = 무임, group = rank, fill = rank))+
        geom_bar(stat = 'identity')+
        scale_y_break(c(50000, 150000), space = 0.3)+              # 중간에 생략
        scale_y_continuous(breaks = c(0, 50000, 150000, 200000, 250000))+  # 칸 조정
        labs(
          title = '연평균 주요 역별 무임승차 인원 - 상하위 5개역',
          x = '역명',
          y = '인원 (명)',
          fill = '상하위'
        )
p1

# 역별 무임승차 비율 (연평균)
ds.free.station.per <- data.frame(matrix(NA, nrow = (nrow(ds.free.station) * 2), ncol = 3))
colnames(ds.free.station.per) <- c('station', '비율', '요금')
for(i in 0:(nrow(ds.free.station) - 1)) {
  ds.free.station.per$station[(i * 2 + 1):(i * 2 + 2)] <- ds.free.station$station[i + 1]
  
  ds.free.station.per$비율[i * 2 + 1] <- round(ds.free.station$무임[i + 1] / ds.free.station$승차[i + 1] * 100, digits = 2)
  ds.free.station.per$비율[i * 2 + 2] <- round(ds.free.station$유임[i + 1] / ds.free.station$승차[i + 1] * 100, digits = 2)
  
  ds.free.station.per$요금[i * 2 + 1] <- '무임'
  ds.free.station.per$요금[i * 2 + 2] <- '지불'
}
ds.free.station.per

ds.free.station.per.free <- subset(ds.free.station.per, 요금 == '무임')
tmp <- ds.free.station.per.free[order(ds.free.station.per.free$비율, decreasing = T), ]
ds.free.station.top1 <- head(tmp, 5)
ds.free.station.bottom1 <- tail(tmp, 5)

ds.free.station.top2 <- ds.free.station.top1
ds.free.station.top2$비율 <- 100 - ds.free.station.top2$비율
ds.free.station.top2$요금 <- '지불'
ds.free.station.bottom2 <- ds.free.station.bottom1
ds.free.station.bottom2$비율 <- 100 - ds.free.station.bottom2$비율
ds.free.station.bottom2$요금 <- '지불'

ds.free.station.per.rank <- rbind(ds.free.station.top1[1, ], #요금: 무임
                                  ds.free.station.top2[1, ]) #요금: 지불
for (i in 2:10){
  if (i <= 5) {
    ds.free.station.per.rank <- rbind(ds.free.station.per.rank,
                                      ds.free.station.top1[i, ], #요금: 무임
                                      ds.free.station.top2[i, ]) #요금: 지불
  }else {
    ds.free.station.per.rank <- rbind(ds.free.station.per.rank,
                                      ds.free.station.bottom1[i - 5, ], #요금: 무임
                                      ds.free.station.bottom2[i - 5, ]) #요금: 지불
  }
}
ds.free.station.per.rank$group <- NA
ds.free.station.per.rank$group[1:10]  <- '상위'; ds.free.station.per.rank$group[11:20] <- '하위'

ds.free.station.per.rank
ds.free.station.per.rank$station <- factor(
  ds.free.station.per.rank$station, 
  levels = unique(ds.free.station.per.rank$station)
) # ggplot 쓸 때 순서를 고정하기 위해

p2 <- ggplot(ds.free.station.per.rank, aes(x = station, y = 비율, fill = 요금)) +
        geom_col(color = 'white')+
        facet_wrap(~ group, scales = "free_x")+ #상위 하위로 나누기 
        labs(title = '연평균 주요 역별 무임승차 비율 - 상하위 5개역',
             x = '역명', 
             y = '비율(%)')
p2

# 승차 인구와 무임승차 인구 간의 관계
ds.free.station

p3 <- ggplot(ds.free.station, aes(x = 승차, y = 무임))+
        geom_point()+
        labs(
          title = '승차 인구와 무임승차 인구 간의 관계',
          x = '승차 인원 (명)',
          y = '무임승차 인원 (명)'
        )
p3
cor(ds.free.station$승차, ds.free.station$무임)

grid.arrange(p1, p2, p3, ncol = 2, nrow = 2)

### 주요 역별 연평균 승하차 인원 상하위
ds.station.ride <- aggregate(ds[c('승차', '하차')], by = list(역명 = ds$역명), 'mean')
ds.station.ride$승하차평균 <- (ds.station.ride$승차 + ds.station.ride$하차) / 2
ds.station.ride

# 주요 역별 연평균 승차 인원 상하위
ds.station.ride.on <- ds.station.ride[order(ds.station.ride$승차, decreasing = T), ]
ds.station.ride.on.high <- head(ds.station.ride.on, 6)
ds.station.ride.on.high$역명 <- factor(
  ds.station.ride.on.high$역명, 
  levels = unique(ds.station.ride.on.high$역명)
)
ds.station.ride.on.low <- tail(ds.station.ride.on, 6)
ds.station.ride.on.low$역명 <- factor(
  ds.station.ride.on.low$역명, 
  levels = unique(ds.station.ride.on.low$역명)
)

p1 <- ggplot(ds.station.ride.on.high, aes(x = 역명, y = 승차, fill = 역명))+
        geom_col(width = 0.7)+
        labs(
          title = '주요 역별 연평균 승차 인원 상위 6개역',
          y = '인원 (명)'
        )
p2 <- ggplot(ds.station.ride.on.low, aes(x = 역명, y = 승차, fill = 역명))+
        geom_col(width = 0.7)+
        labs(
          title = '주요 역별 연평균 승차 인원 하위 6개역',
          y = '인원 (명)'
        )+
        ylim(c(0, 800000))

grid.arrange(p1, p2, ncol = 2)

# 주요 역별 연평균 하차 인원 상하위
ds.station.ride.off <- ds.station.ride[order(ds.station.ride$하차, decreasing = T), ]
ds.station.ride.off.high <- head(ds.station.ride.off, 6)
ds.station.ride.off.high$역명 <- factor(
  ds.station.ride.off.high$역명, 
  levels = unique(ds.station.ride.off.high$역명)
)
ds.station.ride.off.low <- tail(ds.station.ride.off, 6)
ds.station.ride.off.low$역명 <- factor(
  ds.station.ride.off.low$역명, 
  levels = unique(ds.station.ride.off.low$역명)
)

p3 <- ggplot(ds.station.ride.off.high, aes(x = 역명, y = 하차, fill = 역명))+
        geom_col(width = 0.7)+
        labs(
          title = '주요 역별 연평균 하차 인원 상위 6개역',
          y = '인원 (명)'
        )
p4 <- ggplot(ds.station.ride.off.low, aes(x = 역명, y = 하차, fill = 역명))+
        geom_col(width = 0.7)+
        labs(
          title = '주요 역별 연평균 하차 인원 하위 6개역',
          y = '인원 (명)'
        )+
        ylim(c(0, 800000))

grid.arrange(p3, p4, ncol = 2)

# 종합
grid.arrange(p1, p2, p3, p4, ncol = 2, nrow = 2)

# 역별 승하차 평균 트리맵
ds.station.ride

treemap(ds.station.ride,
        index = '역명',              
        vSize = '승하차평균',           
        type = 'value',     
        bg.labels = 'yellow', 
        vColor = '승하차평균',
        title = "역별 승하차 평균")


# 승차 인원과 하차 인원과의 상관 관계
ggplot(ds.station.ride, aes(x = 승차, y = 하차))+
  geom_point()+
  labs(
    title = '승하차 인원의 상관 관계',
    x = '승차 인원 (명)',
    y = '하차 인원 (명)'
  )
cor(ds.station.ride$승차, ds.station.ride$하차)


### 계절별 패턴 분석
#승하차 상위 6개역
ds.station.season <- aggregate(ds[c('승차', '하차')], by = list(계절 = ds$season, 역명 = ds$역명), 'mean')
ds.station.season$계절 <- factor(
  ds.station.season$계절, 
  levels = unique(c('봄', '여름', '가을', '겨울'))
)

tmp <- subset(ds.station.season, 역명 == '서면역' | 역명 == '사상역' | 역명 == '부산역' | 역명 == '남포역' | 
              역명 == '센텀시티역' | 역명 == '자갈치역')
tmp$승하차평균 <- (tmp$승차 + tmp$하차) / 2

ggplot(tmp, aes(x = 계절, y = 승하차평균, group = 역명, colour = 역명))+
  geom_line()+
  geom_point(size = 3, shape = 19, alpha = 0.5)+
  labs(
    title = '계절별 패턴 분석 - 승하차 상위 6개역',
    y = '인원 (명)'
  )+
  scale_y_break(c(700000, 950000), space = 0.3)    # 중간에 생략


tmp.season <- aggregate(ds.station.season['승하차평균'],
                        by = list(계절 = ds.station.season$계절), 'sum')




