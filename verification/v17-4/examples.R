# 見つかった問題の小さな例。使い方(このフォルダーで): CHECK_DEPS=... Rscript examples.R <library>
.libPaths(c(normalizePath(commandArgs(TRUE)[1]),Sys.getenv("CHECK_DEPS"),.libPaths())); suppressPackageStartupMessages({library(dplyr);library(exploratory);library(stringr)})
source("oracle.R"); q<-function(e) tryCatch({capture.output(o<-suppressMessages(suppressWarnings(e)));o},error=function(e) paste("ERR",conditionMessage(e)))
cat("== 例1: ToothGrowth の dose を 6 行だけ空に\n"); d<-tibble::tibble(len=ToothGrowth$len,dose=as.character(ToothGrowth$dose)); d$dose[c(1:6)]<-NA
for(v in c(FALSE,TRUE)){t<-q(d%>%exp_anova(len,dose,var.equal=v)%>%tidy_rowwise(model,type="model")); print(as.data.frame(t))}
print(signif(oracle_anova(data.frame(y=d$len,g=d$dose)),6)); cat("aov:\n"); print(summary(aov(len~dose,d)))
cat("== 空の行が極端な値\n"); d$len[1:6]<-200; t<-q(d%>%exp_anova(len,dose)%>%tidy_rowwise(model,type="model")); print(as.data.frame(t)[1:8]); print(signif(oracle_anova(data.frame(y=d$len,g=d$dose)),6)[c("SSB","SST","eta2","omega2")])
cat("== カテゴリが空の行が 1 行だけ\n"); d<-tibble::tibble(len=ToothGrowth$len,dose=as.character(ToothGrowth$dose)); d$dose[1]<-NA; print(q(d%>%exp_anova(len,dose)%>%tidy_rowwise(model,type="model")))
cat("== 空の列(全部空)で予測\n"); source("cases.R"); m<-q(tibble::as_tibble(train_42087())%>%build_lm.fast(sales,ad,price,shop,seed=1)); print(q(tibble::tibble(id=1:2,ad=NA,price=50,shop="a")%>%add_prediction(m)))
cat("== URL の抽出(画面の式)\n"); print(q(tibble::tibble(x=c("http://a.jp",NA,"b"))%>%mutate(n=paste(str_extract_url(x),collapse=" "))))
cat("== 順序ロジスティックの予測で、学習に無いカテゴリの行\n"); tr<-tibble::as_tibble(train_42092()); m<-q(tr%>%build_polr(t,x,y,cat)); nd<-data.frame(id=1:3,x=c(0,0,0),y=0,cat=c("p","zzz",NA)); r<-q(nd%>%add_prediction(m)); print(if(is.character(r)) r else as.data.frame(r))
cat("== 時間帯が違う例: 利用者 Tokyo、列 UTC\n"); Sys.setenv(TZ="Asia/Tokyo"); td<-Sys.Date(); x<-as.POSIXct(paste(td,c("08:00","10:00")),tz="Asia/Tokyo"); attr(x,"tzone")<-"UTC"; print(format(x,usetz=TRUE)); print(q(within_date_range(x,"today")))
