suppressPackageStartupMessages(library(ggplot2))
out <- "C:/R/1210"
years <- seq(2005,2020,5)
scenarios <- c("Ref","Calibration","IEA WBAL")
metrics <- c("Primary energy supply","Final energy consumption","Net imports")
dump <- tempfile(fileext=".csv")
stopifnot(system2("C:/GAMS/54/gdxdump.exe",
                  c(shQuote(file.path(out,"data/merged_output.gdx")),"symb=iamc_gdx","format=csv"),
                  stdout=dump)==0)
raw <- readLines(dump,warn=FALSE)
unlink(dump)
raw <- grep('^"(Ref|Calibration)","JPN","(Prm_Ene[^"]*|Fin_Ene[^"]*|Trd_[^"]*_Vol)","(2005|2010|2015|2020)",',raw,value=TRUE)
model <- read.csv(text=raw,header=FALSE,col.names=c("scenario","region","var","year","value"))
wbpath <- file.path(Sys.getenv("USERPROFILE"),"OneDrive - Kyoto University","prog/global/1112/supply_constraint/all_data.csv")
raw <- readLines(wbpath,encoding="latin1",warn=FALSE)
raw <- grep("^ *(Total energy supply|Electricity output \\(GWh\\)|Total final consumption|Imports|Exports|International marine bunkers|International aviation bunkers),(2005|2010|2015|2020),Japan,",raw,value=TRUE)
wb <- read.csv(text=raw,header=FALSE,strip.white=TRUE)
stopifnot(nrow(wb)==28,!anyDuplicated(wb[1:2]))
primary <- c(Oil="Prm_Ene_Oil", Coal="Prm_Ene_Coa", "Natural gas"="Prm_Ene_Gas",
             Bioenergy="Prm_Ene_Bio", Nuclear="Prm_Ene_Nuc", Hydro="Prm_Ene_Hyp",
             Geothermal="Prm_Ene_Geo", "Solar, wind & other renewables"="Prm_Ene_NonBioRen")
final <- c(Oil="Fin_Ene_Liq_Oil", Coal="Fin_Ene_SolidsCoa", "Natural gas"="Fin_Ene_Gas_Fos",
           Bioenergy="Fin_Ene_SolidsBio", Geothermal="Fin_Ene_Geo",
           "Solar, wind & other renewables"="Fin_Ene_Solar", Electricity="Fin_Ene_Ele",
           Heat="Fin_Ene_Heat", Hydrogen="Fin_Ene_Hyd")
trade <- list(Oil=c("Prm_Ene_%s_Oil","Sec_Ene_%s_Liq_Oil"),
              Coal="Prm_Ene_%s_Coa","Natural gas"="Prm_Ene_%s_Gas",
              Bioenergy=c("Prm_Ene_%s_Bio","Sec_Ene_%s_Liq_Bio"),
              Hydrogen="Sec_Ene_%s_Hyd",
              Other=c("Sec_Ene_%s_Amm","Sec_Ene_%s_Syn"))
series <- list()
for (scenario in scenarios) for (year in years) {
  if (scenario=="IEA WBAL") {
    get <- function(flow) {
      x <- wb[wb[[1]]==flow & wb[[2]]==year,]
      stopifnot(nrow(x)==1)
      v <- as.numeric(x[4:18])/1e6
      stopifnot(!anyNA(v))
      v
    }
    components <- function(v) c(Oil=sum(v[4:5]),Coal=sum(v[1:3]),"Natural gas"=v[6],
      Bioenergy=v[11],Nuclear=v[7],Hydro=v[8],Geothermal=v[9],
      "Solar, wind & other renewables"=v[10],Electricity=v[13],Heat=v[14])
    pes <- get("Total energy supply")
    nuclear_electricity <- get("Electricity output (GWh)")[7] * 3.6
    pes[15] <- pes[15] - pes[7] + nuclear_electricity
    pes[7] <- nuclear_electricity
    fec <- get("Total final consumption") - get("International marine bunkers") - get("International aviation bunkers")
    net <- get("Imports") + get("Exports")
    vals <- list(components(pes),components(fec),components(net))
    totals <- c(pes[15],fec[15],net[15])
  } else {
    x <- model[model$scenario==scenario & model$year==year,]
    get <- function(vars) {
      hits <- x$value[match(vars,x$var)]
      replace(hits,is.na(hits),0)
    }
    stopifnot(all(c("Prm_Ene","Fin_Ene") %in% x$var))
    pes <- setNames(get(primary),names(primary))
    pes["Solar, wind & other renewables"] <- pes["Solar, wind & other renewables"]-sum(pes[c("Hydro","Geothermal")])
    fec <- setNames(get(final),names(final))
    fec["Bioenergy"] <- fec["Bioenergy"]+sum(get(c("Fin_Ene_Liq_Bio","Fin_Ene_Liq_BioEne")))
    net <- vapply(trade,function(f) sum(get(paste0("Trd_",sprintf(f,"Imp"),"_Vol")))-
                                      sum(get(paste0("Trd_",sprintf(f,"Exp"),"_Vol"))),numeric(1))
    totals <- c(get("Prm_Ene"),get("Fin_Ene"),sum(net))
    vals <- list(pes,fec,net)
  }
  for (i in seq_along(metrics)) {
    v <- vals[[i]]
    v["Other"] <- totals[i] - sum(v[names(v)!="Other"])
    series[[length(series)+1]] <- data.frame(metric=metrics[i], scenario=scenario,year=year,
                                             fuel=names(v),value=unname(v),total=totals[i])
  }
}
plotdata <- do.call(rbind,series)
palette <- c(Oil="sandybrown", Coal="grey50", "Natural gas"="lightgoldenrod",
             Bioenergy="darkolivegreen2", Nuclear="moccasin", Hydro="lightsteelblue",
             Geothermal="peru", "Solar, wind & other renewables"="lightsalmon",
             Electricity="#6A9DC5", Heat="salmon", Hydrogen="thistle2", Other="grey83")
plotdata$fuel <- factor(plotdata$fuel,names(palette))
plotdata$metric <- factor(plotdata$metric,metrics)
plotdata$scenario <- factor(plotdata$scenario,scenarios)
stopifnot(!anyNA(plotdata$fuel))
totals <- unique(plotdata[c("metric","scenario","year","total")])
base <- theme_bw(base_size=12) +
  theme(legend.position="bottom",panel.grid.minor=element_blank(),
        panel.grid.major.x=element_blank(),
        panel.grid.major.y=element_line(colour="grey92",linewidth=.3),
        strip.placement="outside",
        strip.background=element_rect(fill="#EDF0F1",colour=NA),
        strip.text=element_text(face="bold"),panel.spacing=grid::unit(.8,"lines"),
        plot.title=element_text(face="bold",size=19),plot.margin=margin(12,12,8,12))
energy <- ggplot(subset(plotdata,metric!="Net imports"),aes(year,value,fill=fuel)) +
  geom_hline(yintercept=0,colour="grey55",linewidth=.3) +
  geom_area(stat="identity", position=position_stack(reverse=TRUE),alpha=.94) +
  geom_line(data=subset(totals,metric!="Net imports"),aes(year,total),inherit.aes=FALSE,
            colour="#303030",linewidth=.42) +
  facet_grid(metric~scenario,scales="free_y",switch="y") +
  scale_fill_manual(NULL,values=palette,
                    breaks=names(palette)[names(palette)!="Hydrogen" | any(plotdata$fuel=="Hydrogen" & abs(plotdata$value)>.0001)]) +
  scale_x_continuous(breaks=years,minor_breaks=NULL) +
  labs(title="Japan | Energy supply and consumption",x="Year",y="EJ/year") +
  guides(fill=guide_legend(nrow=2,byrow=TRUE)) + base
tr <- subset(plotdata,metric=="Net imports" & fuel!="Other")
active <- with(tr,tapply(abs(value),fuel,max))
tr <- subset(tr,fuel %in% names(active)[which(active>1e-5)])
tr$fuel <- droplevels(tr$fuel)
trade_benchmark <- subset(tr,scenario=="IEA WBAL")
trade_benchmark$lower <- pmin(.9*trade_benchmark$value,1.1*trade_benchmark$value)
trade_benchmark$upper <- pmax(.9*trade_benchmark$value,1.1*trade_benchmark$value)
trade_plot <- ggplot(tr,aes(year,value,colour=scenario,group=scenario)) +
  geom_ribbon(data=trade_benchmark,aes(year,ymin=lower,ymax=upper,fill="IEA WBAL 90-110%"),
              inherit.aes=FALSE,alpha=.30) +
  scale_fill_manual(NULL,values=c("IEA WBAL 90-110%"="#A9B8B7")) +
  geom_hline(yintercept=0,colour="grey46",linewidth=.38) +
  geom_line(linewidth=.75) +
  geom_point(size=1.8) +
  scale_x_continuous(breaks=years,minor_breaks=NULL) +
  facet_wrap(vars(fuel),ncol=2,scales="free_y") +
  scale_colour_manual(NULL,values=c(Ref="#405B77",Calibration="#BB4A32","IEA WBAL"="#687A76")) +
  labs(title="Japan | Net imports by fuel",x="Year",y="Net imports (EJ/year)") + base
save_pair <- function(name,plot,width,height) {
  ggsave(file.path(out,paste0(name,".pdf")),plot,width=width,height=height,device=cairo_pdf)
  ggsave(file.path(out,paste0(name,".png")),plot,width=width,height=height,dpi=240,bg="white")
}
save_pair("03_japan_energy_areas_2005-2020",energy,11.3,6.2)
save_pair("04_japan_net_imports_2005-2020",trade_plot,10.3,6.9)

