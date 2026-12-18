library(ggplot2)
stem <- "C:/AIM/AIMEnduse-master/output/1215/default_historical_vetting"
gdx <- tempfile(fileext = ".gdx")
lst <- tempfile(fileext = ".lst")
stopifnot(system2("C:/GAMS/38/gams.exe", c("C:/AIM/AIMEnduse-master/output/japan_betting_slice.gms", "lo=0",
  "--input=C:/R/1214/02/merged_output.gdx", paste0("--result=", shQuote(gdx)),
  paste0("o=", shQuote(lst)))) == 0)
lines <- system2("C:/GAMS/38/gdxdump.exe", c(shQuote(gdx), "symb=values", "format=csv"), stdout = TRUE)
unlink(c(gdx, lst))
d <- read.csv(text = lines)
names(d) <- c("region", "code", "year", "model")
primary <- readLines("C:/AIM/AIMEnduse-master/inc_prog/historical_primary_energy_wbal.gms", warn = FALSE)
final <- readLines("C:/AIM/AIMEnduse-master/inc_prog/historical_final_energy_wbal.gms", warn = FALSE)
read_ref <- function(lines, pattern, fields) {
  strcapture(pattern, grep(pattern, lines, value = TRUE), fields)
}
ref <- read_ref(primary, "^historical_primary\\('TES_([^']+)','WBAL_PE_([^']+)','([0-9]+)'\\) = ([0-9.]+);",
                list(region = "", code = "", year = 0L, actual = 0))
mapping <- c(PES = "Prm_Ene", COL = "Prm_Ene_Coa", OIL = "Prm_Ene_Oil", GAS = "Prm_Ene_Gas")
ref$code <- unname(mapping[ref$code])
ref$region[ref$region == "WOR"] <- "World"
tfc <- read_ref(final, "^historical_tfc\\('([^']+)','([0-9]+)'\\) = ([0-9.]+);",
                list(region = "", year = 0L, actual = 0))
bunkers <- read_ref(final, "^historical_bunkers\\('([^']+)','([0-9]+)','[^']+'\\) = ([0-9.]+);",
                    list(region = "", year = 0L, actual = 0))
bunkers <- aggregate(actual ~ region + year, bunkers, sum)
tfc <- merge(tfc, bunkers, by = c("region", "year"), all.x = TRUE)
tfc$actual <- tfc$actual.x + ifelse(is.na(tfc$actual.y), 0, tfc$actual.y)
tfc$code <- "Fin_Ene"
industry <- read_ref(final, "^historical_reported_industry\\('FIP_([^']+)','([0-9]+)'\\) = ([0-9.]+);",
                     list(region = "", year = 0L, actual = 0))
industry$region[industry$region == "WOR"] <- "World"
industry$code <- "Fin_Ene_Ind"
sector <- read_ref(final, "^historical_fe_total\\('([^']+)','FE_(TRP|BLD)','([0-9]+)'\\) = ([0-9.]+);",
                   list(region = "", code = "", year = 0L, actual = 0))
sector$code <- ifelse(sector$code == "TRP", "Fin_Ene_Tra", "Fin_Ene_Bld")
refs <- rbind(ref, tfc[names(ref)], industry[names(ref)], sector)
refs <- subset(refs, actual > 0)
refs$actual <- refs$actual / 1000
buildings <- aggregate(model ~ region + year, subset(d, code %in% c("Fin_Ene_Res", "Fin_Ene_Com")), sum)
buildings$code <- "Fin_Ene_Bld"
d <- rbind(d, buildings[names(d)])
stopifnot(!anyDuplicated(refs[c("region", "code", "year")]), !anyDuplicated(d[c("region", "code", "year")]))
x <- merge(refs, d, all.x = TRUE)
x$ratio <- 100*x$model/x$actual
x$status <- ifelse(is.na(x$ratio), "Missing", ifelse(x$ratio < 89.9999, "Below",
            ifelse(x$ratio > 110.0001, "Above", "Within")))
labels <- c(Prm_Ene = "Primary total", Prm_Ene_Coa = "Coal", Prm_Ene_Oil = "Oil",
            Prm_Ene_Gas = "Natural gas", Fin_Ene = "Final total", Fin_Ene_Ind = "Industry",
            Fin_Ene_Bld = "Buildings", Fin_Ene_Tra = "Transport")
x$metric <- factor(labels[x$code], levels = unname(labels))
write.csv(x, paste0(stem, ".csv"), row.names = FALSE)
print(xtabs(~ metric + status, x))
print(xtabs(~ metric + status, subset(x, year == 2020)))
print(subset(x, year == 2020 & region %in% c("World","JPN"), c(region,metric,ratio,status)))
p <- ggplot(subset(x, year == 2020), aes(metric, region, fill = status)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = ifelse(is.na(ratio), "", sprintf("%.0f", ratio))), size = 2.6) +
  scale_fill_manual(NULL, values = c(Within = "#B9D7C2", Above = "#E9A48E", Below = "#9BBEDB", Missing = "#E4E4E4")) +
  labs(title = "Default | Historical vetting, 2020", subtitle = "Model as % of WBAL benchmark. Blank cells have no benchmark.",
       x = NULL, y = NULL) + theme_minimal(base_size = 11) +
  theme(panel.grid = element_blank(), legend.position = "bottom", plot.title = element_text(face = "bold"))
ggsave(paste0(stem, ".png"), p, width = 10, height = 10, dpi = 200, bg = "white")
ggsave(paste0(stem, ".pdf"), p, width = 10, height = 10, device = cairo_pdf)
