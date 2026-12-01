# Importar datos y cargar librerias ####
rm(list = ls())
library(tidyverse)
library(ggpubr)

setwd("C:/Users/camon/OneDrive/Desktop/Documentos Andres/Investigaciones/FLAR/Prueba3Bolivia")

earnl0function2 <- read.table("earnl0function2.txt", quote="\"", comment.char="")
earnlfunction2 <- read.table("earnlfunction2.txt", quote="\"", comment.char="")
earncapfunction2 <- read.table("earncapfunction2.txt", quote="\"", comment.char="")
ltaxfunction2 <- read.table("ltaxfunction2.txt", quote="\"", comment.char="")
ktaxfunction2 <- read.table("ktaxfunction2.txt", quote="\"", comment.char="")
inctaxfunction2 <- read.table("inctaxfunction2.txt", quote="\"", comment.char="")
cfunction2 <- read.table("cfunction2.txt", quote="\"", comment.char="")
afunction2 <- read.table("afunction2.txt", quote="\"", comment.char="")
lfunction2 <- read.table("lfunction2.txt", quote="\"", comment.char="")


data_tax <- data.frame(earnlfunction2, earncapfunction2,ltaxfunction2,ktaxfunction2,inctaxfunction2)
colnames(data_tax) <- c("earnlfunction2","earncapfunction2","ltaxfunction2","ktaxfunction2","inctaxfunction2")

summary(data_tax$earnlfunction2)

data_tax_porcentage <- data_tax %>%
  mutate(porc_tax_labor = ltaxfunction2/earnlfunction2)

ggplot(data = data_tax, aes(earnlfunction2)) + geom_histogram(aes(y = ..density..),
                                                                         colour = 1,
                                                                         fill = "white",
                                                                         binwidth =0.05)

tab_per <- data.frame(labearn_bd = data_tax$earnlfunction2)
deciles <- quantile(tab_per$labearn_bd, probs = c(0.0,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.91,0.92,0.93,0.94,0.95,0.96,0.97,0.98,0.99,1))
tab_per <- tab_per %>%
  mutate(decile = cut(labearn_bd, breaks = deciles, labels = FALSE, include.lowest = TRUE))
summary_table <- tab_per %>%
  group_by(decile) %>%
  summarize(total_earnlab_bd = sum(labearn_bd)) %>%
  mutate(prop_earnlab_bd = (total_earnlab_bd / sum(total_earnlab_bd))*100,
         cum_prop_earnlab_bd = cumsum(prop_earnlab_bd))
print(summary_table)


# Gini y curva de Lorenz Ingreso Trabajo antes de impuestos ####
n=30
bins <- seq(-0.001,max(data_tax_porcentage$earnlfunction2),length.out=n+1)
earn <- cut(data_tax_porcentage$earnlfunction2, bins)
earn <- as.data.frame(table(earn))
earn$prop <- (earn$Freq/sum(earn$Freq))*100 
earn <- earn %>% mutate(cum_person = cumsum(prop))
earn$mean_earn <- seq((bins[2]+bins[1])/2,(bins[length(bins)]+bins[length(bins)-1])/2,length.out=n)
earn$wn <- earn$mean_earn*earn$prop
earn <- earn  %>% mutate(head(data_tax_porcentage %>% group_by(cut(data_tax_porcentage$earnlfunction2, bins)) %>% summarise(sum_earn = sum(earnlfunction2)) %>% select(sum_earn),n))
earn$prop_earn <- (earn$sum_earn/sum(earn$sum_earn))*100
earn <- earn %>% mutate(cum_wn = cumsum(wn))
earn$porc_earn <- (earn$cum_wn / sum(earn$wn))*100
earn$acumn_porcearn <- earn$cum_person - earn$porc_earn
gini_coef <- sum(earn$acumn_porcearn)/(sum(earn$cum_person)-100)
gini_coef


data_plot_lorenz_income <- data.frame(cum_person = earn$cum_person,
                                      porc_earn = earn$porc_earn)
ggplot(data = data_plot_lorenz_income) + 
  geom_line(aes(x=seq(0, 100, length.out = n),y = seq(0, 100, length.out = n)), color="black", size = 0.8) +
  geom_line(aes(x=cum_person,y = porc_earn, linetype = "Baseline"), color="black", size = 0.5) +
  theme_bw() +
  scale_x_continuous(breaks = seq(0, 100, by = 10)) +
  scale_y_continuous(breaks = seq(0, 100, by = 10)) +
  theme(plot.title = element_text(hjust = 0.5),
        legend.position = c(0.2, 0.8),
        legend.title = element_blank(),
        legend.background = element_rect(fill="white",
                                         linetype="solid", 
                                         colour ="black")) +
  ylab("% Labor Income") +
  xlab("% Households") +
  labs(linetype = "Legend")
#ggsave("curva_lorenz.png", width=7, height=4)


# Gini y curva de Lorenz Activos
n=60
bins <- seq(0,max(afunction2$V1),length.out=n+1)
assets <- cut(afunction2$V1, bins)
assets <- as.data.frame(table(assets))
assets$prop <- (assets$Freq/sum(assets$Freq))*100 
assets <- assets %>% mutate(cum_person = cumsum(prop))
assets$mean_assets <- seq((bins[2]+bins[1])/2,(bins[length(bins)]+bins[length(bins)-1])/2,length.out=n)
assets$porc_mean_assets <- (assets$mean_assets/sum(assets$mean_assets))*100
assets$wn <- assets$mean_assets*assets$prop
assets <- assets  %>% mutate(head(afunction2 %>% group_by(cut(afunction2$V1, bins)) %>% summarise(sum_assets = sum(V1)) %>% select(sum_assets),n))
assets$prop_assets <- (assets$sum_assets/sum(assets$sum_assets))*100
assets <- assets %>% mutate(cum_wn = cumsum(wn))
assets$porc_assets <- (assets$cum_wn / sum(assets$wn))*100
assets$acumn_porcassets <- assets$cum_person - assets$porc_assets
gini_coef_assets <- sum(assets$acumn_porcassets)/(sum(assets$cum_person)-100)
gini_coef_assets


data_plot_lorenz_asset <- data.frame(cum_person = assets$cum_person,
                                     porc_earn = assets$porc_assets)
ggplot(data = data_plot_lorenz_asset) + 
  geom_line(aes(x=seq(0, 100, length.out = n),seq(0, 100, length.out = n)), color="black", size = 0.8) +
  geom_line(aes(x=cum_person,y = porc_earn, linetype = "Baseline"), color="black", size = 0.5) +
  theme_bw() +
  scale_x_continuous(breaks = seq(0, 100, by = 10)) +
  scale_y_continuous(breaks = seq(0, 100, by = 10)) +
  theme(plot.title = element_text(hjust = 0.5),
        legend.position = c(0.2, 0.8),
        legend.title = element_blank(),
        legend.background = element_rect(fill="white",
                                         linetype="solid", 
                                         colour ="black")) +
  ylab("% Assets") +
  xlab("% Households") +
  labs(linetype = "Legend")

#ggarrange(lorenz_plot1, lorenz_plot2,
#          ncol = 2, nrow = 1)
#ggsave("curva_lorenz_income_assets.png", width=7, height=4)



#Tablas por deciles ####

data1 <- data.frame(labearn_bd = afunction2$V1)
deciles <- quantile(data1$labearn_bd, probs = c(0.5,0.6,0.7,0.8,0.9,0.91,0.92,0.93,0.94,0.95,0.96,0.97,0.98,0.99,1))
data1 <- data1 %>%
  mutate(decile = cut(labearn_bd, breaks = c(-Inf, deciles, Inf), labels = FALSE, include.lowest = TRUE))
summary_table <- data1 %>%
  group_by(decile) %>%
  summarize(total_earnlab_bd = sum(labearn_bd)) %>%
  mutate(prop_earnlab_bd = (total_earnlab_bd / sum(total_earnlab_bd))*100,
         cum_prop_earnlab_bd = cumsum(prop_earnlab_bd))
print(summary_table)


data2 <- data.frame(labearn_bd = data_tax_porcentage$earnlfunction2)
deciles <- quantile(data2$labearn_bd, probs = c(0.0, 0.1, 0.2, 0.3, 0.4, 0.5,0.6,0.7,0.8,0.9,0.91,0.92,0.93,0.94,0.95,0.96,0.97,0.98,0.99,1))
data2 <- data2 %>%
  mutate(decile = cut(labearn_bd, breaks = deciles, labels = FALSE, include.lowest = TRUE))
summary_table <- data2 %>%
  group_by(decile) %>%
  summarize(total_earnlab_bd = sum(labearn_bd)) %>%
  mutate(prop_earnlab_bd = (total_earnlab_bd / sum(total_earnlab_bd))*100,
         cum_prop_earnlab_bd = cumsum(prop_earnlab_bd))
print(summary_table)

# Varianza ####
var_logearn <- read.table("lifecycleVariance.txt", quote="\"", comment.char="")
var_logearn[c(3,39),2]
plot(var_logearn$V1, var_logearn$V2,type="l",col="red")



# Ciclo de Vida ####
lifecycletype <- read.table("lifecycletype.txt", quote="\"", comment.char="")
colnames(lifecycletype) <- c("jr","abartype1","abartype2","astartbartype1","astartbartype2",
                             "lbartype1","lbartype2","labartype1","labartype2",
                             "cbartype1","cbartype2")


lifecycletype_baseline <- read.table("lifecycletype_baseline.txt", quote="\"", comment.char="")
colnames(lifecycletype_baseline) <- c("jr","abartype1_base","abartype2_base","astartbartype1_base","astartbartype2_base",
                                      "lbartype1_base","lbartype2_base","labartype1_base","labartype2_base",
                                      "cbartype1_base","cbartype2_base")
lifecycletype_sim1 <- read.table("lifecycletype_sim1.txt", quote="\"", comment.char="")
colnames(lifecycletype_sim1) <- c("jr","abartype1_sim1","abartype2_sim1","astartbartype1_sim1","astartbartype2_sim1",
                                      "lbartype1_sim1","lbartype2_sim1","labartype1_sim1","labartype2_sim1",
                                      "cbartype1_sim1","cbartype2_sim1")

lifecycletype_sim2 <- read.table("lifecycletype_sim2.txt", quote="\"", comment.char="")
colnames(lifecycletype_sim2) <- c("jr","abartype1_sim2","abartype2_sim2","astartbartype1_sim2","astartbartype2_sim2",
                                  "lbartype1_sim2","lbartype2_sim2","labartype1_sim2","labartype2_sim2",
                                  "cbartype1_sim2","cbartype2_sim2")

lifecycletype_sim1c <- read.table("lifecycletype_sim1c.txt", quote="\"", comment.char="")
colnames(lifecycletype_sim1c) <- c("jr","abartype1_sim1c","abartype2_sim1c","astartbartype1_sim1c","astartbartype2_sim1c",
                                  "lbartype1_sim1c","lbartype2_sim1c","labartype1_sim1c","labartype2_sim1c",
                                  "cbartype1_sim1c","cbartype2_sim1c")

lifecycletype_sim2c <- read.table("lifecycletype_sim2c.txt", quote="\"", comment.char="")
colnames(lifecycletype_sim2c) <- c("jr","abartype1_sim2c","abartype2_sim2c","astartbartype1_sim2c","astartbartype2_sim2c",
                                  "lbartype1_sim2c","lbartype2_sim2c","labartype1_sim2c","labartype2_sim2c",
                                  "cbartype1_sim2c","cbartype2_sim2c")

conbine_lc <- cbind(lifecycletype_baseline, lifecycletype_sim1[,2:11], lifecycletype_sim2[,2:11])
conbine_lc$jr <- 20:75

f1t <- conbine_lc %>%
  pivot_longer(cols = -c(jr), names_to = "var", values_to = "values") %>%
  filter(str_starts(var, "abartype")) %>%
  mutate(group = ifelse(var %in% c("abartype1_sim1", "abartype2_sim1"), "Baja impuesto",
                        ifelse(var %in% c("abartype1_sim2", "abartype2_sim2"), "Suba impuesto", "Base"))) %>%
  ggplot(aes(x = jr, y = values, color = group, linetype = group, group = var)) +
  geom_line(size = 1) +
  scale_color_manual(values = c("Baja impuesto" = "#064789", "Base" = "cornflowerblue", "Suba impuesto" = "#427aa1"),
                     labels = c(expression("Decrease " * tau[l]), "Base", expression("Increase " * tau[l]))) +
  scale_linetype_manual(values = c("Baja impuesto" = "dotted", "Base" = "solid", "Suba impuesto" = "dashed"),
                        labels = c(expression("Decrease " * tau[l]), "Base", expression("Increase " * tau[l]))) +
  labs(title = "Assets", x = "", y = "Assets", color = "", linetype = "") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5),
        legend.position = c(0.15, 0.85),
        legend.title = element_blank(),
        legend.background = element_rect(fill = "white",
                                         linetype = "solid", 
                                         colour = "black")) +
  annotate("segment", x = 58, y = 0.6, xend = 63, yend = 1.1,
           arrow = arrow(type = "closed", length = unit(0.02, "npc"))) +
  annotate("text", x=55, y=0.5, label= "low productivity") +
  annotate("segment", x = 55, y = 2.5, xend = 60, yend = 3.1,
           arrow = arrow(type = "closed", length = unit(0.02, "npc"))) +
  annotate("text", x=55, y=2.3, label= "high productivity")

f2t <- conbine_lc %>% 
  pivot_longer(cols = -c(jr), names_to = "var", values_to = "values") %>%
  filter(str_starts(var, "labartype")) %>%
  mutate(group = ifelse(var %in% c("labartype1_sim1", "labartype2_sim1"), "Baja impuesto",
                        ifelse(var %in% c("labartype1_sim2", "labartype2_sim2"), "Suba impuesto", "Base"))) %>%
  ggplot(aes(x = jr, y = values, color = group, linetype = group, group = var)) +
  geom_line(size = 1) +
  scale_color_manual(values = c("Baja impuesto" = "#064789", "Base" = "cornflowerblue", "Suba impuesto" = "#427aa1"),
                     labels = c(expression("Decrease " * tau[l]), "Base", expression("Increase " * tau[l]))) +
  scale_linetype_manual(values = c("Baja impuesto" = "dotted", "Base" = "solid", "Suba impuesto" = "dashed"),
                        labels = c(expression("Decrease " * tau[l]), "Base", expression("Increase " * tau[l]))) +
  labs(title = "Labor supply", x = "", y = "Hours worked", color = "", linetype = "") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5),
        legend.position = c(0.85, 0.85),
        legend.title = element_blank(),
        legend.background = element_rect(fill = "white",
                                         linetype = "solid", 
                                         colour = "black")) +
  annotate("segment", x = 33, y = 0.27, xend = 35, yend = 0.31,
           arrow = arrow(type = "closed", length = unit(0.02, "npc"))) +
  annotate("text", x=35, y=0.26, label= "low productivity") +
  annotate("segment", x = 53, y = 0.40, xend = 48, yend = 0.36,
           arrow = arrow(type = "closed", length = unit(0.02, "npc"))) +
  annotate("text", x=53, y=0.41, label= "high productivity") 

f3t <- conbine_lc %>% 
  pivot_longer(cols = -c(jr), names_to = "var", values_to = "values") %>%
  filter(str_starts(var, "cbartype")) %>%
  mutate(group = ifelse(var %in% c("cbartype1_sim1", "cbartype2_sim1"), "Baja impuesto",
                        ifelse(var %in% c("cbartype1_sim2", "cbartype2_sim2"), "Suba impuesto", "Base"))) %>%
  ggplot(aes(x = jr, y = values, color = group, linetype = group, group = var)) +
  geom_line(size = 1) +
  scale_color_manual(values = c("Baja impuesto" = "#064789", "Base" = "cornflowerblue", "Suba impuesto" = "#427aa1"),
                     labels = c(expression("Decrease " * tau[l]), "Base", expression("Increase " * tau[l]))) +
  scale_linetype_manual(values = c("Baja impuesto" = "dotted", "Base" = "solid", "Suba impuesto" = "dashed"),
                        labels = c(expression("Decrease " * tau[l]), "Base", expression("Increase " * tau[l]))) +
  labs(title = "Consumption", x = "", y = "Consumption", color = "", linetype = "") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5),
        legend.position = c(0.15, 0.85),
        legend.title = element_blank(),
        legend.background = element_rect(fill = "white",
                                         linetype = "solid", 
                                         colour = "black")) +
  annotate("segment", x = 58, y = 0.43, xend = 63, yend = 0.48,
           arrow = arrow(type = "closed", length = unit(0.02, "npc"))) +
  annotate("text", x=55, y=0.22, label= "low productivity") +
  annotate("segment", x = 55, y = 0.23, xend = 60, yend = 0.28,
           arrow = arrow(type = "closed", length = unit(0.02, "npc"))) +
  annotate("text", x=55, y=0.41, label= "high productivity")


conbine_lc_cons <- cbind(lifecycletype_baseline, lifecycletype_sim1c[,2:11], lifecycletype_sim2c[,2:11])
conbine_lc_cons$jr <- 20:75

f1c <- conbine_lc_cons %>%
  pivot_longer(cols = -c(jr), names_to = "var", values_to = "values") %>%
  filter(str_starts(var, "abartype")) %>%
  mutate(group = ifelse(var %in% c("abartype1_sim1c", "abartype2_sim1c"), "Baja impuesto",
                        ifelse(var %in% c("abartype1_sim2c", "abartype2_sim2c"), "Suba impuesto", "Base"))) %>%
  ggplot(aes(x = jr, y = values, color = group, linetype = group, group = var)) +
  geom_line(size = 1) +
  scale_color_manual(values = c("Baja impuesto" = "#064789", "Base" = "cornflowerblue", "Suba impuesto" = "#427aa1"),
                     labels = c(expression("Decrease " * tau[c]), "Base", expression("Increase " * tau[c]))) +
  scale_linetype_manual(values = c("Baja impuesto" = "dotted", "Base" = "solid", "Suba impuesto" = "dashed"),
                        labels = c(expression("Decrease " * tau[c]), "Base", expression("Increase " * tau[c]))) +
  labs(title = "", x = "Generation", y = "Assets", color = "", linetype = "") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5),
        legend.position = c(0.15, 0.85),
        legend.title = element_blank(),
        legend.background = element_rect(fill = "white",
                                         linetype = "solid", 
                                         colour = "black")) +
  annotate("segment", x = 58, y = 0.7, xend = 63, yend = 1.2,
           arrow = arrow(type = "closed", length = unit(0.02, "npc"))) +
  annotate("text", x=55, y=0.6, label= "low productivity") +
  annotate("segment", x = 55, y = 2.4, xend = 60, yend = 3.1,
           arrow = arrow(type = "closed", length = unit(0.02, "npc"))) +
  annotate("text", x=55, y=2.3, label= "high productivity")

f2c <- conbine_lc_cons %>% 
  pivot_longer(cols = -c(jr), names_to = "var", values_to = "values") %>%
  filter(str_starts(var, "labartype")) %>%
  mutate(group = ifelse(var %in% c("labartype1_sim1c", "labartype2_sim1c"), "Baja impuesto",
                        ifelse(var %in% c("labartype1_sim2c", "labartype2_sim2c"), "Suba impuesto", "Base"))) %>%
  ggplot(aes(x = jr, y = values, color = group, linetype = group, group = var)) +
  geom_line(size = 1) +
  scale_color_manual(values = c("Baja impuesto" = "#064789", "Base" = "cornflowerblue", "Suba impuesto" = "#427aa1"),
                     labels = c(expression("Decrease " * tau[c]), "Base", expression("Increase " * tau[c]))) +
  scale_linetype_manual(values = c("Baja impuesto" = "dotted", "Base" = "solid", "Suba impuesto" = "dashed"),
                        labels = c(expression("Decrease " * tau[c]), "Base", expression("Increase " * tau[c]))) +
  labs(title = "", x = "Generation", y = "Hours worked", color = "", linetype = "") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5),
        legend.position = c(0.85, 0.85),
        legend.title = element_blank(),
        legend.background = element_rect(fill = "white",
                                         linetype = "solid", 
                                         colour = "black")) +
  annotate("segment", x = 33, y = 0.27, xend = 35, yend = 0.32,
           arrow = arrow(type = "closed", length = unit(0.02, "npc"))) +
  annotate("text", x=35, y=0.26, label= "low productivity") +
  annotate("segment", x = 55, y = 0.40, xend = 48, yend = 0.36,
           arrow = arrow(type = "closed", length = unit(0.02, "npc"))) +
  annotate("text", x=53, y=0.41, label= "high productivity") 

f3c <- conbine_lc_cons %>% 
  pivot_longer(cols = -c(jr), names_to = "var", values_to = "values") %>%
  filter(str_starts(var, "cbartype")) %>%
  mutate(group = ifelse(var %in% c("cbartype1_sim1c", "cbartype2_sim1c"), "Baja impuesto",
                        ifelse(var %in% c("cbartype1_sim2c", "cbartype2_sim2c"), "Suba impuesto", "Base"))) %>%
  ggplot(aes(x = jr, y = values, color = group, linetype = group, group = var)) +
  geom_line(size = 1) +
  scale_color_manual(values = c("Baja impuesto" = "#064789", "Base" = "cornflowerblue", "Suba impuesto" = "#427aa1"),
                     labels = c(expression("Decrease " * tau[c]), "Base", expression("Increase " * tau[c]))) +
  scale_linetype_manual(values = c("Baja impuesto" = "dotted", "Base" = "solid", "Suba impuesto" = "dashed"),
                        labels = c(expression("Decrease " * tau[c]), "Base", expression("Increase " * tau[c]))) +
  labs(title = "", x = "Generation", y = "Consumption", color = "", linetype = "") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5),
        legend.position = c(0.15, 0.85),
        legend.title = element_blank(),
        legend.background = element_rect(fill = "white",
                                         linetype = "solid", 
                                         colour = "black")) +
  annotate("segment", x = 58, y = 0.43, xend = 63, yend = 0.48,
           arrow = arrow(type = "closed", length = unit(0.02, "npc"))) +
  annotate("text", x=55, y=0.22, label= "low productivity") +
  annotate("segment", x = 55, y = 0.23, xend = 60, yend = 0.28,
           arrow = arrow(type = "closed", length = unit(0.02, "npc"))) +
  annotate("text", x=55, y=0.42, label= "high productivity")

fig_imp <- ggarrange(f1t, f2t, f3t, f1c, f2c, f3c,  ncol = 3, nrow = 2)
fig_imp

ggexport(fig_imp, width = 1300, height = 750,filename = "lifecycle_graph.png")




f1 <- ggplot(data = lifecycletype, aes(x=generation)) + 
  geom_line(aes(y = abartype1, linetype = "Baja productividad"), size = 0.5) + 
  geom_line(aes(y = abartype2, linetype = "Alta productividad"), size = 1.0) +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0.5),
        legend.position = c(0.2, 0.8),
        legend.title = element_blank(),
        legend.background = element_rect(fill="white",
                                         linetype="solid", 
                                         colour ="black")) + 
  ylab("Activos") +
  xlab("Generación") +
  ggtitle("Activos") +
  labs(linetype = "Legend")

f2 <- ggplot(data = lifecycletype, aes(x=generation)) + 
  geom_line(aes(y = labartype1, linetype = "Baja productividad"), size = 0.5) + 
  geom_line(aes(y = labartype2, linetype = "Alta productividad"), size = 1.0) +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0.5),
        legend.position = c(0.8, 0.8),
        legend.title = element_blank(),
        legend.background = element_rect(fill="white",
                                         linetype="solid", 
                                         colour ="black")) +  
  ylab("Horas Trabajadas") +
  xlab("Generación") +
  ggtitle("Oferta de trabajo") +
  labs(linetype = "Legend")


f3 <- ggplot(data = lifecycletype, aes(x=generation)) + 
  geom_line(aes(y = cbartype1, linetype = "Baja productividad"), size = 0.5) + 
  geom_line(aes(y = cbartype2, linetype = "Alta productividad"), size = 1.0) +
  theme_bw() + 
  theme(plot.title = element_text(hjust = 0.5),
        legend.position = c(0.2, 0.85),
        legend.title = element_blank(),
        legend.background = element_rect(fill="white",
                                         linetype="solid", 
                                         colour ="black")) +
  ylab("Consumo") +
  xlab("Generación") +
  ggtitle("Consumo") +
  labs(linetype = "Legend")

figure <- ggarrange(f1, f2, f3, ncol = 2, nrow = 2)
figure

ggexport(figure, width = 680, height = 650,filename = "lifecycle_graph.png")

###############################################################################
rm(list = ls())
setwd("C:/Users/camon/OneDrive/Desktop/Documentos Andres/Encuentro BCB 2024/datos")
library(readxl)
learn <- read_excel("tabla_percentiles.xlsx", sheet = "learn")

tab_per <- data.frame(labearn_bd = learn$learn_tax5)
deciles <- quantile(tab_per$labearn_bd, probs = c(0.0,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.91,0.92,0.93,0.94,0.95,0.96,0.97,0.98,0.99,1))
tab_per <- tab_per %>%
  mutate(decile = cut(labearn_bd, breaks = deciles, labels = FALSE, include.lowest = TRUE))
summary_table <- tab_per %>%
  group_by(decile) %>%
  summarize(total_earnlab_bd = sum(labearn_bd)) %>%
  mutate(prop_earnlab_bd = (total_earnlab_bd / sum(total_earnlab_bd))*100,
         cum_prop_earnlab_bd = cumsum(prop_earnlab_bd))
print(summary_table)
  
