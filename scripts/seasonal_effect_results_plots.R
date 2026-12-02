library(tidybayes)

comp_results_SA<-compose_data(results_in_SA)

# season, Doubtful, capture ----
Doubtful_spring_p<-comp_results_SA$`season_p[1,1]`
Doubtful_summer_p<-comp_results_SA$`season_p[1,2]`
Doubtful_winter_p<-comp_results_SA$`season_p[1,3]`


library(bayesplot)
library(ggplot2)

# Example: posterior is a matrix or draws object of MCMC samples
diff_draws <- matrix(Doubtful_spring_p - Doubtful_summer_p, ncol = 1)
colnames(diff_draws) <- "diff_spring_summer"

mcmc_areas(diff_draws, prob = 0.90) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "red") +
  ggtitle("Posterior distribution of difference (param_a - param_b)")

min(Doubtful_spring_p)-min(Doubtful_winter_p)
max(Doubtful_spring_p)-max(Doubtful_winter_p)
median(Doubtful_spring_p)-median(Doubtful_winter_p)

min(Doubtful_spring_p)-min(Doubtful_summer_p)
max(Doubtful_spring_p)-max(Doubtful_summer_p)
median(Doubtful_spring_p)-median(Doubtful_summer_p)

## winter not different from summer ----
min(Doubtful_winter_p)-min(Doubtful_summer_p)
max(Doubtful_winter_p)-max(Doubtful_summer_p)
median(Doubtful_winter_p)-median(Doubtful_summer_p)

season_p_plot_Doubtful<-ggplot()+
  geom_density_ridges(mapping = aes(x = Doubtful_spring_p, y = "Doubtful: spring"), fill = "orange", color = "black", scale = 1, alpha = 0.4, quantile_lines = TRUE, quantiles = 2)+
  geom_density_ridges(mapping = aes(x = Doubtful_summer_p, y = "Doubtful: summer"), fill = "lightgrey", color = "black", scale = 1, alpha = 0.4, quantile_lines = TRUE, quantiles = 2)+
  geom_density_ridges(mapping = aes(x = Doubtful_winter_p, y = "Doubtful: winter"), fill = "blue", color = "black", scale = 1, alpha = 0.4, quantile_lines = TRUE, quantiles = 2)+
  theme_bw()+
  theme(legend.position = "bottom",
        legend.title = element_blank())+
  xlab("")+
  ylab("")+
  xlim(c(0,9))+
  guides(#color = guide_legend(override.aes = list(fill = c("#F8766D", "#00BFC4"))),
    #fill = "none"
    fill = guide_legend(override.aes = list(fill = c("Spring" = "orange", "Summer" = "lightgrey", "Winter" = "blue"))))

# season, Dusky, capture ----
Dusky_spring_p<-comp_results_SA$`season_p[2,1]`
Dusky_summer_p<-comp_results_SA$`season_p[2,2]`
Dusky_winter_p<-comp_results_SA$`season_p[2,3]`

diff_draws <- matrix(Dusky_spring_p - Dusky_summer_p, ncol = 1)
mean(diff_draws > 0)
colnames(diff_draws) <- "Dusky_spring_summer_p"
Dusky_spring_summer_plot<-mcmc_areas(diff_draws, prob = 0.90) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "red")+
  xlim(c(-5,6))+
  theme_bw()

diff_draws <- matrix(Dusky_winter_p - Dusky_summer_p, ncol = 1)
mean(diff_draws > 0)
colnames(diff_draws) <- "Dusky_winter_summer_p"
Dusky_winter_summer_plot<-mcmc_areas(diff_draws, prob = 0.90) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "red")+
  xlim(c(-5,6))+
  theme_bw()

diff_draws <- matrix(Dusky_spring_p - Dusky_winter_p, ncol = 1)
mean(diff_draws > 0)
colnames(diff_draws) <- "Dusky_spring_winter_p"
Dusky_spring_winter_plot<-mcmc_areas(diff_draws, prob = 0.90) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "red")+
  xlim(c(-5,6))+
  theme_bw()

ggpubr::ggarrange(Dusky_spring_summer_plot, Dusky_spring_winter_plot, Dusky_winter_summer_plot, ncol = 1, align = "v")

min(Dusky_spring_p)-min(Dusky_winter_p)
max(Dusky_spring_p)-max(Dusky_winter_p)
median(Dusky_spring_p)-median(Dusky_winter_p)

min(Dusky_spring_p)-min(Dusky_summer_p)
max(Dusky_spring_p)-max(Dusky_summer_p)
median(Dusky_spring_p)-median(Dusky_summer_p)

min(Dusky_winter_p)-min(Dusky_summer_p)
max(Dusky_winter_p)-max(Dusky_summer_p)
median(Dusky_winter_p)-median(Dusky_summer_p)

season_p_plot_Dusky<-ggplot()+
  geom_density_ridges(mapping = aes(x = Dusky_spring_p, y = "Dusky: spring"), fill = "orange", color = "black", scale = 1, alpha = 0.4, quantile_lines = TRUE, quantiles = 2)+
  geom_density_ridges(mapping = aes(x = Dusky_summer_p, y = "Dusky: summer"), fill = "lightgrey", color = "black", scale = 1, alpha = 0.4, quantile_lines = TRUE, quantiles = 2)+
  geom_density_ridges(mapping = aes(x = Dusky_winter_p, y = "Dusky: winter"), fill = "blue", color = "black", scale = 1, alpha = 0.4, quantile_lines = TRUE, quantiles = 2)+
  theme_bw()+
  theme(legend.position = "bottom",
        legend.title = element_blank())+
  xlab(expression(''*alpha))+
  ylab("")+
  xlim(c(0,9))+
  guides(#color = guide_legend(override.aes = list(fill = c("#F8766D", "#00BFC4"))),
    #fill = "none"
    fill = guide_legend(override.aes = list(fill = c("Spring" = "orange", "Summer" = "lightgrey", "Winter" = "blue"))))


ggpubr::ggarrange(season_p_plot_Doubtful, season_p_plot_Dusky, ncol = 1, align = "v")
