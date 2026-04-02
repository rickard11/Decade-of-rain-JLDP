Century_data<-read.csv("Data/Century_data.csv")

ggplot(Century_data, aes(wtr_yr)) +
  geom_ribbon(aes(ymin = Tinta_low, ymax = Tinta_high),fill = "lightblue",
    alpha = 0.4) + geom_line(aes(y = Tinta_est), color = "blue", linewidth = 1) +
    labs(y = "Rainfall (in)",title = "Imputed Rainfall with 10–90% Bounds") +
    theme_bw()


ggplot(Century_data, aes(x = factor(wtr_yr), y = Tinta_est)) +
  geom_col(fill = "steelblue", alpha = 0.8) +
  geom_linerange(aes(ymin = Tinta_low, ymax = Tinta_high),linewidth = 1) +
  labs(x = "Water Year",y = "Total Rainfall",
    title = "Water-Year Rainfall with 10–90% Plausible Range") +
  theme_bw() +theme(axis.text.x = element_text(angle = 45, hjust = 1))
ggsave("figures/San_Julio_Yearly_estimations.png")
