### Exploratory Plots ###
## plot vulnerability against the traits

lenVul_plot <- ggplot(comb_data_filter_spec, aes(x = Length, y = Vulnerability)) +
  geom_point(alpha = 0.5) +
  labs(
    y = "Vulnerability",
    x = "Body Length") +
  theme_bw()

matVul_plot <- ggplot(comb_data_filter_spec, aes(x = AgeMatMin, y = Vulnerability )) +
  geom_point(alpha = 0.5) +
  labs(
    y = "Vulnerability",
    x = "Age At Maturity") +
  theme_bw()

fecVul_plot <- ggplot(comb_data_filter_spec, aes(x = FecundityMax, y = Vulnerability)) +
  geom_point(alpha = 0.5) +
  labs(
    y = "Vulnerability",
    x = "Fecundity") +
  theme_bw()

lonVul_plot <- ggplot(comb_data_filter_spec, aes(x = LongevityWild, y = Vulnerability)) +
  geom_point(alpha = 0.5) +
  labs(
    y = "Vulnerability",
    x = "Longevity(Wild)") +
  theme_bw()


comb_data_filter_spec |> 
  summarise(SampleSize = n(), .groups = "drop")

ggplot(comb_data_filter_spec)