odds_glm = function(city_in = "Baltimore , MD") {

  city_homicide =
    ci_st_homicide |> 
    filter(
      city_state == city_in
    ) |>  
    mutate(
      resolved = case_match(
        disposition,
        "Closed without arrest" ~ 0,
        "Closed by arrest" ~ 1,
        "Open/No arrest" ~ 0), 
      victim_race = fct_relevel(victim_race, "White")
    )
  
  linear_city = 
    city_homicide |> 
    glm(resolved ~ victim_age + victim_race + victim_sex, data = _, family = binomial()) |> 
    broom::tidy( conf.int = TRUE) |> 
    mutate(OR = exp(estimate),
           OR_lower = exp(conf.low),
           OR_upper = exp(conf.high)) |> 
    select(
      term, 
      log_OR = estimate,
      OR,
      OR_lower,
      OR_upper,
      p.value) |> 
    filter(term == "victim_sexMale")

linear_city
}

