# pairwise_contingency_table() works: basic

    Code
      select(df, -expression)
    Output
      # A tibble: 3 x 13
        group1 group2 p.value p.value.adj estimate conf.level conf.low conf.high
        <chr>  <chr>    <dbl>       <dbl>    <dbl>      <dbl>    <dbl>     <dbl>
      1 4      6      0.205       0.615      0.180       0.95        0     0.743
      2 4      8      0.00307     0.00921    0.568       0.95        0     0.983
      3 6      8      0.147       0.442      0.229       0.95        0     0.728
        effectsize        conf.method conf.distribution p.adjust.method
        <chr>             <chr>       <chr>             <chr>          
      1 Cramer's V (adj.) ncp         chisq             Bonferroni     
      2 Cramer's V (adj.) ncp         chisq             Bonferroni     
      3 Cramer's V (adj.) ncp         chisq             Bonferroni     
        test                      
        <chr>                     
      1 Pearson's chi-squared test
      2 Pearson's chi-squared test
      3 Pearson's chi-squared test

---

    Code
      df[["expression"]]
    Output
      [[1]]
      list(italic(p)["Bonferroni" - adj.] == "0.62")
      
      [[2]]
      list(italic(p)["Bonferroni" - adj.] == "9.21e-03")
      
      [[3]]
      list(italic(p)["Bonferroni" - adj.] == "0.44")
      

# pairwise_contingency_table() works: with counts

    Code
      select(df, -expression)
    Output
      # A tibble: 6 x 13
        group1 group2  p.value p.value.adj estimate conf.level conf.low conf.high
        <chr>  <chr>     <dbl>       <dbl>    <dbl>      <dbl>    <dbl>     <dbl>
      1 1st    2nd    2.03e- 7    3.04e- 7    0.207       0.95   0.125     0.287 
      2 1st    3rd    1.14e-30    3.42e-30    0.357       0.95   0.296     0.419 
      3 1st    Crew   6.88e-36    4.13e-35    0.359       0.95   0.302     0.415 
      4 2nd    3rd    4.64e- 7    5.56e- 7    0.157       0.95   0.0926    0.220 
      5 2nd    Crew   1.25e- 8    2.49e- 8    0.164       0.95   0.105     0.222 
      6 3rd    Crew   5.62e- 1    5.62e- 1    0           0.95   0         0.0581
        effectsize        conf.method conf.distribution p.adjust.method
        <chr>             <chr>       <chr>             <chr>          
      1 Cramer's V (adj.) ncp         chisq             FDR            
      2 Cramer's V (adj.) ncp         chisq             FDR            
      3 Cramer's V (adj.) ncp         chisq             FDR            
      4 Cramer's V (adj.) ncp         chisq             FDR            
      5 Cramer's V (adj.) ncp         chisq             FDR            
      6 Cramer's V (adj.) ncp         chisq             FDR            
        test                      
        <chr>                     
      1 Pearson's chi-squared test
      2 Pearson's chi-squared test
      3 Pearson's chi-squared test
      4 Pearson's chi-squared test
      5 Pearson's chi-squared test
      6 Pearson's chi-squared test

---

    Code
      df[["expression"]]
    Output
      [[1]]
      list(italic(p)["FDR" - adj.] == "3.04e-07")
      
      [[2]]
      list(italic(p)["FDR" - adj.] == "3.42e-30")
      
      [[3]]
      list(italic(p)["FDR" - adj.] == "4.13e-35")
      
      [[4]]
      list(italic(p)["FDR" - adj.] == "5.56e-07")
      
      [[5]]
      list(italic(p)["FDR" - adj.] == "2.49e-08")
      
      [[6]]
      list(italic(p)["FDR" - adj.] == "0.56")
      

# pairwise_contingency_table() works: no adjustment

    Code
      select(df, -expression)
    Output
      # A tibble: 3 x 13
        group1 group2 p.value p.value.adj estimate conf.level conf.low conf.high
        <chr>  <chr>    <dbl>       <dbl>    <dbl>      <dbl>    <dbl>     <dbl>
      1 4      6      0.205       0.205      0.180       0.95        0     0.743
      2 4      8      0.00307     0.00307    0.568       0.95        0     0.983
      3 6      8      0.147       0.147      0.229       0.95        0     0.728
        effectsize        conf.method conf.distribution p.adjust.method
        <chr>             <chr>       <chr>             <chr>          
      1 Cramer's V (adj.) ncp         chisq             None           
      2 Cramer's V (adj.) ncp         chisq             None           
      3 Cramer's V (adj.) ncp         chisq             None           
        test                      
        <chr>                     
      1 Pearson's chi-squared test
      2 Pearson's chi-squared test
      3 Pearson's chi-squared test

---

    Code
      df[["expression"]]
    Output
      [[1]]
      list(italic(p)[unadj.] == "0.21")
      
      [[2]]
      list(italic(p)[unadj.] == "3.07e-03")
      
      [[3]]
      list(italic(p)[unadj.] == "0.15")
      

# pairwise_contingency_table() works: data with NAs

    Code
      select(df, -expression)
    Output
      # A tibble: 6 x 13
        group1  group2  p.value p.value.adj estimate conf.level conf.low conf.high
        <chr>   <chr>     <dbl>       <dbl>    <dbl>      <dbl>    <dbl>     <dbl>
      1 carni   herbi     0.769           1    0           0.95        0     0.180
      2 carni   insecti   0.589           1    0           0.95        0     0.499
      3 carni   omni      0.200           1    0.306       0.95        0     0.713
      4 herbi   insecti   0.572           1    0           0.95        0     0.395
      5 herbi   omni      0.210           1    0.243       0.95        0     0.569
      6 insecti omni      0.177           1    0.343       0.95        0     1    
        effectsize        conf.method conf.distribution p.adjust.method
        <chr>             <chr>       <chr>             <chr>          
      1 Cramer's V (adj.) ncp         chisq             Holm           
      2 Cramer's V (adj.) ncp         chisq             Holm           
      3 Cramer's V (adj.) ncp         chisq             Holm           
      4 Cramer's V (adj.) ncp         chisq             Holm           
      5 Cramer's V (adj.) ncp         chisq             Holm           
      6 Cramer's V (adj.) ncp         chisq             Holm           
        test                      
        <chr>                     
      1 Pearson's chi-squared test
      2 Pearson's chi-squared test
      3 Pearson's chi-squared test
      4 Pearson's chi-squared test
      5 Pearson's chi-squared test
      6 Pearson's chi-squared test

---

    Code
      df[["expression"]]
    Output
      [[1]]
      list(italic(p)["Holm" - adj.] == "1.00")
      
      [[2]]
      list(italic(p)["Holm" - adj.] == "1.00")
      
      [[3]]
      list(italic(p)["Holm" - adj.] == "1.00")
      
      [[4]]
      list(italic(p)["Holm" - adj.] == "1.00")
      
      [[5]]
      list(italic(p)["Holm" - adj.] == "1.00")
      
      [[6]]
      list(italic(p)["Holm" - adj.] == "1.00")
      

# pairwise_contingency_table() works: custom conf.level and alternative

    Code
      select(df, -expression)
    Output
      # A tibble: 3 x 13
        group1 group2 p.value p.value.adj estimate conf.level conf.low conf.high
        <chr>  <chr>    <dbl>       <dbl>    <dbl>      <dbl>    <dbl>     <dbl>
      1 4      6      0.205       0.295      0.180        0.9    0             1
      2 4      8      0.00307     0.00921    0.568        0.9    0.272         1
      3 6      8      0.147       0.295      0.229        0.9    0             1
        effectsize        conf.method conf.distribution p.adjust.method
        <chr>             <chr>       <chr>             <chr>          
      1 Cramer's V (adj.) ncp         chisq             Holm           
      2 Cramer's V (adj.) ncp         chisq             Holm           
      3 Cramer's V (adj.) ncp         chisq             Holm           
        test                      
        <chr>                     
      1 Pearson's chi-squared test
      2 Pearson's chi-squared test
      3 Pearson's chi-squared test

---

    Code
      df[["expression"]]
    Output
      [[1]]
      list(italic(p)["Holm" - adj.] == "0.29")
      
      [[2]]
      list(italic(p)["Holm" - adj.] == "9.21e-03")
      
      [[3]]
      list(italic(p)["Holm" - adj.] == "0.29")
      

# pairwise_contingency_table() works: custom digits

    Code
      select(df, -expression)
    Output
      # A tibble: 3 x 13
        group1 group2 p.value p.value.adj estimate conf.level conf.low conf.high
        <chr>  <chr>    <dbl>       <dbl>    <dbl>      <dbl>    <dbl>     <dbl>
      1 4      6      0.205       0.205      0.180       0.95        0     0.743
      2 4      8      0.00307     0.00921    0.568       0.95        0     0.983
      3 6      8      0.147       0.205      0.229       0.95        0     0.728
        effectsize        conf.method conf.distribution p.adjust.method
        <chr>             <chr>       <chr>             <chr>          
      1 Cramer's V (adj.) ncp         chisq             FDR            
      2 Cramer's V (adj.) ncp         chisq             FDR            
      3 Cramer's V (adj.) ncp         chisq             FDR            
        test                      
        <chr>                     
      1 Pearson's chi-squared test
      2 Pearson's chi-squared test
      3 Pearson's chi-squared test

---

    Code
      df[["expression"]]
    Output
      [[1]]
      list(italic(p)["FDR" - adj.] == "0.2051")
      
      [[2]]
      list(italic(p)["FDR" - adj.] == "0.0092")
      
      [[3]]
      list(italic(p)["FDR" - adj.] == "0.2051")
      

# pairwise_contingency_table() works for tables too large for Fisher's test

    Code
      select(res, -expression)
    Output
      # A tibble: 3 x 13
        group1 group2 p.value p.value.adj estimate conf.level conf.low conf.high
        <chr>  <chr>    <dbl>       <dbl>    <dbl>      <dbl>    <dbl>     <dbl>
      1 a      b        0.326       0.652   0.0463       0.95        0     0.128
      2 a      c        0.210       0.630   0.0728       0.95        0     0.148
      3 b      c        0.803       0.803   0            0.95        0     0    
        effectsize        conf.method conf.distribution p.adjust.method
        <chr>             <chr>       <chr>             <chr>          
      1 Cramer's V (adj.) ncp         chisq             Holm           
      2 Cramer's V (adj.) ncp         chisq             Holm           
      3 Cramer's V (adj.) ncp         chisq             Holm           
        test                      
        <chr>                     
      1 Pearson's chi-squared test
      2 Pearson's chi-squared test
      3 Pearson's chi-squared test

---

    Code
      res[["expression"]]
    Output
      [[1]]
      list(italic(p)["Holm" - adj.] == "0.65")
      
      [[2]]
      list(italic(p)["Holm" - adj.] == "0.63")
      
      [[3]]
      list(italic(p)["Holm" - adj.] == "0.80")
      

