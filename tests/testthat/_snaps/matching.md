# matching examples work

    Code
      match_spatial(climate_aus, river)
    Condition
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(key2)
      
        # Now:
        data %>% select(all_of(key2))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(key2)
      
        # Now:
        data %>% select(all_of(key2))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
    Message
      Use OGC:CRS84 by default for distance calculation...
    Condition
      Warning:
      Use of .data in tidyselect expressions was deprecated in tidyselect 1.2.0.
      i Please use `"from"` instead of `.data$from`
      Warning:
      Use of .data in tidyselect expressions was deprecated in tidyselect 1.2.0.
      i Please use `"from"` instead of `.data$from`
      Warning:
      Use of .data in tidyselect expressions was deprecated in tidyselect 1.2.0.
      i Please use `"dist"` instead of `.data$dist`
      Warning:
      Use of .data in tidyselect expressions was deprecated in tidyselect 1.2.0.
      i Please use `"to"` instead of `.data$to`
      Warning:
      Use of .data in tidyselect expressions was deprecated in tidyselect 1.2.0.
      i Please use `"from"` instead of `.data$from`
    Output
      # A tibble: 4 x 4
        from        to      dist group
        <chr>       <chr>    [m] <int>
      1 ASN00088051 406213 1838.     1
      2 ASN00084145 222201 2185.     2
      3 ASN00085072 226027 3282.     3
      4 ASN00080015 406704 4034.     4

---

    Code
      match_spatial(climate_aus, river, which = "Hausdorff")
    Condition
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(key2)
      
        # Now:
        data %>% select(all_of(key2))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(key2)
      
        # Now:
        data %>% select(all_of(key2))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
    Message
      Use OGC:CRS84 by default for distance calculation...
    Condition
      Warning:
      Use of .data in tidyselect expressions was deprecated in tidyselect 1.2.0.
      i Please use `"from"` instead of `.data$from`
      Warning:
      Use of .data in tidyselect expressions was deprecated in tidyselect 1.2.0.
      i Please use `"from"` instead of `.data$from`
      Warning:
      Use of .data in tidyselect expressions was deprecated in tidyselect 1.2.0.
      i Please use `"dist"` instead of `.data$dist`
      Warning:
      Use of .data in tidyselect expressions was deprecated in tidyselect 1.2.0.
      i Please use `"to"` instead of `.data$to`
      Warning:
      Use of .data in tidyselect expressions was deprecated in tidyselect 1.2.0.
      i Please use `"from"` instead of `.data$from`
    Output
      # A tibble: 4 x 4
        from        to       dist group
        <chr>       <chr>     [°] <int>
      1 ASN00088051 406213 0.0204     1
      2 ASN00084145 222201 0.0219     2
      3 ASN00085072 226027 0.0296     3
      4 ASN00080015 406704 0.0364     4

---

    Code
      match_spatial(climate_aus, river, spatial_n_each = 5, spatial_n_group = 2)
    Condition
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(key2)
      
        # Now:
        data %>% select(all_of(key2))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(key2)
      
        # Now:
        data %>% select(all_of(key2))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
    Message
      Use OGC:CRS84 by default for distance calculation...
    Condition
      Warning:
      Use of .data in tidyselect expressions was deprecated in tidyselect 1.2.0.
      i Please use `"from"` instead of `.data$from`
      Warning:
      Use of .data in tidyselect expressions was deprecated in tidyselect 1.2.0.
      i Please use `"from"` instead of `.data$from`
      Warning:
      Use of .data in tidyselect expressions was deprecated in tidyselect 1.2.0.
      i Please use `"dist"` instead of `.data$dist`
      Warning:
      Use of .data in tidyselect expressions was deprecated in tidyselect 1.2.0.
      i Please use `"to"` instead of `.data$to`
      Warning:
      Use of .data in tidyselect expressions was deprecated in tidyselect 1.2.0.
      i Please use `"from"` instead of `.data$from`
    Output
      # A tibble: 10 x 4
         from        to       dist group
         <chr>       <chr>     [m] <int>
       1 ASN00088051 406213  1838.     1
       2 ASN00088051 406215  6963.     1
       3 ASN00088051 406235 15133.     1
       4 ASN00088051 405240 47673.     1
       5 ASN00088051 405212 48364.     1
       6 ASN00084145 222201  2185.     2
       7 ASN00084145 222203 13022.     2
       8 ASN00084145 223209 54797.     2
       9 ASN00084145 221224 63127.     2
      10 ASN00084145 224217 79816.     2

---

    Code
      match_spatial(climate_aus, river, spatial_n_each = 5, spatial_n_group = 2,
        return_cubble = TRUE)
    Condition
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(key2)
      
        # Now:
        data %>% select(all_of(key2))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(key2)
      
        # Now:
        data %>% select(all_of(key2))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
    Message
      Use OGC:CRS84 by default for distance calculation...
    Condition
      Warning:
      Use of .data in tidyselect expressions was deprecated in tidyselect 1.2.0.
      i Please use `"from"` instead of `.data$from`
      Warning:
      Use of .data in tidyselect expressions was deprecated in tidyselect 1.2.0.
      i Please use `"from"` instead of `.data$from`
      Warning:
      Use of .data in tidyselect expressions was deprecated in tidyselect 1.2.0.
      i Please use `"dist"` instead of `.data$dist`
      Warning:
      Use of .data in tidyselect expressions was deprecated in tidyselect 1.2.0.
      i Please use `"to"` instead of `.data$to`
      Warning:
      Use of .data in tidyselect expressions was deprecated in tidyselect 1.2.0.
      i Please use `"from"` instead of `.data$from`
      Warning:
      Use of .data in tidyselect expressions was deprecated in tidyselect 1.2.0.
      i Please use `"from"` instead of `.data$from`
      Warning:
      Use of .data in tidyselect expressions was deprecated in tidyselect 1.2.0.
      i Please use `"group"` instead of `.data$group`
      Warning:
      Use of .data in tidyselect expressions was deprecated in tidyselect 1.2.0.
      i Please use `"from"` instead of `.data$from`
      Warning:
      Use of .data in tidyselect expressions was deprecated in tidyselect 1.2.0.
      i Please use `"from"` instead of `.data$from`
      Warning:
      Use of .data in tidyselect expressions was deprecated in tidyselect 1.2.0.
      i Please use `"to"` instead of `.data$to`
    Output
      [[1]]
      # cubble:   key: id [6], index: date, nested form, [sf]
      # spatial:  [144.49, -37.1, 145.06, -36.95], WGS 84 (CRS84)
      # temporal: date [date], prcp [dbl], tmax [dbl], tmin [dbl]
         id           long   lat  elev name         wmo_id ts       type  group   dist
         <chr>       <dbl> <dbl> <dbl> <chr>         <dbl> <list>   <chr> <int>    [m]
       1 ASN00088051  145. -37.0   290 redesdale     94859 <tibble> clim~     1    NA 
       2 ASN00088051  145. -37.0   290 redesdale     94859 <tibble> clim~     1    NA 
       3 ASN00088051  145. -37.0   290 redesdale     94859 <tibble> clim~     1    NA 
       4 ASN00088051  145. -37.0   290 redesdale     94859 <tibble> clim~     1    NA 
       5 ASN00088051  145. -37.0   290 redesdale     94859 <tibble> clim~     1    NA 
       6 406213       145. -37.0    NA CAMPASPE RI~     NA <tibble> river     1  1838.
       7 406215       144. -37.0    NA COLIBAN RIV~     NA <tibble> river     1  6963.
       8 406235       145. -36.9    NA WILD DUCK C~     NA <tibble> river     1 15133.
       9 405240       145. -37.1    NA SUGARLOAF C~     NA <tibble> river     1 47673.
      10 405212       145. -37.1    NA SUNDAY CREE~     NA <tibble> river     1 48364.
      # i 1 more variable: geometry <POINT [°]>
      
      [[2]]
      # cubble:   key: id [6], index: date, nested form, [sf]
      # spatial:  [147.57, -37.81, 149.16, -37.54], WGS 84 (CRS84)
      # temporal: date [date], prcp [dbl], tmax [dbl], tmin [dbl]
         id           long   lat  elev name         wmo_id ts       type  group   dist
         <chr>       <dbl> <dbl> <dbl> <chr>         <dbl> <list>   <chr> <int>    [m]
       1 ASN00084145  148. -37.7  62.7 orbost        95918 <tibble> clim~     2    NA 
       2 ASN00084145  148. -37.7  62.7 orbost        95918 <tibble> clim~     2    NA 
       3 ASN00084145  148. -37.7  62.7 orbost        95918 <tibble> clim~     2    NA 
       4 ASN00084145  148. -37.7  62.7 orbost        95918 <tibble> clim~     2    NA 
       5 ASN00084145  148. -37.7  62.7 orbost        95918 <tibble> clim~     2    NA 
       6 222201       148. -37.7  NA   SNOWY RIVER~     NA <tibble> river     2  2185.
       7 222203       149. -37.8  NA   SNOWY RIVER~     NA <tibble> river     2 13022.
       8 223209       148. -37.8  NA   TAMBO RIVER~     NA <tibble> river     2 54797.
       9 221224       149. -37.5  NA   CANN RIVER ~     NA <tibble> river     2 63127.
      10 224217       148. -37.8  NA   MITCHELL RI~     NA <tibble> river     2 79816.
      # i 1 more variable: geometry <POINT [°]>
      

---

    Code
      match_sites(climate_aus, river, data_id = type, match_id = group, temporal_by = c(
        prcp = "Water_course_level"))
    Condition
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(key2)
      
        # Now:
        data %>% select(all_of(key2))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(key2)
      
        # Now:
        data %>% select(all_of(key2))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
    Message
      Use OGC:CRS84 by default for distance calculation...
    Condition
      Warning:
      Use of .data in tidyselect expressions was deprecated in tidyselect 1.2.0.
      i Please use `"from"` instead of `.data$from`
      Warning:
      Use of .data in tidyselect expressions was deprecated in tidyselect 1.2.0.
      i Please use `"from"` instead of `.data$from`
      Warning:
      Use of .data in tidyselect expressions was deprecated in tidyselect 1.2.0.
      i Please use `"dist"` instead of `.data$dist`
      Warning:
      Use of .data in tidyselect expressions was deprecated in tidyselect 1.2.0.
      i Please use `"to"` instead of `.data$to`
      Warning:
      Use of .data in tidyselect expressions was deprecated in tidyselect 1.2.0.
      i Please use `"from"` instead of `.data$from`
      Warning:
      Use of .data in tidyselect expressions was deprecated in tidyselect 1.2.0.
      i Please use `"from"` instead of `.data$from`
      Warning:
      Use of .data in tidyselect expressions was deprecated in tidyselect 1.2.0.
      i Please use `"group"` instead of `.data$group`
      Warning:
      Use of .data in tidyselect expressions was deprecated in tidyselect 1.2.0.
      i Please use `"from"` instead of `.data$from`
      Warning:
      Use of .data in tidyselect expressions was deprecated in tidyselect 1.2.0.
      i Please use `"from"` instead of `.data$from`
      Warning:
      Use of .data in tidyselect expressions was deprecated in tidyselect 1.2.0.
      i Please use `"to"` instead of `.data$to`
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(key)
      
        # Now:
        data %>% select(all_of(key))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(index)
      
        # Now:
        data %>% select(all_of(index))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(loc)
      
        # Now:
        data %>% select(all_of(loc))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(key)
      
        # Now:
        data %>% select(all_of(key))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(index)
      
        # Now:
        data %>% select(all_of(index))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(loc)
      
        # Now:
        data %>% select(all_of(loc))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(key_name)
      
        # Now:
        data %>% select(all_of(key_name))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(key_name)
      
        # Now:
        data %>% select(all_of(key_name))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(key)
      
        # Now:
        data %>% select(all_of(key))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(index)
      
        # Now:
        data %>% select(all_of(index))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(loc)
      
        # Now:
        data %>% select(all_of(loc))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(key)
      
        # Now:
        data %>% select(all_of(key))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(index)
      
        # Now:
        data %>% select(all_of(index))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(loc)
      
        # Now:
        data %>% select(all_of(loc))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(key_name)
      
        # Now:
        data %>% select(all_of(key_name))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(key_name)
      
        # Now:
        data %>% select(all_of(key_name))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(key)
      
        # Now:
        data %>% select(all_of(key))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(index)
      
        # Now:
        data %>% select(all_of(index))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(loc)
      
        # Now:
        data %>% select(all_of(loc))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(key)
      
        # Now:
        data %>% select(all_of(key))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(index)
      
        # Now:
        data %>% select(all_of(index))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(loc)
      
        # Now:
        data %>% select(all_of(loc))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(key_name)
      
        # Now:
        data %>% select(all_of(key_name))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(key_name)
      
        # Now:
        data %>% select(all_of(key_name))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(key)
      
        # Now:
        data %>% select(all_of(key))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(index)
      
        # Now:
        data %>% select(all_of(index))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(loc)
      
        # Now:
        data %>% select(all_of(loc))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(key)
      
        # Now:
        data %>% select(all_of(key))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(index)
      
        # Now:
        data %>% select(all_of(index))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(loc)
      
        # Now:
        data %>% select(all_of(loc))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(key_name)
      
        # Now:
        data %>% select(all_of(key_name))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(key_name)
      
        # Now:
        data %>% select(all_of(key_name))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
    Output
      [[1]]
      [[1]][[1]]
      # cubble:   key: id [2], index: date, nested form, [sf]
      # spatial:  [144.52, -37.02, 144.54, -37.02], WGS 84 (CRS84)
      # temporal: date [date], matched [dbl]
        id           long   lat  elev name           wmo_id type  group  dist ts      
        <chr>       <dbl> <dbl> <dbl> <chr>           <dbl> <chr> <int>   [m] <list>  
      1 ASN00088051  145. -37.0   290 redesdale       94859 clim~     1   NA  <tibble>
      2 406213       145. -37.0    NA CAMPASPE RIVE~     NA river     1 1838. <tibble>
      # i 2 more variables: geometry <POINT [°]>, match_res <dbl>
      
      
      [[2]]
      [[2]][[1]]
      # cubble:   key: id [2], index: date, nested form, [sf]
      # spatial:  [148.45, -37.71, 148.47, -37.69], WGS 84 (CRS84)
      # temporal: date [date], matched [dbl]
        id           long   lat  elev name           wmo_id type  group  dist ts      
        <chr>       <dbl> <dbl> <dbl> <chr>           <dbl> <chr> <int>   [m] <list>  
      1 ASN00084145  148. -37.7  62.7 orbost          95918 clim~     2   NA  <tibble>
      2 222201       148. -37.7  NA   SNOWY RIVER @~     NA river     2 2185. <tibble>
      # i 2 more variables: geometry <POINT [°]>, match_res <dbl>
      
      
      [[3]]
      [[3]][[1]]
      # cubble:   key: id [2], index: date, nested form, [sf]
      # spatial:  [147.13, -38.14, 147.13, -38.12], WGS 84 (CRS84)
      # temporal: date [date], matched [dbl]
        id           long   lat  elev name           wmo_id type  group  dist ts      
        <chr>       <dbl> <dbl> <dbl> <chr>           <dbl> <chr> <int>   [m] <list>  
      1 ASN00085072  147. -38.1   4.6 east sale air~  94907 clim~     3   NA  <tibble>
      2 226027       147. -38.1  NA   LA TROBE RIVE~     NA river     3 3282. <tibble>
      # i 2 more variables: geometry <POINT [°]>, match_res <dbl>
      
      
      [[4]]
      [[4]][[1]]
      # cubble:   key: id [2], index: date, nested form, [sf]
      # spatial:  [144.76, -36.16, 144.77, -36.13], WGS 84 (CRS84)
      # temporal: date [date], matched [dbl]
        id           long   lat  elev name           wmo_id type  group  dist ts      
        <chr>       <dbl> <dbl> <dbl> <chr>           <dbl> <chr> <int>   [m] <list>  
      1 ASN00080015  145. -36.2    96 echuca  aerod~  94861 clim~     4   NA  <tibble>
      2 406704       145. -36.1    NA DEAKIN MAIN D~     NA river     4 4034. <tibble>
      # i 2 more variables: geometry <POINT [°]>, match_res <dbl>
      
      

---

    Code
      match_temporal(a1, data_id = type, match_id = group, temporal_by = c(prcp = "Water_course_level"))
    Condition
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(key)
      
        # Now:
        data %>% select(all_of(key))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(index)
      
        # Now:
        data %>% select(all_of(index))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(loc)
      
        # Now:
        data %>% select(all_of(loc))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(key)
      
        # Now:
        data %>% select(all_of(key))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(index)
      
        # Now:
        data %>% select(all_of(index))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(loc)
      
        # Now:
        data %>% select(all_of(loc))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(key)
      
        # Now:
        data %>% select(all_of(key))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(index)
      
        # Now:
        data %>% select(all_of(index))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(loc)
      
        # Now:
        data %>% select(all_of(loc))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(key)
      
        # Now:
        data %>% select(all_of(key))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(index)
      
        # Now:
        data %>% select(all_of(index))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(loc)
      
        # Now:
        data %>% select(all_of(loc))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(key)
      
        # Now:
        data %>% select(all_of(key))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(index)
      
        # Now:
        data %>% select(all_of(index))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(loc)
      
        # Now:
        data %>% select(all_of(loc))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(key)
      
        # Now:
        data %>% select(all_of(key))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(index)
      
        # Now:
        data %>% select(all_of(index))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(loc)
      
        # Now:
        data %>% select(all_of(loc))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(key)
      
        # Now:
        data %>% select(all_of(key))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(index)
      
        # Now:
        data %>% select(all_of(index))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(loc)
      
        # Now:
        data %>% select(all_of(loc))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(key)
      
        # Now:
        data %>% select(all_of(key))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(index)
      
        # Now:
        data %>% select(all_of(index))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(loc)
      
        # Now:
        data %>% select(all_of(loc))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
      Warning:
      Using an external vector in selections was deprecated in tidyselect 1.1.0.
      i Please use `all_of()` or `any_of()` instead.
        # Was:
        data %>% select(.y)
      
        # Now:
        data %>% select(all_of(.y))
      
      See <https://tidyselect.r-lib.org/reference/faq-external-vector.html>.
    Output
      # A tibble: 4 x 2
        group match_res
        <int>     <dbl>
      1     1        30
      2     2         5
      3     3        14
      4     4        20

