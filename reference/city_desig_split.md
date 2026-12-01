# Split designated cities into wards

Split designated cities into wards

## Usage

``` r
city_desig_split(city, split_tokyo = TRUE)
```

## Arguments

- city:

  A `jpcity_city` object.

- split_tokyo:

  Whether to split into Tokyo special wards?

## Value

A list of a `jpcity_city` object.

## Examples

``` r
city <- parse_city(c("01100", "13100"))
#> Guessing the interval to be 1972-04-01 JST--Inf.
#> ℹ You can override using `when` argument.
city_desig_split(city)
#> [[1]]
#> <city[7]> Interval: 1972-04-01--Inf
#> [1] 01101 01102 01103 01104 01105 01106 01107
#> 
#> Cities:
#>   city_code pref_name city_desig_name city_desig_name_kana city_name
#> 1     01101    北海道          札幌市           さっぽろし    中央区
#> 2     01102    北海道          札幌市           さっぽろし      北区
#> 3     01103    北海道          札幌市           さっぽろし      東区
#> 4     01104    北海道          札幌市           さっぽろし    白石区
#> 5     01105    北海道          札幌市           さっぽろし    豊平区
#> 6     01106    北海道          札幌市           さっぽろし      南区
#> 7     01107    北海道          札幌市           さっぽろし      西区
#>   city_name_kana
#> 1   ちゅうおうく
#> 2         きたく
#> 3       ひがしく
#> 4     しろいしく
#> 5     とよひらく
#> 6       みなみく
#> 7         にしく
#> 
#> [[2]]
#> <city[23]> Interval: 1970-04-01--Inf
#>  [1] 13101 13102 13103 13104 13105 13106 13107 13108 13109 13110 13111 13112
#> [13] 13113 13114 13115 13116 13117 13118 13119 13120 13121 13122 13123
#> 
#> Cities:
#>    city_code pref_name city_desig_name city_desig_name_kana city_name
#> 1      13101    東京都                                       千代田区
#> 2      13102    東京都                                         中央区
#> 3      13103    東京都                                           港区
#> 4      13104    東京都                                         新宿区
#> 5      13105    東京都                                         文京区
#> 6      13106    東京都                                         台東区
#> 7      13107    東京都                                         墨田区
#> 8      13108    東京都                                         江東区
#> 9      13109    東京都                                         品川区
#> 10     13110    東京都                                         目黒区
#> 11     13111    東京都                                         大田区
#> 12     13112    東京都                                       世田谷区
#> 13     13113    東京都                                         渋谷区
#> 14     13114    東京都                                         中野区
#> 15     13115    東京都                                         杉並区
#> 16     13116    東京都                                         豊島区
#> 17     13117    東京都                                           北区
#> 18     13118    東京都                                         荒川区
#> 19     13119    東京都                                         板橋区
#> 20     13120    東京都                                         練馬区
#> 21     13121    東京都                                         足立区
#> 22     13122    東京都                                         葛飾区
#> 23     13123    東京都                                       江戸川区
#>    city_name_kana
#> 1        ちよだく
#> 2    ちゅうおうく
#> 3        みなとく
#> 4    しんじゅくく
#> 5    ぶんきょうく
#> 6      たいとうく
#> 7        すみだく
#> 8      こうとうく
#> 9      しながわく
#> 10       めぐろく
#> 11       おおたく
#> 12     せたがやく
#> 13       しぶやく
#> 14       なかのく
#> 15     すぎなみく
#> 16       としまく
#> 17         きたく
#> 18     あらかわく
#> 19     いたばしく
#> 20       ねりまく
#> 21       あだちく
#> 22     かつしかく
#> 23     えどがわく
#> 
city_desig_split(city,
                 split_tokyo = FALSE)
#> [[1]]
#> <city[7]> Interval: 1972-04-01--Inf
#> [1] 01101 01102 01103 01104 01105 01106 01107
#> 
#> Cities:
#>   city_code pref_name city_desig_name city_desig_name_kana city_name
#> 1     01101    北海道          札幌市           さっぽろし    中央区
#> 2     01102    北海道          札幌市           さっぽろし      北区
#> 3     01103    北海道          札幌市           さっぽろし      東区
#> 4     01104    北海道          札幌市           さっぽろし    白石区
#> 5     01105    北海道          札幌市           さっぽろし    豊平区
#> 6     01106    北海道          札幌市           さっぽろし      南区
#> 7     01107    北海道          札幌市           さっぽろし      西区
#>   city_name_kana
#> 1   ちゅうおうく
#> 2         きたく
#> 3       ひがしく
#> 4     しろいしく
#> 5     とよひらく
#> 6       みなみく
#> 7         にしく
#> 
#> [[2]]
#> <city[1]> Interval: 1970-04-01--Inf
#> [1] 13100
#> 
#> Cities:
#>   city_code pref_name city_desig_name city_desig_name_kana city_name
#> 1     13100    東京都                                       特別区部
#>   city_name_kana
#> 1   とくべつくぶ
#> 
```
