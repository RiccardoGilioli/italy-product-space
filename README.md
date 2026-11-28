# Revealing the constraints of Italy's position in the product space

Does expanding Italy's export basket towards *related* products make the country more central in the product space?

Final project for *Data, Information & Society: Networks and social media* (Ca' Foscari International College, a.y. 2024/25). The full paper is [`Paper - Revealing the constraints of Italy's position in the product space.pdf`](Paper%20-%20Revealing%20the%20constraints%20of%20Italy's%20position%20in%20the%20product%20space.pdf).

## Summary

- **Data:** 2022 export values for every country across 1,218 product classes (HS92, 4-digit), taken from CEPII's BACI database.
- **Network:** nodes are products. Two products are linked with a weight equal to their proximity, defined following Hidalgo et al. (2007) as the minimum of the two conditional probabilities of a country having a revealed comparative advantage (RCA) in one product given that it has one in the other:

  $$\varphi_{ij} = \min\left\{ P(\text{RCA}_i \mid \text{RCA}_j),\; P(\text{RCA}_j \mid \text{RCA}_i) \right\}$$

- **Analysis:** the network is described through its maximum spanning tree, degree and strength distributions, clustering and homophily, and the centrality of each product class. Then Italy's 2022 export basket is repeatedly diffused to products within a proximity threshold $\varphi \in \{0.55, 0.60, 0.65\}$.
- **Finding:** diffusion does not make Italy more central. It moves towards products in more peripheral areas of the product space, where further specialisation opportunities are scarcer and less closely linked to existing exports. Industrial policy based only on relatedness may therefore fail to increase Italy's centrality. The method can be applied to any other country.

<p align="center"><img src="Plots/Italy product space.png" width="600" alt="Italy in the product space"></p>

## Repository structure

```
├── Paper - Revealing the constraints of Italy's position in the product space.pdf
├── Code/
│   ├── Data wrangling.R      # raw BACI → 4-digit export values by country
│   └── Analysis.R            # RCA, proximity matrix, network, centrality, diffusion simulations
├── Data/BACI/
│   ├── 4-digit HS92 BACI.csv                    # processed dataset used by Analysis.R
│   ├── Description 4-digits traded products.csv
│   ├── product_codes_HS92_V202401b.csv
│   ├── country_codes_V202401b.csv
│   └── Documentation.txt
├── Other/                    # saved network layouts (.rds) so the plots are reproducible
├── Plots/                    # all figures
└── Dis 3 final project.Rproj
```

## Reproducing the analysis

1. Open `Dis 3 final project.Rproj` in RStudio (paths use `here()`).
2. Install the packages:
   ```r
   install.packages(c("here", "dplyr", "tidyr", "stringr", "data.table", "igraph", "ggraph",
                      "EconGeo", "ggplot2", "ggpubr", "patchwork", "viridis", "gt", "webshot2"))
   ```
3. Run `Code/Analysis.R`. It starts from the processed file `Data/BACI/4-digit HS92 BACI.csv`, which is already included.
4. *(Optional)* To rebuild that file from scratch, download **BACI HS92, version 202401b, year 2022** from [CEPII](http://www.cepii.fr/CEPII/en/bdd_modele/bdd_modele_item.asp?id=37), place `BACI_HS92_Y2022_V202401b.csv` (about 500 MB, not tracked in this repo) in `Data/BACI/`, and run `Code/Data wrangling.R`.

## Main references

- Hidalgo, C. A., Klinger, B., Barabási, A.-L., & Hausmann, R. (2007). The product space conditions the development of nations. *Science*, 317(5837), 482–487.
- Hidalgo, C. A., & Hausmann, R. (2009). The building blocks of economic complexity. *PNAS*, 106(26), 10570–10575.
- Hausmann, R., Hwang, J., & Rodrik, D. (2007). What you export matters. *Journal of Economic Growth*, 12(1), 1–25.
- Gaulier, G., & Zignago, S. (2010). BACI: International trade database at the product-level. CEPII Working Paper 2010-23.

## Author

Riccardo Gilioli
