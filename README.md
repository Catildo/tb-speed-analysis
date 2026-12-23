# TB-Speed — Análise da coorte aninhada

**Study title:** Diagnostic Classification and 6-Month Treatment Outcome of Children with Presumptive TB in 6 High-Burden Countries: A Prospective Nested Cohort from the TB-Speed Decentralization Study

---

## Estrutura do repositório

- `R/` — scripts de análise (públicos, sem dados individuais)
- `config/config.example.R` — template de configuração
- `data/` — CSV exportados do REDCap (**não versionados**)
- `output/` — resultados agregados (**não versionados**)

---

## Como executar

1. Copiar `config/config.example.R` → `config/config.R` e ajustar caminhos
2. Colocar os CSV do REDCap em `data/`
3. Correr por ordem:

```r
source("R-00_setup.R")
source("R-01_load_data.R")
source("R-02_prepare_main.R")
source("R-03_prepare_cohort.R")
source("R-04_derive_variables.R")
source("R-05_checks.R")
