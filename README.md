# Señal perdida · Telco Customer Churn

<details>
<summary><b>🇬🇧 Read in English</b></summary>
<br>

**Lost Signal · Telco Customer Churn**


<p align="center">
  <a href="https://z2nlvx-n0taly-c0rdenas.shinyapps.io/telco-churn/"><img src="https://raw.githubusercontent.com/Nataly-Cardenas/Nataly-Cardenas/main/assets/proyectos/telco-shiny-en.svg" width="100%" alt="Lost signal: R Shiny dashboard"/></a>
</p>

<p align="center">
  <a href="https://z2nlvx-n0taly-c0rdenas.shinyapps.io/telco-churn/"><img src="https://img.shields.io/badge/Open%20dashboard-2044FA?style=for-the-badge&logo=rstudioide&logoColor=white" alt="Open dashboard"/></a>
  <img src="https://img.shields.io/badge/R%204.1+-0601AB?style=for-the-badge&logo=r&logoColor=white" alt="R 4.1+"/>
  <img src="https://img.shields.io/badge/Shiny-0601AB?style=for-the-badge&logo=rstudioide&logoColor=white" alt="Shiny"/>
  <a href="https://doi.org/10.5281/zenodo.24268653"><img src="https://img.shields.io/badge/DOI%20Zenodo-776EFE?style=for-the-badge&logo=zenodo&logoColor=white" alt="DOI Zenodo"/></a>
</p>

Interactive **R Shiny** dashboard to understand and anticipate customer churn at a telecommunications company. It walks through the full project: the data, the exploratory analysis, the preparation, the model comparison and our own model, **RegionalMAPEM**. It also predicts a customer's churn probability live with the 12 final models.

[![Dashboard cover](preview-desktop.png)](https://z2nlvx-n0taly-c0rdenas.shinyapps.io/telco-churn/)

## The four editions of the project

| Edition | What you will find | Live | Code |
|---|---|---|---|
| **Jupyter Book** | Experiments, our own model and the book in Python | [Open](https://nataly-cardenas.github.io/Telco_Churn_JBook/) | [Telco_Churn_JBook](https://github.com/Nataly-Cardenas/Telco_Churn_JBook) |
| **Bookdown** | The book, R edition | [Open](https://nataly-cardenas.github.io/Telco_Churn_Bookdown/) | [Telco_Churn_Bookdown](https://github.com/Nataly-Cardenas/Telco_Churn_Bookdown) |
| **Dash** | Python dashboard with live prediction | [Open](https://dash-telco-churn-ml.onrender.com/#inicio) | [Dash_Telco_Churn](https://github.com/Nataly-Cardenas/Dash_Telco_Churn) |
| **Shiny** (this repository) | R dashboard with live prediction | [Open](https://z2nlvx-n0taly-c0rdenas.shinyapps.io/telco-churn/) | [Shiny_Telco_Churn](https://github.com/Nataly-Cardenas/Shiny_Telco_Churn) |

## The problem

IBM's *Telco Customer Churn* dataset gathers, for 7,043 customers, the contracted services, account data and demographic profile, along with whether the customer cancelled the service in the last month. 26.5% of the customers churned.

The project aims to identify the customers most at risk of leaving and the factors associated with that risk, so retention campaigns can be targeted in time. It also evaluates, with a reproducible protocol, whether our own region-based combination model improves on the reference models.

> [!NOTE]
> **Main result:** RegionalMAPEM (log-loss 0.41127) ties with the best reference model, logistic regression with splines (0.41130). No statistical test finds a difference after Holm correction.

## Dashboard sections

| Section | Contents |
|---|---|
| **Home** | Interactive cover: a network of customers and a phone showing real customers with their churn probability |
| **Introduction** | Problem and relevance, research question, objectives, data sheet, project pipeline, theoretical framework, data dictionary, limitations and ethics |
| **Exploratory analysis** | Filters by split, contract, internet and tenure. Seven tabs: ETL and split, univariate, bivariate and multivariate analysis, missing values, summary, and a free explorer with CSV download |
| **Preprocessing** | Pipeline steps, cross-validation, ablation and base model |
| **Advanced modeling** | 112 configurations (7 models × 4 balancing techniques × 4 optimizers), calibration, optimizers, multi-fidelity, computational efficiency, statistical comparison and interpretability (SHAP and LIME) |
| **Final models** | Leaderboard, live prediction (calibrated probability, alert threshold, 90% conformal set and SHAP explanation), diagnostics, global interpretability, statistical comparison (Friedman, Nemenyi and 223 contrasts with Holm), original model and model card |
| **Conclusions** | Verdict on requirements R1, R2 and R3, findings, limitations, next steps, reproducibility and paper |
| **Authors** | Team and project resources |

The dashboard is available in Spanish and English, has light and dark modes, and includes **Antena**, an assistant that answers questions about the project and each section.

## The models

The 12 final models were trained on the 5,634 development customers: eleven reference models calibrated with Platt, and RegionalMAPEM. The reference models are logistic regression, logistic regression with splines, KNN, Naive Bayes, decision tree, Random Forest, XGBoost, LightGBM, CatBoost, HistGradientBoosting and SVM.

**RegionalMAPEM** combines the probabilities of the eleven models with weights that change with the customer's region. The regions come from a Gaussian mixture on principal components, and the weights are estimated by maximum a posteriori with EM, with a Dirichlet prior that pulls them towards the global weights.

The trained models are in `artifacts/`, and `src/modelos.R` evaluates them directly in R for live prediction. The dashboard does not train models: it only loads them.

## How to run it

R 4.1 or later is required.

```r
source("install.R")   # installs the packages, only once
shiny::runApp()
```

To publish it on shinyapps.io:

```r
rsconnect::deployApp(appName = "telco-churn")
```

## Repository structure

```text
app.R                    entry point
src/
  app_ui.R, app_server.R   top bar, filters, footer and server logic
  pages_eda.R              cover, introduction and exploratory analysis
  pages_model*.R           preprocessing and advanced modeling
  pages_modelos_ml.R       final models and live prediction
  pages_other.R            conclusions and authors
  modelos.R                model loading, prediction and SHAP
  plots.R, components.R    charts, tables and controls
  analytics.R, eda.R       data, cohorts and statistical tests
  chatbot.R, i18n.R        assistant and translation
artifacts/               the 12 final models and their metadata
data/                    original data, experiment results, model card and data statement
www/                     styles, animations and images
tests/                   automated tests
```

## Tests

```r
testthat::test_dir("tests/testthat")
```

The tests check:
- that the model predictions match those of the experiment;
- input data validation;
- that every page renders in both languages;
- the exploratory analysis figures, the translations and the color palette.

## Data

[Telco Customer Churn](https://www.kaggle.com/datasets/blastchar/telco-customer-churn): IBM sample dataset, published on Kaggle for educational and demonstration use. It contains no real personal information.

## Authors

- **Laura S. Rivera Figueredo** · [GitHub](https://github.com/lauraformore)
- **Natalý A. Cárdenas Izaquita** · [GitHub](https://github.com/Nataly-Cardenas)

Data Science, Universidad del Norte, Barranquilla, Colombia.

</details>

<details open>
<summary><b>🇪🇸 Español</b></summary>
<br>

<p align="center">
  <a href="https://z2nlvx-n0taly-c0rdenas.shinyapps.io/telco-churn/"><img src="https://raw.githubusercontent.com/Nataly-Cardenas/Nataly-Cardenas/main/assets/proyectos/telco-shiny.svg" width="100%" alt="Señal perdida: dashboard en R Shiny"/></a>
</p>

<p align="center">
  <a href="https://z2nlvx-n0taly-c0rdenas.shinyapps.io/telco-churn/"><img src="https://img.shields.io/badge/Abrir%20dashboard-2044FA?style=for-the-badge&logo=rstudioide&logoColor=white" alt="Abrir dashboard"/></a>
  <img src="https://img.shields.io/badge/R%204.1+-0601AB?style=for-the-badge&logo=r&logoColor=white" alt="R 4.1+"/>
  <img src="https://img.shields.io/badge/Shiny-0601AB?style=for-the-badge&logo=rstudioide&logoColor=white" alt="Shiny"/>
  <a href="https://doi.org/10.5281/zenodo.24268653"><img src="https://img.shields.io/badge/DOI%20Zenodo-776EFE?style=for-the-badge&logo=zenodo&logoColor=white" alt="DOI Zenodo"/></a>
</p>

Dashboard interactivo en **R Shiny** para entender y anticipar el abandono de clientes de una empresa de telecomunicaciones. Recorre el proyecto completo: los datos, el análisis exploratorio, la preparación, la comparación de modelos y el modelo propio **RegionalMAPEM**. Además permite predecir en vivo la probabilidad de abandono de un cliente con los 12 modelos finales.

[![Portada del dashboard](preview-desktop.png)](https://z2nlvx-n0taly-c0rdenas.shinyapps.io/telco-churn/)

## Las cuatro ediciones del proyecto

| Edición | Qué encuentras | Ver en línea | Código |
|---|---|---|---|
| **Jupyter Book** | Experimentos, modelo propio y libro en Python | [Abrir](https://nataly-cardenas.github.io/Telco_Churn_JBook/) | [Telco_Churn_JBook](https://github.com/Nataly-Cardenas/Telco_Churn_JBook) |
| **Bookdown** | El libro, edición en R | [Abrir](https://nataly-cardenas.github.io/Telco_Churn_Bookdown/) | [Telco_Churn_Bookdown](https://github.com/Nataly-Cardenas/Telco_Churn_Bookdown) |
| **Dash** | Dashboard en Python con predicción en vivo | [Abrir](https://dash-telco-churn-ml.onrender.com/#inicio) | [Dash_Telco_Churn](https://github.com/Nataly-Cardenas/Dash_Telco_Churn) |
| **Shiny** (este repositorio) | Dashboard en R con predicción en vivo | [Abrir](https://z2nlvx-n0taly-c0rdenas.shinyapps.io/telco-churn/) | [Shiny_Telco_Churn](https://github.com/Nataly-Cardenas/Shiny_Telco_Churn) |

## El problema

El conjunto *Telco Customer Churn* de IBM reúne, para 7,043 clientes, los servicios contratados, los datos de la cuenta y el perfil demográfico, junto con si el cliente canceló el servicio en el último mes. El 26.5 % de los clientes abandonó.

El proyecto busca identificar a los clientes con más riesgo de irse y los factores asociados a ese riesgo, para dirigir las campañas de retención a tiempo. También evalúa, con un protocolo reproducible, si un modelo propio de combinación por regiones mejora a los modelos de referencia.

> [!NOTE]
> **Resultado principal:** RegionalMAPEM (log-loss 0.41127) empata con el mejor modelo de referencia, la regresión logística con splines (0.41130). Ninguna prueba estadística encuentra diferencia tras la corrección de Holm.

## Secciones del dashboard

| Sección | Contenido |
|---|---|
| **Inicio** | Portada interactiva: una red de clientes y un celular que muestra clientes reales con su probabilidad de abandono |
| **Introducción** | Problema y relevancia, pregunta de investigación, objetivos, ficha de los datos, pipeline del proyecto, marco teórico, diccionario de variables, limitaciones y ética |
| **Análisis exploratorio** | Filtros por partición, contrato, internet y antigüedad. Siete pestañas: ETL y partición, análisis univariado, bivariado y multivariado, valores faltantes, resumen, y un explorador libre con descarga en CSV |
| **Preprocesamiento** | Pasos del pipeline, validación cruzada, ablación y modelo base |
| **Modelado avanzado** | 112 configuraciones (7 modelos × 4 balanceos × 4 optimizadores), calibración, optimizadores, multifidelidad, eficiencia computacional, comparación estadística e interpretabilidad (SHAP y LIME) |
| **Modelos finales** | Tabla de líderes, predicción en vivo (probabilidad calibrada, umbral de alerta, conjunto conforme al 90 % y explicación SHAP), diagnóstico, interpretabilidad global, comparación estadística (Friedman, Nemenyi y 223 contrastes con Holm), modelo original y ficha del modelo |
| **Conclusiones** | Veredicto sobre los requisitos R1, R2 y R3, hallazgos, limitaciones, próximos pasos, reproducibilidad y paper |
| **Autoras** | Equipo y recursos del proyecto |

El dashboard está en español e inglés, tiene modo claro y oscuro, e incluye a **Antena**, un asistente que responde preguntas sobre el proyecto y cada sección.

## Los modelos

Los 12 modelos finales se entrenaron con los 5,634 clientes de desarrollo: once modelos de referencia calibrados con Platt y RegionalMAPEM. Los modelos de referencia son regresión logística, regresión logística con splines, KNN, Naive Bayes, árbol de decisión, Random Forest, XGBoost, LightGBM, CatBoost, HistGradientBoosting y SVM.

**RegionalMAPEM** combina las probabilidades de los once modelos con pesos que cambian según la región del cliente. Las regiones salen de una mezcla gaussiana sobre componentes principales, y los pesos se estiman por máxima posterior con EM, con un prior de Dirichlet que los acerca a los pesos globales.

Los modelos entrenados están en `artifacts/`, y `src/modelos.R` los evalúa directamente en R para la predicción en vivo. El dashboard no entrena modelos: solo los carga.

## Cómo ejecutarlo

Requiere R 4.1 o superior.

```r
source("install.R")   # instala los paquetes una sola vez
shiny::runApp()
```

Para publicarlo en shinyapps.io:

```r
rsconnect::deployApp(appName = "telco-churn")
```

## Estructura del repositorio

```text
app.R                    punto de entrada
src/
  app_ui.R, app_server.R   barra, filtros, pie y lógica del servidor
  pages_eda.R              portada, introducción y análisis exploratorio
  pages_model*.R           preprocesamiento y modelado avanzado
  pages_modelos_ml.R       modelos finales y predicción en vivo
  pages_other.R            conclusiones y autoras
  modelos.R                carga de los modelos, predicción y SHAP
  plots.R, components.R    gráficas, tablas y controles
  analytics.R, eda.R       datos, cohortes y pruebas estadísticas
  chatbot.R, i18n.R        asistente y traducción
artifacts/               los 12 modelos finales y sus metadatos
data/                    datos originales, resultados del experimento, ficha del modelo y de los datos
www/                     estilos, animaciones e imágenes
tests/                   pruebas automáticas
```

## Pruebas

```r
testthat::test_dir("tests/testthat")
```

Las pruebas comprueban:
- que las predicciones de los modelos coincidan con las del experimento;
- la validación de los datos de entrada;
- que todas las páginas se generen en ambos idiomas;
- las cifras del análisis exploratorio, las traducciones y la paleta de colores.

## Datos

[Telco Customer Churn](https://www.kaggle.com/datasets/blastchar/telco-customer-churn): conjunto de muestra de IBM, publicado en Kaggle, para uso educativo y de demostración. No contiene información personal real.

## Autoras

- **Laura S. Rivera Figueredo** · [GitHub](https://github.com/lauraformore)
- **Natalý A. Cárdenas Izaquita** · [GitHub](https://github.com/Nataly-Cardenas)

Ciencia de Datos, Universidad del Norte, Barranquilla, Colombia.

</details>
