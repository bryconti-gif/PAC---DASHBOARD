# Dashboard Gapminder — PAC
### ¿Cuánto explica el ingreso la longevidad? Dashboard de desarrollo humano (Gapminder,
  1952–2007)

**Equipo:** GRUPO 03

---

## 1. Objetivo y Accesos del Proyecto

Desarrollar un dashboard interactivo en **R y Shiny** usando la base **Gapminder** (1952–2007) para analizar la relación entre crecimiento económico, desigualdad y expectativa de vida.

* **Dashboard en vivo (shinyapps.io):** [https://gapminder-pac.shinyapps.io/PAC_DASHBOARD/](https://gapminder-pac.shinyapps.io/PAC_DASHBOARD/)
* **Informe completo (RPubs):** [https://rpubs.com/bryasi/dashi1](https://rpubs.com/bryasi/dashi1)

---
## 2. Imagen referencial del proyecto


<img width="1440" height="908" alt="img02_preston" src="https://github.com/user-attachments/assets/8e74ffb2-98fb-472d-990b-30835b1b04a3" />

---

## 3. Arquitectura del Proyecto

El desarrollo siguió un flujo reproducible y modularizado:

```text
├── app.R                # Interfaz de usuario (bslib) y lógica reactiva (shiny, plotly, DT)
├── R/
│   └── funciones.R      # Limpieza de datos, métricas ponderadas y funciones estadísticas
├── informe_PAC.Rmd      # Documentación técnica de 7 apartados publicada en RPubs
├── presentacion.Rmd     # Diapositivas ejecutivas (ioslides)
├── img/                 # Capturas de pantalla del dashboard
└── README.md            # Documentación principal del repositorio



