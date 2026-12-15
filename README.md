# Dinámica de pérdida y transformación del bosque nativo – Chaco Seco Cordobés (2000–2024)

**Geospatial Data Analytics | Python · R · QGIS**

Análisis temporal y espacial de la evolución de la cobertura boscosa en la porción de la ecorregión del Chaco Seco correspondiente a la provincia de Córdoba, durante el período 2000–2024.

El proyecto busca cuantificar la pérdida de bosque nativo, identificar los principales destinos de las superficies transformadas y reconocer patrones temporales y territoriales en los procesos de cambio de cobertura del suelo.

## 1. Situación y problemática

La transformación de los ecosistemas naturales plantea la necesidad de comprender cómo evoluciona la cobertura del suelo, qué magnitud alcanzan los cambios y cómo se distribuyen territorialmente.

En el Chaco Seco cordobés, el análisis de la pérdida de bosque nativo requiere considerar no solamente la variación de la superficie forestal a lo largo del tiempo, sino también las transiciones hacia otras coberturas y las diferencias entre departamentos.

A partir de esta problemática, se desarrolló un análisis de datos geoespaciales para estudiar la evolución del bosque nativo durante el período 2000–2024.

## 2. Objetivo del análisis

- Cuantificar la evolución de la superficie boscosa entre 2000 y 2024.
- Identificar las principales transiciones desde bosque nativo hacia otras coberturas del suelo.
- Analizar la dinámica anual y acumulada de transformación.
- Comparar los cambios entre departamentos mediante indicadores absolutos y relativos.
- Identificar períodos de mayor transformación y posibles patrones de reactivación reciente.
- Representar espacialmente los resultados mediante mapas temáticos.

## 3. Desarrollo y metodología de trabajo

Se desarrolló un flujo de análisis de datos que comprende las siguientes etapas:

**1. Obtención e integración de datos**

- Descarga de información histórica de cobertura y uso del suelo de MapBiomas Argentina.
- Delimitación del área de estudio correspondiente al Chaco Seco en la provincia de Córdoba.
- Organización de la información para su comparación temporal y espacial.

**2. Procesamiento y transformación**

- Procesamiento y estructuración de los datos mediante Python y R.
- Clasificación y agrupación de categorías de cobertura.
- Cálculo de superficies por año y categoría.
- Identificación de transiciones entre bosque nativo y otras coberturas.

**3. Análisis temporal**

- Cálculo de pérdidas anuales y acumuladas.
- Evaluación de la permanencia y transformación de la cobertura boscosa.
- Identificación de períodos con diferentes intensidades de conversión.
- Análisis de los destinos de las superficies transformadas.

**4. Análisis espacial y territorial**

- Desagregación de resultados por departamento.
- Comparación de superficies transformadas en términos absolutos y relativos.
- Identificación de concentraciones territoriales de conversión hacia usos agrícolas.
- Elaboración de mapas temáticos en QGIS.

**5. Visualización y comunicación**

- Desarrollo de gráficos comparativos y evolutivos.
- Construcción de indicadores para resumir los principales cambios.
- Elaboración de mapas e infografías para comunicar los resultados.

## 4. Estructura del repositorio

El repositorio está organizado en tres carpetas principales, que reúnen los procesos de análisis, los productos cartográficos y la comunicación de resultados.

| Carpeta | Contenido |
|---|---|
| 📂 [scripts/](./scripts/) | Scripts desarrollados en Python y R para la limpieza, exploración, integración y procesamiento de datos, cálculo de indicadores y generación de resultados. |
| 📂 [mapas/](./mapas/) | Mapas temáticos que representan la variabilidad temporal y espacial de la cobertura boscosa y los procesos de transformación del territorio. |
| 📂 [informe/](./informe/) | Informe en PDF con los principales resultados, indicadores, gráficos, mapas y conclusiones del análisis. |

**[Consultar el informe completo de resultados (PDF)](./informe/Informe_resultados.pdf)**

## 5. Herramientas y tecnologías

| Herramienta | Aplicación |
|---|---|
| Python | Procesamiento, limpieza, transformación y análisis de datos |
| R | Análisis estadístico y evaluación de cambios |
| QGIS | Análisis espacial y elaboración de cartografía |
| MapBiomas | Fuente de datos de cobertura y uso del suelo |

## 6. Principales resultados

### Balance estructural del sistema

| Indicador | Resultado |
|---|---:|
| Superficie total del Chaco Seco | 16.937.687 ha |
| Cobertura de bosque en 2000 | 3.783.505 ha (22 %) |
| Cobertura de bosque en 2024 | 3.364.088 ha (19,9 %) |
| Reducción respecto del bosque inicial | 11,1 % |
| Bosque inicial que permanece en 2024 | 88,9 % |

### Dinámica de transformación

- **Permanencia:** entre el 96 % y el 98 % del bosque permanece como bosque en cada intervalo anual analizado.
- **Conversión:** se identificaron flujos anuales de transformación del orden del 2 % al 4 %.
- **Superficie transformada:** aproximadamente 60.000–150.000 ha anuales.
- **Conversión hacia agricultura:** entre 26.000 y 76.000 ha anuales.

### Evolución temporal

El análisis identificó una dinámica no lineal, caracterizada por tres fases:

- **Transformación inicial:** período de mayor conversión, con picos importantes durante los primeros años.
- **Desaceleración:** reducción de los flujos de transformación durante el período intermedio, particularmente entre 2008 y 2015.
- **Reactivación reciente:** incremento de las conversiones durante 2023–2024.

### Distribución espacial

La conversión de bosque nativo hacia usos agrícolas presentó una concentración territorial en los departamentos del norte provincial.

Se identificaron:

- Picos superiores a 15.000 ha anuales durante 2002–2005.
- Una desaceleración posterior.
- Una reactivación reciente en Sobremonte y Cruz del Eje, durante 2023–2024.

### Principales conclusiones

Los resultados muestran que la transformación del bosque nativo no siguió una trayectoria temporal uniforme. La dinámica estuvo caracterizada por períodos de distinta intensidad y una distribución espacial heterogénea.

Las transiciones identificadas estuvieron dominadas por usos productivos, principalmente agricultura y coberturas herbáceas, mientras que la expansión urbana tuvo una incidencia estructural marginal.

## 7. Infografía

La siguiente infografía sintetiza los principales indicadores, patrones temporales y resultados espaciales del análisis.

<img width="320" height="350" alt="Dinámica de pérdida de bosque en la ecorregión del Chaco Seco Cordobés" src="https://github.com/user-attachments/assets/c9d74dea-777c-42e3-9403-e7216a87952b" />

---

**Período de análisis:** 2000–2024

**Fuente de datos:** [MapBiomas Argentina](https://plataforma.argentina.mapbiomas.org/)

