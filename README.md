# statmethods

[![Build Pendrive Deliverables](https://github.com/PipsaDevs/statmethods/actions/workflows/build-pendrive.yml/badge.svg)](https://github.com/PipsaDevs/statmethods/actions/workflows/build-pendrive.yml)
[![Download latest release](https://img.shields.io/badge/⬇️%20Descargar%20última%20versión-pendrive__ready-blue?style=flat-square)](https://github.com/PipsaDevs/statmethods/releases/latest/download/pendrive_ready.zip)
[![Documentation](https://img.shields.io/badge/docs-online-blue)](https://pipsadevs.github.io/statmethods/)
---


Yet another course at the ETSII in the UMA

hello teacher

> @inteltank1, saludando a nuestro querido profesor de Métodos Estadísticos

## Wadaheil is this
Básicamente este es el repositorio donde metemos todas las funciones que vamos viendo por las diapositivas del temario y no están implementadas nativamente en R.

## Estructura del paquete
Esto es un paquete de R, con lo cual, todos los archivos van a estar metidos en R/, y en función si la fórmula es de un capítulo u otro, pues está dentro de un archivo u otro.

Cada función que se define está acompañada con sus comentarios para que roxygen2 pueda generar documentación automáticamente (esto no hace falta que lo hagas, ya lo hace el pipeline automáticamente)

También tiene un generador de documentación que funciona con roxygen2, para consultar las funciones en el navegador en vez de Rstudio to chiquito.

## ¿Cómo usarlo de cara a los exámenes?

### Contenido
Cada vez que se hace un commit o se hace un merge a la rama main, se crea un artefacto, que contendrá todo lo que usarás para los exámenes.

Este artefacto contiene:
- El código fuente del paquete
- Paquete compilado en .zip y .tar.gz
- documentation.html, la página estática que contiene la documentación de todas las funciones
- load_all_fallback.R, un script de emergencia por si no puedes instalar el paquete en RStudio
- statmethods_ch1-3.R y statmethods_ch4-6.R, todo el código de los temas 1 a 3 y 4 a 6 en un solo archivo cada uno, listo para copiar y pegar: funciona sin el paquete y sin ningún otro archivo
- statmethods_ch1-3_nocomments.R y statmethods_ch4-6_nocomments.R, el mismo código pero sin ningún comentario, mucho más corto
- statmethods_wizard.R, el asistente `pipsa_wizard()` de los temas 4 a 6 con su guía de examen (`pipsa_exam_examples()`), que también funciona solo

### Antes del examen
Comprobaciones iniciales:
- Comprueba que puedes usar el paquete compilado en tu casa con RStudio
- Mira que el código que haya en main sea el correcto, y que todas las funciones estén documentadas

Pasos a seguir:
- Descarga el artefacto generado por la última ejecución del workflow
- Descomprime el zip en tu USB

### En el examen
- A través de Tools/Install new packages..., selecciona el .zip o el .tar.gz que hay en el pendrive
- Si no se instala, ejecuta el script load_all_fallback.R
- Si hay que entregar el código copiado en lugar de usar el paquete, abre statmethods_ch1-3.R o statmethods_ch4-6.R (o sus versiones _nocomments, más cortas), pega el archivo entero en un script nuevo y ejecútalo (pegarlo en la consola es muy lento)
- ¿No sabes qué función usar? `pipsa_wizard()` te pregunta paso a paso y parte de lo que sepas: el tema, qué pide el enunciado (si no lo sabes, marca los datos que te da y te sugiere los ejercicios que encajan; o escribe palabras del enunciado, como `contraste varianza`) y los datos. Al elegir el ejercicio te dice cuándo usarlo y sus trampas, y `?` en cualquier dato te da ejemplos de examen (`??`, la guía entera con el procedimiento a mano; también con `pipsa_exam_examples()`). Si ya sabes el tipo, dáselo con los datos en una línea, p. ej. `pipsa_wizard("ci", xbar = 5, n = 20, s = 2, conf = 0.95)`. Te dice qué función usar, por qué (z o t, Welch, aproximaciones...) y la llamada lista para pegar. No ejecuta nada
- Haz uso de todas las funciones que quieras
- IMPORTANTE: Antes de acabar el examen, usa la función bundle() por cada función de la librería que uses en la consola para generar código que no dependa de otras cosas del paquete
- Elimina las lineas que contengan `library(statmethods)`
