# statmethods

[![Build Pendrive Deliverables](https://github.com/PipsaDevs/statmethods/actions/workflows/build-pendrive.yml/badge.svg)](https://github.com/PipsaDevs/statmethods/actions/workflows/build-pendrive.yml)
[![Download latest release](https://img.shields.io/badge/⬇️%20Descargar%20última%20versión-pendrive__ready-blue?style=flat-square)](https://github.com/PipsaDevs/statmethods/releases/latest/download/pendrive_ready.zip)
[![Documentation](https://img.shields.io/badge/docs-online-blue)](https://pipsadevs.github.io/statmethods/)
---


Yet another course at the ETSII in the UMA

hello teacher

> @inteltank1, saludando a nuestro querido profesor de Métodos Estadísticos

## Wadaheil is this
Este repositorio es el producto de horas que le hemos quitado a nuestro sueño, para vosotros jugadores. Es un paquete de R que se puede usar en los parciales y en las prácticas de laboratorio en la asignatura de Métodos Estadísticos, diseñado para que hasta el que no haya estudiado pueda sacar un notable.

## Estructura del paquete
Esto es un paquete de R, con lo cual, todos los archivos van a estar metidos en R/, y en función si la fórmula es de un capítulo u otro, pues está dentro de un archivo u otro.

Cada función que se define está acompañada con sus comentarios para que roxygen2 pueda generar documentación automáticamente (esto no hace falta que lo hagas, ya lo hace el pipeline automáticamente)

## ¿Cómo usarlo de cara a los exámenes?
### Contenido
Cada vez que se sube contenido a la rama principal, se genera un artefacto llamado pendrive_ready que contiene un zip listo para meterselo a un pendrive con las siguientes cosas:
- Un archivo `documentation.html`, réplica de [la página de documentación](https://pipsadevs.github.io/) para que se pueda usar en el examen sin necesidad de conexión a internet.
- El código fuente de este paquete (es decir, el repositorio tal cual)
- 2 Copias del paquete compilado para poder usarlo a modo de librería
- Los archivos `statmethods_ch1-3.R`, `statmethods_ch1-3_nocomments.R`, `statmethods_ch4-6.R` y `statmethods_ch4-6_nocomments.R`, cada uno con las fórmulas de cada bloque de R.
- El script `load_all_fallback.R`, capaz de cargar el paquete en el caso de que el entorno de examen no disponga de `Rtools`
- El script `statmethods_wizard.R`, conteniendo el wizard de todo el paquete

> [!IMPORTANT]
> Los archivos relacionados para cargar el paquete como librería funciónan, pero en la mayoría de exámenes el profesor va a pedir que el código no dependa de ninguna librería externa, así que se recomienda solamente usar estos scripts para hacer ejercicios en casa con un entorno propio.

### Pasos a seguir
El día de antes del examen de estadística (o laboratorio), se ha de descargar este zip conteniendo todos los elementos mencionados arriba.
En el examen harás lo siguiente:
- Abrir el html conteniendo toda la documentación; mucho mejor buscar funciónes por nombre y por caracteristicas que ponerte a adivinar en qué orden iban los parametros o qué parametros no aceptaba.
- En función del bloque, copiar un archivo de las fórmulas de R y pegarlos en cada ejercicio
- Si te ves en un apuro de no saber qué función usar, importa el archivo conteniendo el wizard y ejecútalo en RStudio.

> [!CAUTION]
> Ante la duda, NUNCA importes el paquete en el examen. Asegúrate de la persona que te corrija puede ejecutar el código sin que tenga que descargarse este paquete u otra cosa.

## ¿Cómo usarlo de cara a los ejercicios o para trabajar en casa?
Si quieres trabajar sobre este repositorio, puedes o bien descargarte el `pendrive_ready.zip` o clonar el repositorio.

### Si clonas el repositorio
Tenemos una pila de ejercicios subidos en la rama `exercises`, así que aprovéchate de los que ya tenemos!

Para generar el artefacto `pendrive_ready`, has de ejecutar el script [`make_pendrive.R`](./make_pendrive.R), y después seguir las instrucciones para el que se haya descargado el artefacto generado.

### Si te has descargado el artefacto generado
Una vez que ya hayas descargado el artefacto y lo hayas descomprimido, corre el script en R que le corresponda a tu sistema operativo:
```R
install.packages("statmethods_1.0.0.tar.gz")
# O, si estás en Windows...
install.packages("statmethods_1.0.0.zip")
```
¡Y listo! para usar la librería solamente tienes que importarla al principio de tu archivo:
```R
library(statmethods)
```
¡Suerte con 2º!
