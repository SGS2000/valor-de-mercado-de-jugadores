# Análisis del valor de mercado de jugadores de fútbol
Datos y código del trabajo **"[Análisis del valor de mercado de jugadores de fútbol de élite](https://revistaingenieria.uda.cl/Publicaciones/360006.pdf)"**, publicado en la *[Revista de la Facultad de Ingeniería de la Universidad de Atacama](https://revistaingenieria.uda.cl/vistas/edicion.php?id=36)*, vol. 36 (2022), pp. 64-76 ([archivo](https://web.archive.org/web/20261005214100/https://revistaingenieria.uda.cl/Publicaciones/360006.pdf)).

[Presentado como póster en el XLIX Coloquio Argentino de Estadística](https://sgs2000.github.io/#/portafolio/posterfutbol).

**Autores:** Agustina Margaritis, Natalia Macchi, Román Tanducci, Santiago García Sánchez, Mgs. Javier Bussi y Dra. Lucía Andreozzi.
Escuela de Estadística, Facultad de Ciencias Económicas y Estadística, Universidad Nacional de Rosario (UNR), Argentina.

## Contenido del repositorio
 
| Archivo | Descripción |
|---|---|
| [`datos_junio2022.xlsx`](datos_junio2022.xlsx) | Base de datos utilizada en el trabajo, vigente al **15 de junio de 2022**. |
| [`WebScraping.R`](WebScraping.R) | Código en R para obtener los datos de sus fuentes originales. |
| [`LICENSE`](LICENSE) | Licencia MIT. |

## Herramientas

**Software**
- [R](https://www.R-project.org/) (version 4.1.3)
- [Microsoft Excel](https://excel.cloud.microsoft/es-es/)
- [Google Docs](https://docs.google.com/) / [Canva](https://www.canva.com/)

**Paquetes de R**
- [rvest](https://CRAN.R-project.org/package=rvest) / [xml2](https://cran.r-project.org/web/packages/xml2/index.html) / [downloader](https://cran.r-project.org/web/packages/downloader/index.html) (Web scraping)
- [tidyverse](https://www.tidyverse.org/) (Procesamiento y transformación de datos)
- [performance](https://easystats.github.io/performance/) (Análisis de residuos)
- [ggplot2](https://ggplot2.tidyverse.org/) / [RColorBrewer](https://cran.r-project.org/web/packages/RColorBrewer/index.html) / [modelr](https://modelr.tidyverse.org/) (Gráficos)

**Fuentes de datos**
- [Transfermarkt](https://www.transfermarkt.com/)
- [SalarySport](https://salarysport.com/)
- [Instagram](https://www.instagram.com/)

**Bibliografía**
- Disponible en el [siguiente enlace](https://linktr.ee/postergarciamacchimargaritis).

## Cómo citar
  
> Margaritis, A., Macchi, N., Tanducci, R., García Sánchez, S., Bussi, J., & Andreozzi, L. (2022). Análisis del valor de mercado de jugadores de fútbol de élite. *Revista de la Facultad de Ingeniería*, 36, 64-76.
 
```bibtex
@article{margaritis2022valor,
  title   = {An{\'a}lisis del valor de mercado de jugadores de f{\'u}tbol de {\'e}lite},
  author  = {Margaritis, Agustina and Macchi, Natalia and Tanducci, Rom{\'a}n and
             Garc{\'i}a S{\'a}nchez, Santiago and Bussi, Javier and Andreozzi, Luc{\'i}a},
  journal = {Revista de la Facultad de Ingenier{\'i}a},
  volume  = {36},
  pages   = {64--76},
  year    = {2022}
}
```
 
## Licencia
 
Distribuido bajo licencia [MIT](LICENSE).
