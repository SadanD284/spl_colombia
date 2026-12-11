# spl_colombia

Paquete de R para analizar el potencial de **Sistemas Productivos Locales (SPL)** a nivel departamental en Colombia.

> **Estado:** en desarrollo inicial. Aún no hay funciones disponibles.

## Objetivo

Ofrecer herramientas reproducibles para identificar y caracterizar aglomeraciones productivas en los departamentos de Colombia, articulando información económica, territorial y empresarial. El paquete está pensado para uso docente (cursos de maestría, con ejecución en Google Colab) y para investigación en economía regional y urbana.

## Componentes previstos

1. **Perfil departamental.** PIB por actividad, empleo sectorial, comercio exterior, población y ruralidad, tejido empresarial, capital humano, pobreza y competitividad.
2. **Datos municipales.** Valor agregado municipal, empresas de Supersociedades (con foco en pymes) y flujos de carga (RNDC).
3. **Estadísticas de especialización y concentración.**
   - Departamentos: cociente de localización (LQ), SLQ e IEPT.
   - Municipios dentro del departamento elegido: I de Moran global y LISA.
4. **Articulación productiva potencial.** Matriz insumo-producto regionalizada (FLQ de Flegg) y red de empresas en el departamento.

## Instalación (cuando esté disponible)

```r
# install.packages("pak")
pak::pak("SadanD284/spl_colombia")
```

## Fuentes de información

DANE, Supersociedades, RUES, SNIES, ICFES, RNDC, entre otras fuentes oficiales de Colombia.

## Autor

Sadan, Universidad de Pamplona.
