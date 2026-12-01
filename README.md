# Growth-Inequality Trade-off in Tax Policy: A Heterogeneous Agents Approach

Codigo de replicacion del modelo de generaciones traslapadas con agentes heterogeneos utilizado en el documento (Monzon, Ramos y Romero).

## Origen del codigo

El codigo se basa en el programa en Fortran de Conesa, Kitao y Krueger (2009), "Taxing Capital? Not a Bad Idea After All!", American Economic Review, 99(1). Se adapto a la economia boliviana (demografia, perfil de productividad por edad, proceso de productividad y calibracion) y a impuestos proporcionales. Se mantiene la licencia original en `modelo_fortran/LICENSE.txt`.

## Contenido

- `modelo_fortran/`: codigo fuente del modelo (Fortran 90/77) y archivo `GHQUAD.DAT`.
- `resultados_benchmark/`: resultados del escenario base y perfiles de ciclo de vida de los experimentos de +-3 puntos porcentuales en el impuesto al ingreso laboral (`sim1`, `sim2`) y en el impuesto al consumo (`sim1c`, `sim2c`).
- `scripts/calculos_modelo.R`: calculos de distribucion del ingreso y graficos de ciclo de vida.
- `scripts/cev_bienestar.py`: calculo de la variacion equivalente en consumo (Seccion 5.6 del documento).

## Compilacion y ejecucion

El modelo se compilo con Intel Fortran (Visual Studio). Primero debe compilarse el modulo `PARAMS.F90` y luego el resto de los archivos, por ejemplo:

```
ifx /O2 PARAMS.F90 brent.f90 Fputil.f Markov.f GRID.F90 PREFERENCE.F90 DEMOGRAPHICS.F90 LABOR.F90 GRIDTAX.F90 TAXFN.F90 EULER_EQN.F90 HOUSEHOLD.F90 DISTRIBUTION.F90 RESID.F90 NEWTON.F90 EVALUATE.F90 OUTPUT.F90 MAIN.F90 /exe:main.exe
```

El programa escribe los resultados en archivos de texto (`Taxoutput.txt`, funciones de politica, distribucion y perfiles de ciclo de vida). La solucion de cada escenario toma un tiempo considerable.

## Parametros de los experimentos

- Impuesto al consumo: `tauc` en `PARAMS.F90` (base 0.20).
- Impuesto al ingreso laboral: `mina0` y `maxa0` en `GRIDTAX.F90` (base 0.13).
- Impuesto al ingreso de capital: `mintauk` y `maxtauk` en `GRIDTAX.F90` (base 0.40).
- Preferencias: `ind_pref` en `PREFERENCE.F90` (1 = no separables, 2 = separables).

El gasto de gobierno (`govconsNS`) se mantiene fijo y el presupuesto se equilibra con el componente de suma fija `a2`, que en el escenario base es negativo (transferencia).

## Nota

Esta es una version de referencia del codigo. Se continuara mejorando y optimizando en trabajos posteriores.
