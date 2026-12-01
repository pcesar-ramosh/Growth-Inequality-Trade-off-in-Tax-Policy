 PROGRAM MAIN

use params

!use MSIMSL

implicit none


! Define grid on assets and labor

CALL GRID


! Define the preference

CALL PREFERENCE


! Define the demographics 

CALL DEMOGRAPHICS


! Define the labor productivity process

CALL LABOR


! Define grid for tax policies

CALL GRIDTAX


! Optimize over tax policies

CALL EVALUATE


! Save output for steady state tax maximization 

CALL OUTPUT


ENDPROGRAM MAIN
