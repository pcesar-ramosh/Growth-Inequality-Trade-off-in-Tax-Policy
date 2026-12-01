SUBROUTINE RESID(x1,x2,x3,x4,x5,fv1,fv2,fv3,fv4,fv5)

! THIS SUBROUTINE COMPUTES THE ERRORS FROM ITERATIONS

use params

implicit none

real(prec),intent(in):: x1,x2,x3,x4,x5
real(prec),intent(out):: fv1,fv2,fv3,fv4,fv5

r   = x1
N   = x2
a2  = x3
TrB = x4 
SS  = x5 

K = N*( (alpha*TFP) / (r+delta) )**(1.0/(1.0-alpha))        ! Capital Stock
Y = TFP*(K**alpha)*(N**(1.0-alpha))					        ! Aggregate Output
w = (1.0-alpha)*Y/N											! Wages


maxSS = maxSSrat*Y/sum(Nu) 


! Solve the Household Problem

CALL HOUSEHOLD


! Find stationary Distribution

CALL DISTRIBUTION


! Compute residuals of functions we want to set to zero

fv1=As-K*(1.0+nn)
fv2=LabS-N
fv3=Govcons-tauc*C-Totinctax
fv4=TrB-TrBn
fv5=SS-SSn


! Goods Market Clearing

Y	 = TFP * (K**alpha) * (LabS**(1.0-alpha))	
exdem=( C + As - (1.0-delta)*K + Govcons - Y )


ENDSUBROUTINE RESID