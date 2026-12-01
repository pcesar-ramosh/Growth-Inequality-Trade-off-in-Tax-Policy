SUBROUTINE GRID

! THIS SUBROUTINE DEFINES GRID FOR INDIVIDUAL ASSET HOLDING

use params
implicit none

real(prec),parameter::scale=75.0,curv=2.5
real(prec)::step

grida(1)=blimit

do ac=2,na
	grida(ac)=grida(1)+scale*((ac-1.0)/(na-1.0))**curv
end do


gridl(1)=0.15
step=maxl/(nl-1.0)

do lc=2,nl
	gridl(lc)=gridl(1)+(lc-1)*step
end do

ENDSUBROUTINE GRID