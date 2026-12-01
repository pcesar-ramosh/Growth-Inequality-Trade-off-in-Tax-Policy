FUNCTION TAXFN(x)

! THIS FUNCTION COMPUTES THE TOTAL TAX 

use params

implicit none

real(prec),intent(in)::x
real(prec)::taxfn

real(prec):: earnl,earnl0,earncap,captax
real(prec):: dummy

!if ( ( x < 0.0 ) .and. (a1(a1c)>=0.0001) ) then
!	dummy=0.001 + x/(10.0**25)
!else
!	dummy=x
!endif 

dummy=x

Totinctax=0.0

do jc=1,J
 do tyc=1,nty
  do sc=1,ns
	do ac=1,na
		if (jc<jr) then
			earnl0=w*eta(sc)*ep(tyc,jc)*lfun(tyc,sc,ac,jc)    
			earnl=earnl0-0.5*taup*MIN(maxSS,earnl0)
		elseif (jc>=jr) then
			earnl0=0.0
			earnl=0.0 
		end if

		earncap=r*(grida(ac)+TrB)

		if (indext==1) then
			Totinctax=Totinctax+Nu(jc)*Phi(tyc,sc,ac,jc)*Tax2(a0(a0c),a1(a1c),dummy,earnl+earncap)
		else
			Totinctax=Totinctax+Nu(jc)*Phi(tyc,sc,ac,jc)*Tax3(a0(a0c),a1(a1c),dummy,tauk(taukc),earnl,earncap)
		end if

	end do
  end do
end do
end do


captax=tauk(taukc)*r*(Astart+TrStart)

taxfn=Govcons-tauc*C-Totinctax

ENDFUNCTION TAXFN