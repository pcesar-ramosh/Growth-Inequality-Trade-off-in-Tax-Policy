SUBROUTINE GRIDTAX

! THIS SUBROUTINE DEFINES GRID FOR TAX CODE

use params

implicit none


IF (indext.eq.1) THEN 

	na0		= 1
	na1		= 1
	ntauk	= 1

	mina0	= 0.258
	maxa0	= mina0

	mina1	= 0.768
	maxa1	= mina1

	mintauk	= 0.0
	maxtauk	= 0.0

ELSE

	na0		= 1
	na1		= 1
	ntauk	= 1

	mina0	= 0.13
	maxa0	= 0.13

	mina1	= 0.0
	maxa1	= 0.0

	mintauk	= 0.40
	maxtauk	= 0.40

ENDIF

ALLOCATE(matresul(na0,na1,ntauk,18))
ALLOCATE(a0(na0),a1(na1),tauk(ntauk))


do a0c=1,na0
	if (na0==1) then
		a0(a0c)=mina0
	else
		a0(a0c)=mina0+((a0c-1.0)/(na0-1.0))*(maxa0-mina0)
	end if
end do


do a1c=1,na1
	if (na1==1) then
		a1(a1c)=mina1
	else
		a1(a1c)=mina1+((a1c-1.0)/(na1-1.0))*(maxa1-mina1)
	end if
end do


do taukc=1,ntauk
	if (ntauk==1) then
		tauk(taukc)=mintauk
	else
		tauk(taukc)=mintauk+(maxtauk-mintauk)* ((taukc-1.0)/(ntauk-1.0))
	endif
end do


IF (indext.gt.1) THEN 
	print *, 'Grid for tax system'
	print '(a,20f8.4)', '   grid a0   ', a0
	print '(a,20f8.4)', '   grid a1   ', a1
	print '(a,20f8.4)', '   grid tauk ', tauk
ENDIF



ENDSUBROUTINE GRIDTAX