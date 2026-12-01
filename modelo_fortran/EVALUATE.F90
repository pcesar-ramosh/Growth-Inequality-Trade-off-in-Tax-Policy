 SUBROUTINE EVALUATE

use params

implicit none

external resid

real(prec):: minwel,socwelf,guesr,guesN,guesa2,guesB,guesS,fu
REAL(PREC):: socwelf_U,socwelf_L,socwelf_H
REAL(PREC):: con,lab



! Initialize value function and policy functions

fu=0.35

do tyc=1,nty
	do sc=1,ns
		do ac=1,na
			do jc=1,J
				vfun(tyc,sc,ac,jc)=0.0
				cfun(tyc,sc,ac,jc)=eta(sc)*fu
				afun(tyc,sc,ac,jc)=grida(ac)
				lfun(tyc,sc,ac,jc)=fu
			end do
		end do
	end do
end do

! Loop of policies to evaluate

minwel  = -10e+12
matresul= 0.0


do a0c = 1,na0
  do a1c = 1,na1
	do taukc=1,ntauk

	! Initial guess
	if (ind_pref==1) then ! NON-SEPARABLE

		guesr	= 0.09
		guesN	= 17.0
		guesa2	= 0.00
		guesB	= 0.027
		guesS	= 0.0

	else ! SEPARABLE

		guesr	= 0.09
		guesN	= 12.0
		guesa2	= 0.00
		guesB	= 0.04
		guesS	= 0.0

	end if

	CALL NEWTON(resid,guesr,guesN,guesa2,guesB,guesS)

	socwelf=0.0
	do jc=1,J
		socwelf=socwelf+Nu(jc)*sum(phi(1:nty,1:ns,1:na,jc)*vfun(1:nty,1:ns,1:na,jc))
	end do

	! EX-ANTE
	socwelf2=sum(phi(1:nty,1:ns,1:na,1)*vfun(1:nty,1:ns,1:na,1))

	! LOW and HIGH
	socwelf_L=sum(phi(1,1:ns,1:na,1)*vfun(1,1:ns,1:na,1))
	socwelf_H=sum(phi(2,1:ns,1:na,1)*vfun(2,1:ns,1:na,1))

	! UTILITALIAN 
	socwelf_U=0.0
	do tyc=1,nty
		do sc=1,ns
			do ac=1,na
				do jc=1,J
					con=cfun(tyc,sc,ac,jc)
					lab=lfun(tyc,sc,ac,jc)

					socwelf_U=socwelf_U+ &
					 phi(tyc,sc,ac,jc) * &
					 Nu(jc)/sum(Nu) * &
					 (1.0/(1.0-sigma))*( ( (con**gamma)*((1.0-lab)**(1.0-gamma)) )**(1.0-sigma) )
				end do
			end do
		end do
	end do

	! Save Welfare measure
	open(unit=50,file='values.txt')
	write(50,fmt=*) vfun(1,1:ns,1,1)
	close(50)

	! Measures of Inequality
	do jc=1,J
		phitot(1:nty,1:ns,1:na,jc)=mu(jc)*phi(1:nty,1:ns,1:na,jc)
	end do
	if ( ( sum(phitot) < 0.999 ) .or. ( sum(phitot) > 1.001 ) ) then
		print*,sum(phitot),' should be one'
	end if
	PRINT *, ' ' 
	print '(a)','COMPUTED AN EQUILIBRIUM FOR THE TAX SYSTEM:'
	if (indext.eq.1) then
		print '(a,4f15.5)', "  [a0,a1,a2] ", a0(a0c),a1(a1c),a2
	else
		print '(a,4f15.5)', "  [tauk,a0,a1,a2] ", tauk(taukc),a0(a0c),a1(a1c),a2
	endif



	matresul(a0c,a1c,taukc,1)=a0(a0c)
	matresul(a0c,a1c,taukc,2)=a1(a1c)
	matresul(a0c,a1c,taukc,3)=a2
	matresul(a0c,a1c,taukc,4)=tauk(taukc)
	matresul(a0c,a1c,taukc,5)=r
	matresul(a0c,a1c,taukc,6)=w
	matresul(a0c,a1c,taukc,7)=K
	matresul(a0c,a1c,taukc,8)=C
	matresul(a0c,a1c,taukc,9)=Y
	matresul(a0c,a1c,taukc,10)=N				
	matresul(a0c,a1c,taukc,11)=hours							! Average Hours Worked
	matresul(a0c,a1c,taukc,12)=Totinctax/(Y-delta*As/(1.0+nn))	! Average Tax Rate
	matresul(a0c,a1c,taukc,13)=Govcons/Y						! Government Share of GDP
	matresul(a0c,a1c,taukc,14)=socwelf 		
	matresul(a0c,a1c,taukc,15)=socwelf2		
	matresul(a0c,a1c,taukc,16)=socwelf_U
	matresul(a0c,a1c,taukc,17)=socwelf_L						
	matresul(a0c,a1c,taukc,18)=socwelf_H

	if ( matresul(a0c,a1c,taukc,12)>minwel ) then

	opttax(1)=matresul(a0c,a1c,taukc,1)
	opttax(2)=matresul(a0c,a1c,taukc,2)
	opttax(3)=matresul(a0c,a1c,taukc,3)
	opttax(4)=matresul(a0c,a1c,taukc,4)

	optr=r
	optw=w
	optN=N
	optK=K
	optphi=phi
	optvfun=vfun
	optcfun=cfun
	optafun=afun
	optlfun=lfun
	minwel=matresul(a0c,a1c,taukc,12)
	opttax(5)=minwel
	else
	end if

	guesr=r
	guesN=N
	guesa2=a2
	guesB=TrBn
	guesS=SSn

	end do ! taukc
  end do ! a1c
end do ! a0c


open(unit=50,file='Taxoutput.txt')

do a0c=1,na0
  do a1c=1,na1
	do taukc=1,ntauk
      write(50,'(f20.10)') matresul(a0c,a1c,taukc,:)
	enddo
  enddo
enddo

close(50)

ENDSUBROUTINE EVALUATE
