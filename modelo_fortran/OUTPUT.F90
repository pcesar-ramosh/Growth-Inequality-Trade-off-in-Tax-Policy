SUBROUTINE OUTPUT

! THIS SUBROUTINE SAVES OUTPUT IN A TEXT FILE

use params

implicit none

real(prec)::earnl,earnl0,earncap
real(prec),dimension(nty,ns,na,J):: inctaxfun,ktaxfun,ltaxfun, disttax

open(unit=1,file='grida.txt')
open(unit=2,file='nu.txt')

open(unit=12,file='distribution2.txt')
open(unit=13,file='vfunction2.txt')
open(unit=14,file='cfunction2.txt')
open(unit=15,file='afunction2.txt')
open(unit=16,file='lfunction2.txt')


open(unit=18,file='inctaxfunction2.txt')
open(unit=19,file='ktaxfunction2.txt')
open(unit=20,file='ltaxfunction2.txt')


open(unit=21,file='earnl0function2.txt')
open(unit=22,file='earnlfunction2.txt')
open(unit=23,file='earncapfunction2.txt')
open(unit=41,file='disttax.txt')


rewind(1)
rewind(2)

rewind(12)
rewind(13)
rewind(14)
rewind(15)
rewind(16)

rewind(18)
rewind(19)
rewind(20)

rewind(21)
rewind(22)
rewind(23)
rewind(41)


do ac=1,na
	write(1,fmt=*) grida(ac)	
enddo

do jc=1,J
	write(2,fmt=*) nu(jc)
enddo


do tyc=1,nty
	do sc=1,ns
		do jc=1,J
			do ac=1,na
				write(12,fmt=*) phi(tyc,sc,ac,jc)
				write(13,fmt=*) vfun(tyc,sc,ac,jc)
				write(14,fmt=*) cfun(tyc,sc,ac,jc)
				write(15,fmt=*) afun(tyc,sc,ac,jc)
				write(16,fmt=*) lfun(tyc,sc,ac,jc)
			enddo
		enddo
	enddo
enddo




! COMPUTE TAX BILLS

do jc=1,J
 do tyc=1,nty
  do sc=1,ns
	do ac=1,na
		if (jc<=jr) then
			earnl0=w*eta(sc)*ep(tyc,jc)*lfun(tyc,sc,ac,jc)  
            earnl=earnl0-0.5*taup*MIN(maxSS,earnl0)  
        elseif (jc>jr) then
        !elseif (jc>=jr) then
			earnl0=0.0
			earnl=0.0 
		end if

		earncap=r*(grida(ac)+TrB)

		write(21,fmt=*) jc, tyc, sc, earnl0
		write(22,fmt=*) earnl
		write(23,fmt=*) earncap


		if (indext==1) then
			inctaxfun(tyc,sc,ac,jc)=Tax2(a0(1),a1(1),a2,earnl+earncap)
			write(18,fmt=*) inctaxfun(tyc,sc,ac,jc)
		else
			inctaxfun(tyc,sc,ac,jc)=Tax3(a0(1),a1(1),a2,tauk(1),earnl,earncap)
			ktaxfun(tyc,sc,ac,jc)=tauk(1)*earncap		
			ltaxfun(tyc,sc,ac,jc)=Tax3(a0(1),a1(1),a2,tauk(1),earnl,0d0)
            disttax(tyc,sc,ac,jc)=Nu(jc)*Phi(tyc,sc,ac,jc)

			write(18,fmt=*) inctaxfun(tyc,sc,ac,jc)
			write(19,fmt=*) ktaxfun(tyc,sc,ac,jc)			
			write(20,fmt=*) ltaxfun(tyc,sc,ac,jc)
            write(41,fmt=*) disttax(tyc,sc,ac,jc)
		end if
	end do
  end do
 end do
end do

close(1)
close(2)

close(12)
close(13)
close(14)
close(15)
close(16)

close(18)
close(19)
close(20)

close(21)
close(22)
close(23)
close(41)


ENDSUBROUTINE OUTPUT
