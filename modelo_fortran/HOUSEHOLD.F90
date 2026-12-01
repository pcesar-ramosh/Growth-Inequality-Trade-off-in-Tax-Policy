SUBROUTINE HOUSEHOLD

! THIS SUBROUTINE SOLVES HOUSEHOLDS' PROBLEM

use params

implicit none

integer::nq,jj,maxfn,inds(2),pos(1)
real(prec)::vhelp(nl),ahelp(nl),lhelp(nl),chelp(nl),vphelp(nl)
real(prec)::amax,vm(ns),vals(2)
real(prec)::con,lab,earnl,earnl0,earncap,taxes,mtaxes
real(prec)::errel,errabs,MACHEP,lbound,ubound
real(prec)::conl,conh,vpml,vpmu
integer::maxfun,scc

real(prec), external :: zero, EULER_EQN

!external EULER_EQN

errel	= 0.0000001
errabs	= 0.00000001
MACHEP  = EPSILON(1.0D0) ! para precisión doble

afun	= 0.0
lfun	= 0.0
cfun	= 0.0
vfun	= 0.0
vpfun	= 0.0

! Value function of last generation

!do ac=1,na
!	earnl=0.0 
!	earncap=r*(grida(ac)+TrB)
!
!	if (indext==1) then
!		taxes=Tax2(a0(a0c),a1(a1c),a2,earnl+earncap)
!		mtaxes=MarTax2(a0(a0c),a1(a1c),a2,earnl+earncap)
!	else
!		taxes=Tax3(a0(a0c),a1(a1c),a2,tauk(taukc),earnl,earncap)
!		mtaxes=MarTax3(a0(a0c),a1(a1c),a2,tauk(taukc),earnl,earncap)
!	end if
!
!	lab=0.0
!	con=(SS+(1.0+r)*(grida(ac)+TrB)-taxes)/(1.0+tauc)
!
!	Vfun(1:nty,1:ns,ac,J)=U(con,lab)
!	lfun(1:nty,1:ns,ac,J)=lab
!	cfun(1:nty,1:ns,ac,J)=con
!	afun(1:nty,1:ns,ac,J)=0.0
!	vpfun(1:nty,1:ns,ac,J)=(1.0+r*(1.0-mtaxes))*marginal_utility(con,lab)

!end do

! Compute optimal policies for Households


!do nq=2,J
do nq=1,J
	jc=J-nq+1
	do tyc=1,nty
	  do sc=1,ns
		do ac=1,na

		!if (jc>=jr) then
        if (jc>jr) then    
			
			lfun(tyc,sc,ac,jc)=0.0
			
			lbound=blimit
			ubound=grida(na)

			earnl=0.0  
			earncap=r*(grida(ac)+TrB)

			if (indext==1) then
				taxes=Tax2(a0(a0c),a1(a1c),a2,earnl+earncap)
			else
				taxes=Tax3(a0(a0c),a1(a1c),a2,tauk(taukc),earnl,earncap)
			end if

			lab=0.0
			conl=(SS+(1.0+r)*(grida(ac)+TrB)-taxes-lbound)/(1.0+tauc)
			conh=(SS+(1.0+r)*(grida(ac)+TrB)-taxes-ubound)/(1.0+tauc)

			call basefun(grida,na,lbound,vals,inds) 
			vpml=0.0
			do scc=1,ns
				vpml=vpml+ bbeta*surv(jc)*pi(sc,scc)*( vals(1)*vpfun(tyc,scc,inds(1),jc+1) + vals(2)*vpfun(tyc,scc,inds(2),jc+1)) 
			end do

			call basefun(grida,na,ubound,vals,inds)

			vpmu=0.0
			do scc=1,ns
				vpmu=vpmu+ bbeta*surv(jc)*pi(sc,scc)*( vals(1)*vpfun(tyc,scc,inds(1),jc+1) + vals(2)*vpfun(tyc,scc,inds(2),jc+1)) 
			end do

			if ( marginal_utility(conl,lab) > vpml ) then
				amax=lbound
			elseif (marginal_utility(conh,lab) < vpmu) then
				amax=ubound
            else
				!maxfun=1000
				!call DZBREN(EULER_EQN,errabs,errel,lbound,ubound,maxfun)
                ubound = zero ( lbound, ubound, MACHEP, errabs, EULER_EQN ) !NEW
			amax=ubound
			endif

			afun(tyc,sc,ac,jc)=amax
			earnl=0.0
			earncap=r*(grida(ac)+TrB)

			if (indext==1) then
				taxes=Tax2(a0(a0c),a1(a1c),a2,earnl+earncap)
				mtaxes=MarTax2(a0(a0c),a1(a1c),a2,earnl+earncap)
			else
				taxes=Tax3(a0(a0c),a1(a1c),a2,tauk(taukc),earnl,earncap)
				mtaxes=MarTax3(a0(a0c),a1(a1c),a2,tauk(taukc),earnl,earncap)
			endif

			cfun(tyc,sc,ac,jc)=(SS+(1.0+r)*(grida(ac)+TrB)-taxes-amax)/(1.0+tauc)

			! Update Value function 

			call basefun(grida,na,amax,vals,inds)
			do jj=1,ns
				VM(jj)=vals(1)*Vfun(tyc,jj,inds(1),jc+1)+vals(2)*Vfun(tyc,jj,inds(2),jc+1)
			end do 
			vfun(tyc,sc,ac,jc)=U(cfun(tyc,sc,ac,jc),lfun(tyc,sc,ac,jc))+bbeta*surv(jc)*sum( VM(1:ns)*pi(sc,1:ns) ) 
			vpfun(tyc,sc,ac,jc)=(1.0+r*(1.0-mtaxes))*marginal_utility(cfun(tyc,sc,ac,jc),lfun(tyc,sc,ac,jc))
		
		
		else !jc<jr
		
		vhelp=umin
		do lc=1,nl

			lbound=blimit
			ubound=grida(na)

			earnl0=w*eta(sc)*ep(tyc,jc)*gridl(lc)    ! labor income before SS tax
			earnl=earnl0-0.5*taup*MIN(maxSS,earnl0)  ! labor income after SS tax paid by employer 
													 ! labor income tax base

			earncap=r*(grida(ac)+TrB)				 ! capital income tax base

			if (indext==1) then
				taxes=Tax2(a0(a0c),a1(a1c),a2,earnl+earncap)
			else
				taxes=Tax3(a0(a0c),a1(a1c),a2,tauk(taukc),earnl,earncap)
			end if

			lab=gridl(lc)

			conl=(earnl0-taup*MIN(maxSS,earnl0)+(1.0+r)*(grida(ac)+TrB)-taxes-lbound)/(1.0+tauc)
			conh=(earnl0-taup*MIN(maxSS,earnl0)+(1.0+r)*(grida(ac)+TrB)-taxes-ubound)/(1.0+tauc)
			
			call basefun(grida,na,lbound,vals,inds)
			vpml=0.0
			do scc=1,ns
				vpml=vpml+ bbeta*surv(jc)*pi(sc,scc)*( vals(1)*vpfun(tyc,scc,inds(1),jc+1) + vals(2)*vpfun(tyc,scc,inds(2),jc+1)) 
			end do

			call basefun(grida,na,ubound,vals,inds)
			vpmu=0.0
			do scc=1,ns
				vpmu=vpmu+ bbeta*surv(jc)*pi(sc,scc)*( vals(1)*vpfun(tyc,scc,inds(1),jc+1) + vals(2)*vpfun(tyc,scc,inds(2),jc+1)) 
			end do

			if ( marginal_utility(conl,lab) > vpml ) then
				amax=lbound
			elseif (marginal_utility(conh,lab) < vpmu) then
				amax=ubound
            else
				!maxfun=1000
				!call DZBREN(EULER_EQN,errabs,errel,lbound,ubound,maxfun)
                ubound = zero ( lbound, ubound, MACHEP, errabs, EULER_EQN ) !NEW
			amax=ubound
			endif

			! Solve for optimal asset policy

			ahelp(lc)=amax
			lhelp(lc)=gridl(lc)

			earnl0=w*eta(sc)*ep(tyc,jc)*gridl(lc)
            earnl=earnl0-0.5*taup*MIN(maxSS,earnl0)  

			earncap=r*(grida(ac)+TrB)

			if (indext==1) then
				taxes=Tax2(a0(a0c),a1(a1c),a2,earnl+earncap)
				mtaxes=MarTax2(a0(a0c),a1(a1c),a2,earnl+earncap)
			else
				taxes=Tax3(a0(a0c),a1(a1c),a2,tauk(taukc),earnl,earncap)
				mtaxes=MarTax3(a0(a0c),a1(a1c),a2,tauk(taukc),earnl,earncap)
			end if

			chelp(lc)=(earnl0-taup*MIN(maxSS,earnl0)+(1.0+r)*(grida(ac)+TrB)-taxes-ahelp(lc))/(1.0+tauc)

			call basefun(grida,na,ahelp(lc),vals,inds)

			do jj=1,ns
				VM(jj)=vals(1)*Vfun(tyc,jj,inds(1),jc+1)+vals(2)*Vfun(tyc,jj,inds(2),jc+1)
			end do 

			vhelp(lc)=U(chelp(lc),lhelp(lc))+bbeta*surv(jc)*sum( VM(1:ns)*pi(sc,1:ns) ) 
			vphelp(lc)=(1.0+r*(1.0-mtaxes))*marginal_utility(chelp(lc),lhelp(lc))

		
		end do
		
		! Check which l is best

		vfun(tyc,sc,ac,jc)=maxval(vhelp)
		pos=maxloc(vhelp)
		afun(tyc,sc,ac,jc)=ahelp(pos(1))
		lfun(tyc,sc,ac,jc)=lhelp(pos(1))
		cfun(tyc,sc,ac,jc)=chelp(pos(1))
		vpfun(tyc,sc,ac,jc)=vphelp(pos(1))

		endif
	  end do
   end do
  end do
end do

ENDSUBROUTINE HOUSEHOLD
