REAL FUNCTION EULER_EQN(x)

use params
implicit none

real(prec),intent(in)::x
real(prec)::con,lab
real(prec)::vals(2),vpm(ns)
integer::i,inds(2)

real(prec):: earnl,earnl0,earncap,taxes

if (jc<jr) then

	earnl0=w*eta(sc)*ep(tyc,jc)*gridl(lc)    
	earnl=earnl0-0.5*taup*MIN(maxSS,earnl0)  

	earncap=r*(grida(ac)+TrB)

	if (indext==1) then
	taxes=Tax2(a0(a0c),a1(a1c),a2,earnl+earncap)
	else
	taxes=Tax3(a0(a0c),a1(a1c),a2,tauk(taukc),earnl,earncap)
	end if

	lab=gridl(lc)
	con=(earnl0-taup*MIN(maxSS,earnl0)+(1.0+r)*(grida(ac)+TrB)-taxes-x)/(1.0+tauc)

elseif (jc>=jr) then

	earnl=0.0 
	earncap=r*(grida(ac)+TrB)

	if (indext==1) then
	taxes=Tax2(a0(a0c),a1(a1c),a2,earnl+earncap)
	else
	taxes=Tax3(a0(a0c),a1(a1c),a2,tauk(taukc),earnl,earncap)
	end if


	lab=0.0
	con=(SS+(1.0+r)*(grida(ac)+TrB)-taxes-x)/(1.0+tauc)


endif

call basefun(grida,na,x,vals,inds)
	do i=1,ns
		vpm(i)=vals(1)*vpfun(tyc,i,inds(1),jc+1)+vals(2)*vpfun(tyc,i,inds(2),jc+1)
	end do 

EULER_EQN = -marginal_utility(con,lab)+bbeta*surv(jc)*sum(vpm(1:ns)*pi(sc,1:ns)) 

ENDFUNCTION EULER_EQN