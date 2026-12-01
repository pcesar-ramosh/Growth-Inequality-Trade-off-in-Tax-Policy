SUBROUTINE DISTRIBUTION

! THIS SUBROUTINE COMPUTES STEADY STATE DISTRIBUTION OF ASSETS

use params
IMPLICIT NONE

real(prec), dimension(nty,ns,na,ns,na)::TT
integer::scc,acc,inds(2)
real(prec),dimension(2)::vals,help(J)
real(prec)::Trn(ns,J),Transagg1,Tr1,Transagg2,earnl,earnl0,earncap,probb(J)
real(prec)::earnings(nty,ns,na,J),logearnings(nty,ns,na,J)


! Initialize Distribution by Computing Distribution for first Generation

Phi=0.0

do tyc=1,nty
  do sc=1,ns
	Phi(tyc,sc,1,1)=measty(tyc)*pini(sc)
  end do
end do

! Loop to find distributions for generations 2 to J


do jc=2,J

	TT=0.0

  do tyc=1,nty
	do sc=1,ns				! Loop over States of productivity
		do ac=1,na			! Loop over old assets
			do scc=1,ns
				call basefun(grida,na,afun(tyc,sc,ac,jc-1),vals,inds)
				TT(tyc,scc,inds(1),sc,ac)=vals(1)*pi(sc,scc)
				TT(tyc,scc,inds(2),sc,ac)=vals(2)*pi(sc,scc)
			end do
		end do
	end do
  end do

  do tyc=1,nty
	do scc=1,ns
		do acc=1,na
			do sc=1,ns
				do ac=1,na
					Phi(tyc,scc,acc,jc)=Phi(tyc,scc,acc,jc)+Phi(tyc,sc,ac,jc-1)*TT(tyc,scc,acc,sc,ac)
				end do
			end do
		end do
	end do
  end do

end do


! Find Stationary Distribution over Asset Holdings


do ac=1,na
	do jc=1,J
		help(jc)=sum(Phi(1:nty,1:ns,ac,jc))
	end do
	ADis(ac)= sum( help *mu ) 
end do

if ( ADis(na) > 0.0 ) then
!	print*,'Enlarge Grid', ADis(na)
end if


if ( (sum(ADis(1:na)) > 1.01) .or. (sum(ADis(1:na))<0.99 )) then
	print*,'Should equal 1', sum(ADis(1:na))
	print *, 'ADis in DISTRIB.f90.'
	pause
end if

do jc=1,J
if ( (sum(Phi(1:nty,1:ns,1:na,jc)) > 1.001) .or. (sum(Phi(1:nty,1:ns,1:na,jc))<0.999 )) then
	print*,'Should equal 1', sum(Phi(1:nty,1:ns,1:na,jc))
	print *, 'Phi in DISTRIB.f90.'
	pause
end if
end do

! Find Aggregate Asset Holdings (end of Period)

do jc=1,J
	abar(jc)=0.0
	astartbar(jc)=0.0
	do tyc=1,nty
	abartype(jc,tyc)=0.0
	astartbartype(jc,tyc)=0.0
		do sc=1,ns
			abar(jc)=abar(jc)+ sum( Phi(tyc,sc,1:na,jc)*afun(tyc,sc,1:na,jc) ) 			
			astartbar(jc)=astartbar(jc)+ sum( Phi(tyc,sc,1:na,jc)*grida(1:na) )
			abartype(jc,tyc)=abartype(jc,tyc)+ sum( Phi(tyc,sc,1:na,jc)*afun(tyc,sc,1:na,jc) )/measty(tyc) 			
			astartbartype(jc,tyc)=astartbartype(jc,tyc)+ sum( Phi(tyc,sc,1:na,jc)*grida(1:na) )/measty(tyc)
        end do
	end do
end do


! Computing aggregate labor supply

do jc=1,J
	lbar(jc)=0.0
	do tyc=1,nty
	lbartype(jc,tyc)=0.0
	  do sc=1,ns
		lbar(jc)=lbar(jc)+ sum(eta(sc)*ep(tyc,jc)*Phi(tyc,sc,1:na,jc)*lfun(tyc,sc,1:na,jc))
		lbartype(jc,tyc)=lbartype(jc,tyc) + sum(eta(sc)*ep(tyc,jc)*Phi(tyc,sc,1:na,jc)*lfun(tyc,sc,1:na,jc))/measty(tyc)
	  end do
	end do
end do


do jc=1,J
	labar(jc)=0.0
	do tyc=1,nty
	labartype(jc,tyc)=0.0
	  do sc=1,ns
		labar(jc)=labar(jc)+ sum(Phi(tyc,sc,1:na,jc)*lfun(tyc,sc,1:na,jc))
		labartype(jc,tyc)=labartype(jc,tyc)+ sum(Phi(tyc,sc,1:na,jc)*lfun(tyc,sc,1:na,jc))/measty(tyc)
	  end do
	end do
end do


! Compute average hours worked

!hours=sum(Nu(1:jr-1)*labar(1:jr-1))/sum(Nu(1:jr-1))
hours=sum(Nu(1:jr)*labar(1:jr))/sum(Nu(1:jr))

! Compute Income Statistics over the Life Cycle

!do jc=1,jr-1
do jc=1,jr

	probb(jc)=0.0
	meanearn(jc)=0.0
	logmean(jc)=0.0
	varlogearn(jc)=0.0

	do tyc=1,nty
	meanearntype(jc,tyc)=0.0
	logmeantype(jc,tyc)=0.0

		do sc=1,ns
			do ac=1,na

				! Labor Income before taxes (this is what STY estimate their process on)
				earnings(tyc,sc,ac,jc)=eta(sc)*ep(tyc,jc)*lfun(tyc,sc,ac,jc)
				meanearn(jc)=meanearn(jc)+earnings(tyc,sc,ac,jc)*Phi(tyc,sc,ac,jc)
				meanearntype(jc,tyc)=meanearntype(jc,tyc)+earnings(tyc,sc,ac,jc)*Phi(tyc,sc,ac,jc)/measty(tyc)

				if ( earnings(tyc,sc,ac,jc) > 0.00001 ) then 
					
					logearnings(tyc,sc,ac,jc)=log(earnings(tyc,sc,ac,jc))
					logmean(jc)=logmean(jc)+logearnings(tyc,sc,ac,jc)*Phi(tyc,sc,ac,jc)
					logmeantype(jc,tyc)=logmeantype(jc,tyc)+logearnings(tyc,sc,ac,jc)*Phi(tyc,sc,ac,jc)/measty(tyc)
					probb(jc)=probb(jc)+Phi(tyc,sc,ac,jc)
					
				endif
		
			end do
		end do
	end do
	
	logmean(jc)=logmean(jc)/probb(jc)

	! Variance of Log-Earnings

	do tyc=1,nty
	varlogearntype(jc,tyc)=0.0
		do sc=1,ns
			do ac=1,na
				if ( ( earnings(tyc,sc,ac,jc) > 0.00001 ) .and. (Phi(tyc,sc,ac,jc) > 0.0) )then 
					varlogearn(jc)=varlogearn(jc)+ Phi(tyc,sc,ac,jc)*(logearnings(tyc,sc,ac,jc)-logmean(jc))**2.0
					varlogearntype(jc,tyc)=varlogearntype(jc,tyc)+ (Phi(tyc,sc,ac,jc)/measty(tyc))*(logearnings(tyc,sc,ac,jc)-logmeantype(jc,tyc))**2.0
				endif
			end do
		end do
	end do

	varlogearn(jc)=varlogearn(jc)/probb(jc)

end do

! Computing aggregate Consumption

do jc=1,J
	cbar(jc)=0.0
	do tyc=1,nty
	cbartype(jc,tyc)=0.0
		do sc=1,ns
		cbar(jc)=cbar(jc)+ sum(Phi(tyc,sc,1:na,jc)*cfun(tyc,sc,1:na,jc))
		cbartype(jc,tyc)=cbartype(jc,tyc)+ sum(Phi(tyc,sc,1:na,jc)*cfun(tyc,sc,1:na,jc))/measty(tyc)
	  end do
	end do
end do

! Computing total taxes paid

Totinctax=0.0
TotSStax=0.0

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
			Totinctax=Totinctax+Nu(jc)*Phi(tyc,sc,ac,jc)*Tax2(a0(a0c),a1(a1c),a2,earnl+earncap)
		else
			Totinctax=Totinctax+Nu(jc)*Phi(tyc,sc,ac,jc)*Tax3(a0(a0c),a1(a1c),a2,tauk(taukc),earnl,earncap)
        end if

		TotSStax=TotSStax+Nu(jc)*Phi(tyc,sc,ac,jc)*taup*MIN(maxSS,earnl0)

	end do
  end do
 end do
end do



LabS = sum( Nu(1:J)*lbar(1:J) )

As = sum( Nu(1:J)*abar(1:J) )

Astart = sum(Nu(1:J)*astartbar(1:J) )

Trstart = sum(Nu(1:J))*TrB

C = sum( Nu(1:J)*cbar(1:J) )

		
do jc=1,J
	do sc=1,ns
		Trn(sc,jc)=Nu(jc)*(1.0-surv(jc))*sum(Phi(1:nty,sc,1:na,jc)*afun(1:nty,sc,1:na,jc))
	end do
end do

Tr=0.0
Tr=(1.0+r)*sum(Trn)/(1.0+nn) 
Transagg=(1.0+r)*sum(Trn)

TrBn=(sum(Trn)/(1.0+nn))/sum(Nu) ! accidental bequests lump-sum transferred to each agent


SSn=TotSStax/sum(NU(jr:J))


! Save Distribution

open(unit=80,file='dis.txt')
do jc=1,J
	do sc=1,ns
		do ac=1,na
			write(80,fmt=*) grida(ac),Phi(1:nty,sc,ac,jc)
		end do
	end do
end do
close(80)


! Save Lifecycleprofiles

open(unit=60,file='lifecycle.txt')
do jc=1,J
	write(60,'(1i2,5f9.6)') jc,abar(jc),astartbar(jc),lbar(jc),labar(jc),cbar(jc)
end do
close(60)


open(unit=61,file='lifecycletype.txt')
do jc=1,J
	write(61,'(1i2,10f9.6)') jc,abartype(jc,:),astartbartype(jc,:),lbartype(jc,:),labartype(jc,:),cbartype(jc,:)
end do
close(61)


open(unit=62,file='lifecycleVariance.txt')
do jc=1,J
	write(62,'(1i2,f9.6)') jc,varlogearn(jc)
end do
close(62)


open(unit=63,file='lifecycleEarning.txt')
do jc=1,J
	write(63,'(1i2,f9.6)') jc,meanearn(jc)
end do
!write(63,'(3f9.6)') w,SUM(meanearn(1:jr-1))/(jr-1),DOT_PRODUCT(meanearn(1:jr-1),Nu(1:jr-1))/sum(Nu(1:jr-1))
write(63,'(3f9.6)') w,SUM(meanearn(1:jr))/(jr),DOT_PRODUCT(meanearn(1:jr),Nu(1:jr))/sum(Nu(1:jr))
close(63)


ENDSUBROUTINE DISTRIBUTION