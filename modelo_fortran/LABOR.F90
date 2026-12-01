SUBROUTINE LABOR

! THIS SUBROUTINE DEFINES THE STOCHASTIC PROCESS FOR LABOR PRODUCTIVITY

use params

!use MSIMSL

implicit none


real(prec)::pilab(ns,jr-1)
real(prec)::stdlel(jr-1)
real(prec)::iden(ns,ns)

! endowment process parameters

real(prec):: rho
real(prec):: sigmaeps
real(prec):: sigma2alpha


if (ns==1) then
	eta=1.0d0
	pi=1.0d0
	pini=1.0d0
	go to 200
else
end if


nvar=1
nval(1)=ns
nsm=ns

if (ind_pref==1) then ! NON-SEPARABLE
		
	sigma2alpha= 0.120
	rho=0.97
	sigmaeps=.105
		
else if (ind_pref==2) then ! SEPARABLE

	sigma2alpha= 0.14
	rho=0.97
	sigmaeps=.115

end if

allocate(mstae(ns**nvar))	
allocate(mstates(ns**nvar))
allocate(mprobs(ns**nvar,ns**nvar)) 

theta(1)=0.0
theta(2)=rho
theta(3)=(sigmaeps*(1.0-rho**2)**(1/2))**2

call markov
pistat=mstae(1:ns)
eta=mstates(1:ns)
pi=mprobs(1:ns,1:ns)

open(unit=82,file='markov_discret.txt')
do sc=1,ns
    write(82,'(1i2,10f9.6)') sc, mprobs(sc,1:ns), mstae(sc), mstates(sc)
end do
close(82)

eta=exp(eta)
eta=eta/(sum(pistat*eta))    ! normalization of e
						     ! e are ordered e1<e2...<en

! Determine the initial Distribution of Labor Productivities

! A: Fixed Effects: sigma**2_alpha=0.247

ep(1,1:J)=exp(-sqrt(sigma2alpha))*ephansen(1:J)
ep(2,1:J)=exp(sqrt(sigma2alpha))*ephansen(1:J)



! B: Initialization of the Persistent/Transitory Component
! From STY (2000), Figure 2
! The variance of log income at 25 is 0.2735 and at age 60 is about 0.9
! From the permanent component we get a variance of 0.242
! Use the variable "weight" to make the process as persistent as the consinuous time
! process (since Tauchen does not get the presistence OK). Since variance increase almost
! linearly with age, need persitence close to 1
! also Tauchen does not get the variability correct, so use adj to get the process sufficiently
! dispersed
! Look at Figure 2 of STY (2000) and at the variable stdlel below for the variance of labor productivity
! fed into the model; it provides a "reasonable" approximation. Of course the problem remains that we
! assume that all of the varaince in the data is due to productivity, rather than hours; this may
! indicate that our productivity process now is too dispersed


pini(1)=1.0
pini(2)=0.0
pini(6)=0.0
pini(7)=0.0
pini(3)=0.0
pini(5)=0.0
pini(4)=0.0


! Do Markov Mixing with Identity Matrix to increase persistence

iden=0.0
do sc=1,ns
	iden(sc,sc)=1.0
end do


stdle=(sum( pistat* (log(eta) - sum(pistat*log(eta)))**2 ))
stdleini=(sum( pini* (log(eta) - sum(pini*log(eta)))**2 ))

! Compute cross-sectional std dev of labor productivity over time

pilab(1:ns,1)=pini
do tc=2,jr-1
	do sc=1,ns
	   pilab(sc,tc)=sum(pi(1:ns,sc)*pilab(1:ns,tc-1))
	end do
end do

!write(82,'(1i2,10f9.6)') 'pilab2',pilab

do tc=1,jr-1
	stdlel(tc)=(sum( pilab(1:ns,tc)* (log(eta) - sum(pistat*log(eta)))**2 ))
end do

200 continue

ENDSUBROUTINE LABOR
