MODULE PARAMS

! THIS IS THE MODULE FOR PARAMETERS AND VARIABLES DEFINITION

implicit none

integer,parameter:: prec=selected_real_kind(15,307)


integer,parameter:: ns=7, na=101, nl=66, nty=2, maxit=10000  ! Size of grids
integer:: na0,na1,ntauk

! Population
integer,parameter:: jr=56
!integer,parameter:: jr=39
integer,parameter:: J =56
real(prec),parameter:: nn=0.01


! Indicators
integer:: ind_pref 
	! = 1 non-separable 
	! = 2 separable preference
integer:: indext 
	! = 1 for benchmark with Gouveia-Strauss tax function

! Parameters to be calibrated for each preference specs (to be calibrated)
real(prec),parameter:: beta_S	= 0.99 
real(prec),parameter:: delta_S	= 0.072 

real(prec),parameter:: beta_NS	= 0.99
real(prec),parameter:: delta_NS	= 0.074

! (1) parameters for NON-separable preference
real(prec),parameter:: gamma	= 0.435
real(prec),parameter:: sigma	= 2.0		

! (2) parameters for separable preference
real(prec),parameter:: chi	= 6.0 ! to be calibrated  
real(prec),parameter:: sig1	= 2.0  
real(prec),parameter:: sig2	= 0.5

! Production function
real(prec),parameter:: alpha= 0.33
real(prec),parameter:: TFP	= 1.0

! Government Policies
real(prec),parameter:: govconsNS	= 1.82 ! Gov't consumption Non Separable utility
real(prec),parameter:: govconsS		= 2.31 ! Gov't consumption Separable utility

real(prec),parameter:: tauc=0.20 	!Consumption tax
real(prec),parameter:: b=0.0		!Social Security Replacement Rate
!real(prec),parameter:: b=0.5		!Social Security Replacement Rate


real(prec),parameter::umin=-1.0E+2
real(prec),parameter::penscale=10000000
real(prec),parameter::maxl=0.99

! Value of the borrowing constraint
real(prec),parameter:: blimit=0.0

! Shocks and transition probabilities
real(prec),dimension(ns,ns)::pi
real(prec)::avgeta
real(prec),dimension(ns)::pistat,eta,pini

! Variables needed for the Tauchen routine

integer :: NVAR,nlag=1
integer :: nval(10)
integer :: nsm
real(prec) :: theta(100)		   ! 1:nvar = constant
								   ! nvar*nvar = autoregressive matrix
								   ! nvar*nvar = epsilons var cov matrix

! Parameters derived from Tauchen procedure (Markov)
 real(prec),allocatable :: mstae(:)			 ! Stationary distribution of e
 real(prec),allocatable :: mstates(:)		 ! Matrix of states e1,e2
 real(prec),allocatable :: mprobs(:,:)      ! Transition probabilities


! Points in grid of assets and labor supply
real(prec),dimension(na)::grida
real(prec),dimension(nl)::gridl


! Demographic Parameters
real(prec),dimension(J):: ephansen,surv,mu,Nu
real(prec),dimension(nty,J):: ep
real(prec),dimension(nty):: measty
real(prec):: bbeta,delta,topop,pop(81)


! Counters
integer :: sc,ac,lc,jc,tc,date,tyc,agec


! Output
real(prec),allocatable:: matresul(:,:,:,:)


! Tax code
real(prec):: a2
real(prec),allocatable:: a0(:)
real(prec),allocatable:: a1(:)
real(prec),allocatable:: tauk(:)

real(prec)::maxa0,maxa1,mina0,mina1
real(prec)::maxtauk,mintauk

integer:: a0c,a1c	
integer:: taukc			

real(prec):: govcons

real(prec)::socwelf2,optr,optw,optN,optK
real(prec),dimension(5):: opttax
real(prec),dimension(nty,ns,na,J)::optvfun,optcfun,optlfun,optafun


! Distribution over state space
real(prec),dimension(nty,ns,na,J):: phi,phitot,optphi	  


! Household value and policy functions
real(prec),dimension(nty,ns,na,J)::Vfun,cfun,lfun,afun,vpfun


! Asset distribution
real(prec),dimension(na):: Adis


! Average variables by age
real(prec),dimension(J):: abar,lbar,labar,cbar,astartbar,meanearn,logmean,varlogearn


! Average variables by age and type
real(prec),dimension(J,nty):: abartype,lbartype,labartype,cbartype,astartbartype,meanearntype,logmeantype,varlogearntype


! Prices of capital and labor; labor supply and capital stock, and other 
real(prec):: r,w,N,LabS,K,As,Astart,Y,C,Tr,exdem,Totinctax,hours,Transagg,stdle,stdleini


! Social security taxes and benefits
real(prec),parameter:: taup=0.0,maxSSrat=0.0
!real(prec),parameter:: taup=0.1271,maxSSrat=87000.0/37748.0

real(prec):: maxSS
real(prec):: SS,SSn,TotSStax


! Bequest 
real(prec):: TrB,TrBn,Trstart


! Welfare measures
real(prec),dimension(nty,ns,na,J):: equivar,equivarss
real(prec):: equiss


!===========================================================================
! FUNCTIONS
!===========================================================================

CONTAINS

!==========================================================================
function U(c,l)
!==========================================================================

implicit none
real(prec):: U,c,l


IF (ind_pref.eq.1) THEN 

	if (c<=0.0) then
		U=umin-penscale*c**2.0
	else if (l<0.0) then
		U=umin-penscale*l**2.0
	else if (l>=1.0) then
		U=umin-penscale*(l-1.0)**2.0
	else 
		U= (1.0/(1.0-sigma))*( ( (c**gamma)*((1.0-l)**(1.0-gamma)) )**(1.0-sigma) )
	end if

ELSE

	if (c<=0.0) then
		U=umin-penscale*c**2.0
	else if (l<0.0) then
		U=umin-penscale*l**2.0
	else if (l>=1.0) then
		U=umin-penscale*(l-1.0)**2.0
    else 
		!U=( c**(1.0-sig1) )/(1.0-sig1) + chi * ( (1.0-l)**(1.0-sig2) )/(1.0-sig2)
        U=( c**(1.0-sig1) )/(1.0-sig1) - chi * ( (l)**(1.0+sig2) )/(1.0+sig2)
	end if

ENDIF

end function U
!==========================================================================


!==========================================================================
function marginal_utility(c, l)
!==========================================================================

real (prec), intent (in) :: c, l
real (prec) :: marginal_utility

IF (ind_pref.eq.1) THEN 

	if (c>0.0) then
		marginal_utility = ( gamma*( c**gamma*(1.0-l)**(1.0-gamma) )**(1.0-sigma) )/c
	else
		marginal_utility = 1000000.0+ abs(c)**2.0
	endif

ELSE

	if (c>0.0) then
		marginal_utility = c**(-sig1)
	else
		marginal_utility = 1000000.0+ abs(c)**2.0
	endif

ENDIF

end function marginal_utility
!==========================================================================


!==========================================================================
function Tax2(b0,b1,b2,ear)
!==========================================================================

! Tax function in Gouveia & Strauss (National Tax Journal, 1994)

implicit none

real(prec):: Tax2
real(prec),intent(in):: b0,b1,b2,ear

Tax2=0.0

if ( b1 >= 0.001 ) then
	if ( ear > 0.0 ) then
		Tax2=b0*( ear - ( ear**(-b1)+b2 )**(-1.0/b1) )
	endif
endif

if (b1 < 0.001 ) then
	if ( ear > 0.0 ) then
		Tax2=b0*ear +b2
	endif
endif

end function Tax2
!==========================================================================


!==========================================================================
function Tax3(l0,l1,l2,ca0,lear,caear)
!==========================================================================

real(prec):: Tax3
real(prec),intent(in):: l0,l1,l2,ca0,lear,caear


Tax3=0.0

! Labor Income Tax 

if ( l1 >= 0.000001 ) then
	if ( lear >= 0.00000001 ) then
		Tax3 = l0*( lear - ( lear**(-l1)+l2 )**(-1.0/l1) )
	endif
endif
if (l1 < 0.000001 ) then
	if ( lear >= 0.00000001 ) then
		Tax3 = l0*lear+l2
	endif
endif


! Capital Income Tax

Tax3 = Tax3 + ca0*caear

end function Tax3
!==========================================================================




!==========================================================================
function MarTax2(b0,b1,b2,capear)
!==========================================================================

! Marginal Taxes for capital
! Tax function in Gouveia & Strauss (National Tax Journal, 1994)

implicit none

real(prec):: MarTax2
real(prec),intent(in):: b0,b1,b2,capear

MarTax2=0.0

if ( b1 >= 0.001 ) then
	if ( capear > 0.0 ) then
		MarTax2=b0*( 1.0 - (1.0+b2*capear**b1)**(-1.0/b1 - 1.0) )
	endif
endif
if (b1 < 0.001 ) then
	if ( capear > 0.0 ) then
		MarTax2=b0
	endif
endif

end function MarTax2
!==========================================================================


!==========================================================================
function MarTax3(l0,l1,l2,ca0,lear,caear)
!==========================================================================

real(prec):: MarTax3
real(prec),intent(in):: l0,l1,l2,ca0,lear,caear

! Marginal Capital Income Tax
MarTax3=ca0


end function MarTax3
!==========================================================================



!==========================================================================
subroutine basefun (grid_x,npx,x,vals,inds) 
!==========================================================================

implicit none
! this subroutine returns the values and the indices of the two basis
! functions that are positive on a given x in the grid_x

real(prec),intent(in) :: x
integer , intent(in):: npx
real(prec), intent(in) :: grid_x (npx)
real(prec), intent(out) ::vals(2)
integer ,intent(out) ::inds(2)
integer :: i,ju,jl,jm

jl=1     
ju=npx   	

do

if (ju-jl<=1)  exit
jm=(ju+jl)/2
if (x>=grid_x(jm)) then
	jl=jm
else
	ju=jm
endif

end do

i=jl+1
vals(2)=( x-grid_x(i-1) )/(grid_x(i)-grid_x(i-1))
vals(1)=( grid_x(i)-x )/(grid_x(i)-grid_x(i-1))
inds(2)=i
inds(1)=i-1

end subroutine basefun
!==========================================================================



ENDMODULE PARAMS
