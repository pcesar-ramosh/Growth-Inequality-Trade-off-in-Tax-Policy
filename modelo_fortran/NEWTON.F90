SUBROUTINE NEWTON(fun,gues1,gues2,gues3,gues4,gues5)

! This subroutine computes the steady state interest rate and labor supply and intercept for tax system using the 
! the classical newton method; inputs are the guesses for r, N and Tint and the subroutine calls resid that
! delivers the residual from markets clearing in the asset market, labor market and the gvernment budget constraint

use params

implicit none

integer::i
real(prec)::tol=0.0025 
real(prec):: gues1,gues2,gues3,gues4,gues5
real(prec):: ngues1,ngues2,ngues3,ngues4,ngues5
real(prec):: fval1,fval2,fval3,fval4,fval5
real(prec),parameter:: adj=0.2
real(prec)::errel,errabs, MACHEP
real(prec),dimension(3,3)::deltamat,deltainv
real(prec)::x,xguess,fnorm,epss,etas,high,low
integer::nroot,info,itmax

real(prec), external :: zero, taxfn

do i=1,maxit

print*,'____________________________________________________________________'
print*,"Newton iteration ",i


	call fun(gues1,gues2,gues3,gues4,gues5,fval1,fval2,fval3,fval4,fval5)


	ngues1=TFP*alpha*( As/(LabS*(1.0+nn)) )**(alpha-1.0)-delta
	ngues2=LabS
	ngues4=TrBn 
	ngues5=SSn  

	! With Gouveia-Strauss: Updating a2

	errel	=0.000000001
	errabs	=0.0000000001
    MACHEP  = EPSILON(1.0D0) ! para precisi n doble
	epss	=0.1
	etas	=1.0
	nroot	=1
	itmax	=1000
	xguess	=gues3
	!low		=0.00000001
    low		=-100.0
	high	=10.0**20

	!call dzbren(taxfn,errabs,errel,low,high,itmax)
    high = zero ( low,high, MACHEP, errabs, taxfn ) !NEW
	ngues3=high

	if ( (abs(fval1)/Y <tol) .and. (abs(fval2)/ngues2<tol) .and. ( abs(fval3)/Y < tol ) .and. ( abs(fval4) < tol ) .and. ( abs(fval5) < tol ) ) then
		print*,'Convergence Achieved'
		exit
	endif


	PRINT '(a)',' ' 
	print '(a)',               "      <variable>       <old guess>    <new guess>   <error>" 
	print '(a,2f15.6,f15.11)', "  (1) interest rate ",gues1,ngues1,fval1/Y
	print '(a,2f15.6,f15.11)', "  (2) labor supply  ",gues2,ngues2,fval2/ngues2
	print '(a,2f15.6,f15.11)', "  (3) parameter a2  ",gues3,ngues3,fval3/Y
	print '(a,2f15.6,f15.11)', "  (4) bequest TrB   ",gues4,ngues4,fval4
	print '(a,2f15.6,f15.11)', "  (5) SS benefit SS ",gues5,ngues5,fval5

	
	PRINT '(a)',' ' 
	if (indext.eq.1) then 
		print '(a,3f10.4,f15.5)', 'Tax System [a0,a1,a2]',a0(a0c),a1(a1c),ngues3
	else
		print '(a,3f10.4,f15.5)', 'Tax System [tauk,a0,a1,a2]',tauk(taukc),a0(a0c),a1(a1c),ngues3
	endif
	print '(a,f15.10)', 'Excess Dem. Goods Market ',exdem/Y
	print '(a,f15.10)', 'Total Shares in GDP      ',(C+Govcons+As*(delta+nn)/(1.0+nn) )/Y

	print*,' ' 
	if (indext.eq.1) then
		print*, "CALIBRATION TARGETS ARE: K/Y=2.7 I/Y=0.255 G/Y=0.17 h=1/3"
		print '(a,f10.7,a,f10.7)', "  K/Y=", As/((1.0+nn)*Y),"  I/Y=", (delta+nn)*As/((1.0+nn)*Y)
		print '(a,f10.7,a,f10.7)', "  G/Y=",Govcons/Y,       "  C/Y=", C/Y
		print '(a,f10.7)', "  Avg hrs wrkd= ", hours
		print '(a,f10.7)', "  Avg tax rate= ", Totinctax/(Y-delta*As/(1.0+nn))
	endif

	gues1=(1.0-adj)*gues1+adj*ngues1
	gues2=(1.0-adj)*gues2+adj*ngues2
	gues3=(1.0-adj)*gues3+adj*ngues3
	gues4=(1.0-adj)*gues4+adj*ngues4
	gues5=(1.0-adj)*gues5+adj*ngues5

end do

	print *, ' ' 
	print *, "Convergence achieved in ",i," Iterations"


	PRINT '(a)',' ' 
	print '(a)',               "      <variable>       <old guess>    <new guess>   <error>" 
	print '(a,2f15.6,f15.11)', "  (1) interest rate ",gues1,ngues1,fval1/Y
	print '(a,2f15.6,f15.11)', "  (2) labor supply  ",gues2,ngues2,fval2/Y
	print '(a,2f15.6,f15.11)', "  (3) parameter a2  ",gues3,ngues3,fval3/Y
	print '(a,2f15.6,f15.11)', "  (4) bequest TrB   ",gues4,ngues4,fval4
	print '(a,2f15.6,f15.11)', "  (5) SS benefit SS ",gues5,ngues5,fval5

	print*, 'Excess Dem. Goods Mark.',exdem/Y
	print*,' ' 

	if (indext==1) then
		print*, "CALIBRATION OF BENCHMARK ECONOMY"
		if (ind_pref==1) then
			print*, "with Non-Separable utility"
			print '(a,3f10.7)',"(betaNS,deltaNS,gamma)=", beta_NS,delta_NS,gamma
		else
			print*, "with Separable utility"
			print '(a,3f10.7)',"(betaS,deltaS,chi)=", beta_S,delta_S,chi
		end if

		print '(a,f10.7)', "  K/Y=", As/((1.0+nn)*Y)
		print '(a,f10.7)', "  I/Y=", (delta+nn)*As/((1.0+nn)*Y)
		print '(a,f10.7)', "  G/Y=", Govcons/Y
		print '(a,f10.7)', "  C/Y=", C/Y
		print '(a,f10.7)', "  Avg hrs wrkd= ", hours
		print '(a,f10.7)', "  Avg tax rate= ", Totinctax/(Y-delta*As/(1.0+nn))
		print '(a,3f12.7)',"  Total bequest=",Tr,Y,Tr/Y
	else
	print '(a,f10.7)', "  K/Y=", As/((1.0+nn)*Y)
	print '(a,f10.7)', "  I/Y=", (delta+nn)*As/((1.0+nn)*Y)
	print '(a,f10.7)', "  G/Y=", Govcons/Y
	print '(a,f10.7)', "  C/Y=", C/Y
	print '(a,f10.7)', "  Avg hrs wrkd= ", hours
	print '(a,f10.7)', "  Avg tax rate= ", Totinctax/(Y-delta*As/(1.0+nn))
	print '(a,3f12.7)',"  Total bequest=",Tr,Y,Tr/Y
	end if


r	= ngues1
N	= ngues2
a2	= ngues3
TrB	= ngues4
SS	= ngues5

ENDSUBROUTINE NEWTON