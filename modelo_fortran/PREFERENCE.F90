SUBROUTINE PREFERENCE

! THIS SUBROUTINE DEFINES THE PREFERENCE SPECIFICATION

use params

implicit none


! SELECT UTILITY FUNCTION 
ind_pref = 1
	! = 1 NON-SEPARABLE
	! = 2 SEPARABLE

! SELECT TAX FUNCTION 
indext = 2
	! = 1 BENCHMARK: Gouveia-Strauss TAX FUNCTION
	! = 2 SEPARABLE IN CAPITAL AND LABOR INCOME (defined in Gridtax.f90/Tax3/Martax3)
	 

IF (ind_pref.eq.1) THEN 
	bbeta	= beta_NS
	delta	= delta_NS
	govcons = govconsNS
ELSE
	bbeta	= beta_S
	delta	= delta_S
	govcons = govconsS
ENDIF



ENDSUBROUTINE PREFERENCE

