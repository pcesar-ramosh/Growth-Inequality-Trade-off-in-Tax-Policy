SUBROUTINE DEMOGRAPHICS

! THIS SUBROUTINE BUILDS GRIDS FOR LABOR EFFICIENCY UNITS, SURVIVAL RATES
! AND AGE-DISTRIBUTION

use params
implicit none

integer::i


! Age-Efficiency Units from Hansen (1993)

ephansen(1)=0.78601
ephansen(2)=0.81787
ephansen(3)=0.8386
ephansen(4)=0.87075
ephansen(5)=0.89499
ephansen(6)=0.93548
ephansen(7)=0.95072
ephansen(8)=0.98491
ephansen(9)=1.00793
ephansen(10)=1.02948
ephansen(11)=1.05864
ephansen(12)=1.06132
ephansen(13)=1.09272
ephansen(14)=1.09997
ephansen(15)=1.0941
ephansen(16)=1.10419
ephansen(17)=1.11933
ephansen(18)=1.11644
ephansen(19)=1.10966
ephansen(20)=1.1252
ephansen(21)=1.11867
ephansen(22)=1.13054
ephansen(23)=1.13901
ephansen(24)=1.11611
ephansen(25)=1.10102
ephansen(26)=1.09071
ephansen(27)=1.11296
ephansen(28)=1.10137
ephansen(29)=1.07773
ephansen(30)=1.05395
ephansen(31)=1.05664
ephansen(32)=1.06227
ephansen(33)=1.04545
ephansen(34)=1.0499
ephansen(35)=1.04393
ephansen(36)=1.00783
ephansen(37)=1.01619
ephansen(38)=0.99308
ephansen(39)=0.95292
ephansen(40)=0.9631
ephansen(41)=0.9042
ephansen(42)=0.88055
ephansen(43)=0.83779
ephansen(44)=0.82118
ephansen(45)=0.78306
ephansen(46)=0.74406
ephansen(47)=0.75
ephansen(48)=0.67634
ephansen(49)=0.64625
ephansen(50)=0.58149
ephansen(51)=0.52482
ephansen(52)=0.5162
ephansen(53)=0.48142
ephansen(54)=0.46616
ephansen(55)=0.43027
ephansen(56)=0.39699

!do i=jr,J
!	ephansen(i)=0.0
!end do         


do tyc=1,nty
	ep(tyc,1:J)=ephansen(1:J)
end do

measty(1)=0.30
measty(2)=0.70

! Population Numbers from Bell and Miller (2002)

pop(1)= 223035
pop(2)= 221000
pop(3)= 218683
pop(4)= 216047
pop(5)= 213126
pop(6)= 209990
pop(7)= 206388
pop(8)= 201620
pop(9)= 196908
pop(10)= 193510
pop(11)= 189399
pop(12)= 185234
pop(13)= 181081
pop(14)= 177001
pop(15)= 172962
pop(16)= 168965
pop(17)= 164975
pop(18)= 160981
pop(19)= 156976
pop(20)= 152973
pop(21)= 148963
pop(22)= 144951
pop(23)= 140943
pop(24)= 136928
pop(25)= 132940
pop(26)= 128961
pop(27)= 124997
pop(28)= 121073
pop(29)= 117184
pop(30)= 113354
pop(31)= 109571
pop(32)= 105860
pop(33)= 102211
pop(34)= 98660
pop(35)= 95180
pop(36)= 91812
pop(37)= 88556
pop(38)= 85398
pop(39)= 82380
pop(40)= 79476
pop(41)= 76675
pop(42)= 73715
pop(43)= 71088
pop(44)= 68374
pop(45)= 65790
pop(46)= 63311
pop(47)= 60918
pop(48)= 58596
pop(49)= 56363
pop(50)= 54117
pop(51)= 52118
pop(52)= 49915
pop(53)= 47453
pop(54)= 45156
pop(55)= 42455
pop(56)= 39894
!pop(57)=122012
!pop(58)=116888
!pop(59)=111506
!pop(60)=105861
!pop(61)=99957
!pop(62)=93806
!pop(63)=87434
!pop(64)=80882
!pop(65)=74204
!pop(66)=67462
!pop(67)=60721
!pop(68)=54053
!pop(69)=47533
!pop(70)=41241
!pop(71)=35259
!pop(72)=29663
!pop(73)=24522
!pop(74)=19890
!pop(75)=15805
!pop(76)=12284
!pop(77)=9331
!pop(78)=6924
!pop(79)=5016
!pop(80)=3550
!pop(81)=2454

 
! Survival probabilities: surv(i)=prob(alive in i+1|alive in i)

do i = 1,J-1
  surv(i) = pop(i+1)/pop(i)
end do

surv(J) = 0.0

! Number of Agents in population

Nu(1) = 1.0

do i = 2,J
	Nu(i) = surv(i-1)*Nu(i-1)/(1.0+nn)	  
end do



! Fraction of agents in population

do i = 1,J
	mu(i) = Nu(i)/sum(Nu)
end do

open(unit=32,file='measpop.txt')
rewind(32)
write(32,fmt=*) mu
rewind(32)
close(32)

topop=sum(Nu)


ENDSUBROUTINE DEMOGRAPHICS
