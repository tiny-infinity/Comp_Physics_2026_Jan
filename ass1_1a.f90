program ass1_1a
	use, intrinsic :: iso_fortran_env, only: sp=>real32, dp=>real64
	implicit none
	real(dp) :: r !To store random numbers while calculating average
	real(dp), dimension(10) :: r_array,r_array_1
	integer :: i
	integer :: seed_size
	integer, allocatable :: seed(:)
	integer, parameter :: out_unit = 20 !'parameter' FIXES the value at compile time; it cannot be changed later.
	real(dp) :: sum1,sum2,sum3,sum4
	integer,parameter :: io = 30 
	call RANDOM_SEED()
	call RANDOM_NUMBER(r_array) !Question 1.a
	
	OPEN(unit=out_unit, file='test_ran_2.txt',action='write',status='replace')
	OPEN(unit=io,file='avg_vs_n.dat',status='replace')
	WRITE(out_unit,*) "10 random numbers between 0 and 1" !Question 1.b
	DO i = 1,10,1
		WRITE(out_unit,*) r_array(i)
        END DO
	WRITE(out_unit,*) "Changing seed and generating 10 new random numbers" !Question 1.c

        call RANDOM_SEED(size=seed_size)
	allocate(seed(seed_size))
	seed = 123456789
	call RANDOM_SEED(put=seed)
       	call RANDOM_NUMBER(r_array_1) !Question 1.d

	DO i =1,10,1
		WRITE(out_unit,'(F0.10)') r_array_1(i)
	END DO

	WRITE(out_unit,*) "NOW calculating average of 10 random numbers"

	sum1 = 0.0_dp
	DO i = 1,10,1
		 call RANDOM_NUMBER(r)
		 sum1 = sum1 + r
        END DO 
	WRITE(out_unit,'(A,F0.10)') 'Average of 10 random numbers : ', sum1/10

	sum2 = 0.0_dp
	DO i = 1,100,1
		call RANDOM_NUMBER(r)
		sum2 = sum2 + r
	END DO
	WRITE(out_unit,'(A,F0.10)') 'Average of 100 random numbers : ', sum2/100

	sum3 = 0.0_dp
        DO i = 1,10000,1
                call RANDOM_NUMBER(r)
                sum3 = sum3 + r
        END DO
        WRITE(out_unit,'(A,F0.10)') 'Average of 10000 random numbers : ', sum3/10000

        sum4 = 0.0_dp
        DO i = 1,1000000,1
                call RANDOM_NUMBER(r)
                sum4 = sum4 + r
        END DO
        WRITE(out_unit,'(A,F0.10)') 'Average of 1000000 random numbers : ', sum4/1000000
	WRITE(io,*) 10, sum1/10.0_dp
	WRITE(io,*) 100, sum2/100.0_dp
	WRITE(io,*) 10000, sum3/10000.0_dp
	WRITE(io,*) 1000000, sum4/1000000.0_dp
	WRITE(out_unit,*) 'Calculating difference of the above averages from 0.5'

        WRITE(out_unit,'(A,(F0.10),1X)') 'Sum of 10 : ', abs(0.50d0-sum1/10.0_dp)
	WRITE(out_unit,'(A,(F0.10),1X)') 'Sum of 100 : ', abs(0.50d0-sum2/100.0_dp)
        WRITE(out_unit,'(A,(F0.10),1X)') 'Sum of 10000 : ', abs(0.50d0-sum3/10000.0_dp)
        WRITE(out_unit,'(A,(F0.10),1X)') 'Sum of 1000000 : ', abs(0.50d0-sum4/1000000.0_dp) 
	CLOSE(out_unit)
	CLOSE(io)
		
end program ass1_1a
