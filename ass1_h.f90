program ass1_h
	use, intrinsic :: iso_fortran_env, only: sp=>real32, dp=>real64
	implicit none
	integer :: i,j,k
	integer,parameter :: num_sum = 10000
	real(dp) :: r !To store random number
	real(dp) :: sum !To store sum
	
	real(dp),dimension(num_sum) :: rand_array
	call RANDOM_SEED()
	print *, "10000 Sums of 10000 random numbers"

	DO i=1,num_sum,1
		sum = 0.0_dp	
		DO j=1,num_sum,1
			call RANDOM_NUMBER(r)
				sum = sum + r
		END DO
		rand_array(i)=sum 
	END DO

	print *, "Done"

	OPEN(unit=45,file='random_sums.dat',status='replace')
	DO k=1,num_sum,1
		write(45,*) rand_array(k)
	END DO
	CLOSE(45)

end program ass1_h
			
