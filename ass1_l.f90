program ass1_l

        use, intrinsic :: iso_fortran_env, only: sp=>real32, dp=>real64
        implicit none
        integer :: i,j,k
        integer,parameter :: num_sum = 100000
        integer, dimension(2) :: my_set = (/-1,1/)
        integer :: chosen_val
        real(dp) :: r !To store random number
        integer :: sum !To store sum

        real(dp),dimension(num_sum) :: rand_array
        call RANDOM_SEED()

        print *, "100000 Sums of 100000 -1s or 1s"

        DO i=1,num_sum,1
                sum = 0
                DO j=1,num_sum,1
                        call RANDOM_NUMBER(r)
                                IF (r>0.50) THEN
                                         chosen_val = 1
                                ELSE
                                        chosen_val = -1
                                ENDIF
                                sum = sum + chosen_val
                END DO
                rand_array(i)=sum
        END DO

        print *, "Done"

        OPEN(unit=45,file='random_sums_steps_3.dat',status='replace')
        DO k=1,num_sum,1
                write(45,*) rand_array(k)
        END DO
        CLOSE(45)

end program ass1_l
