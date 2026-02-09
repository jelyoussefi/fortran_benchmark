! dealloc_stress.f90
! Reproduces the for_deallocate_handle bottleneck seen in AXB VTune profiles
! Compile with Intel Fortran: ifx /O3 /Qopenmp dealloc_stress.f90
program dealloc_stress
  use omp_lib
  implicit none
  integer :: i, j, k, n
  real(8), allocatable :: work(:)
  real(8) :: t1, t2, dummy

  n = 5000000
  dummy = 0.0d0

  print *, "=== Intel Fortran DEALLOCATE Stress Test ==="
  print *, "Threads: ", omp_get_max_threads()
  print *, "Iterations: ", n
  print *, "Alloc/Dealloc cycles: ", n * 5
  print *, ""

  t1 = omp_get_wtime()
  !$omp parallel do private(work, j, k) reduction(+:dummy)
  do i = 1, n
    ! Multiple alloc/dealloc cycles per iteration (mimics AXB pattern)
    do k = 1, 5
      allocate(work(500))
      work(1) = real(i + k, 8)
      dummy = dummy + work(1)
      deallocate(work)
    end do
  end do
  !$omp end parallel do
  t2 = omp_get_wtime()

  print *, "Elapsed time: ", t2 - t1, " seconds"
  print *, "Result: ", dummy
  print *, "=== Done ==="
end program
