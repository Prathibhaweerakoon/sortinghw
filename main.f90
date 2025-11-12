!=========================================================
! Program: main_sort_test
!=========================================================

program main_sort_test
  use sortnumbers
  implicit none

  real(kind=rkind), allocatable :: v(:), vcopy(:), sorted(:)
  integer :: n, i

  ! Create sample data
  n = 10
  allocate(v(n))
  v = (/ 3.5_rkind, -2.0_rkind, 0.0_rkind, 99.9_rkind, 3.5_rkind, &
         -100.0_rkind, 12.34_rkind, 5.0_rkind, -0.001_rkind, 50.0_rkind /)

  print *, "Original array:"
  print *, v

  vcopy = v  ! save original

  !--------------------------------------
  call sorthighlow(v, sorted)
  print *, "Non-destructive descending:"
  print *, sorted
  print *, "Original after sorthighlow (should be unchanged):"
  print *, v

  !--------------------------------------
  call sortlowhigh(v, sorted)
  print *, "Non-destructive ascending:"
  print *, sorted

  !--------------------------------------
  call sorthighlow_inplace(v)
  print *, "In-place descending (original changed):"
  print *, v

  !--------------------------------------
  v = vcopy  ! reset
  call sortlowhigh_inplace(v)
  print *, "In-place ascending (original changed):"
  print *, v

end program main_sort_test
