!=========================================================
! Module: sortnumbers
!=========================================================

module sortnumbers
  implicit none
  ! Define kind parameters for real and integer
  integer, parameter :: rkind = selected_real_kind(12, 200)
  integer, parameter :: ikind = selected_int_kind(9)

contains

  !-------------------------------------------------------
  ! Subroutine: sorthighlow
  ! Desc: Sorts descending (high → low), non-destructive
  !-------------------------------------------------------
  subroutine sorthighlow(array_in, array_out)
    implicit none
    real(kind=rkind), intent(in)  :: array_in(:)
    real(kind=rkind), allocatable, intent(out) :: array_out(:)
    integer(kind=ikind) :: n, i
    integer(kind=ikind), dimension(1) :: pos
    real(kind=rkind) :: tmp

    n = size(array_in)
    allocate(array_out(n))
    array_out = array_in  ! make a copy (non-destructive)

    do i = 1, n
      pos = maxloc(array_out(i:))
      pos(1) = pos(1) + i - 1
      if (pos(1) /= i) then
        tmp = array_out(i)
        array_out(i) = array_out(pos(1))
        array_out(pos(1)) = tmp
      end if
    end do
  end subroutine sorthighlow


  !-------------------------------------------------------
  ! Subroutine: sortlowhigh
  ! Desc: Sorts ascending (low → high), non-destructive
  !-------------------------------------------------------
  subroutine sortlowhigh(array_in, array_out)
    implicit none
    real(kind=rkind), intent(in)  :: array_in(:)
    real(kind=rkind), allocatable, intent(out) :: array_out(:)
    integer(kind=ikind) :: n, i
    integer(kind=ikind), dimension(1) :: pos
    real(kind=rkind) :: tmp

    n = size(array_in)
    allocate(array_out(n))
    array_out = array_in

    do i = 1, n
      pos = minloc(array_out(i:))
      pos(1) = pos(1) + i - 1
      if (pos(1) /= i) then
        tmp = array_out(i)
        array_out(i) = array_out(pos(1))
        array_out(pos(1)) = tmp
      end if
    end do
  end subroutine sortlowhigh


  !-------------------------------------------------------
  ! Subroutine: sorthighlow_inplace
  ! Desc: Sorts descending, modifies array directly
  !-------------------------------------------------------
  subroutine sorthighlow_inplace(a)
    implicit none
    real(kind=rkind), intent(inout) :: a(:)
    integer(kind=ikind) :: n, i
    integer(kind=ikind), dimension(1) :: pos
    real(kind=rkind) :: tmp

    n = size(a)
    do i = 1, n
      pos = maxloc(a(i:))
      pos(1) = pos(1) + i - 1
      if (pos(1) /= i) then
        tmp = a(i)
        a(i) = a(pos(1))
        a(pos(1)) = tmp
      end if
    end do
  end subroutine sorthighlow_inplace


  !-------------------------------------------------------
  ! Subroutine: sortlowhigh_inplace
  ! Desc: Sorts ascending, modifies array directly
  !-------------------------------------------------------
  subroutine sortlowhigh_inplace(a)
    implicit none
    real(kind=rkind), intent(inout) :: a(:)
    integer(kind=ikind) :: n, i
    integer(kind=ikind), dimension(1) :: pos
    real(kind=rkind) :: tmp

    n = size(a)
    do i = 1, n
      pos = minloc(a(i:))
      pos(1) = pos(1) + i - 1
      if (pos(1) /= i) then
        tmp = a(i)
        a(i) = a(pos(1))
        a(pos(1)) = tmp
      end if
    end do
  end subroutine sortlowhigh_inplace

end module sortnumbers
