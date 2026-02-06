program quick_sort_lomuto
  use iso_fortran_env, only: real64
  implicit none

  integer :: n, i
  real(real64), allocatable :: a(:)

  print *, "Enter n:"
  read *, n
  if (n <= 0) stop "n must be positive"

  allocate(a(n))

  print *, "Enter ", n, " numbers:"
  do i = 1, n
    read *, a(i)
  end do

  call quick_sort(a, 1, n)

  print *, "Sorted:"
  do i = 1, n
    write(*,'(F0.6,1X)', advance='no') a(i)
  end do
  print *

contains

  recursive subroutine quick_sort(x, left, right)
    use iso_fortran_env, only: real64
    implicit none
    real(real64), intent(inout) :: x(:)
    integer, intent(in) :: left, right
    integer :: p

    if (left >= right) return

    p = partition_lomuto(x, left, right)
    call quick_sort(x, left, p - 1)
    call quick_sort(x, p + 1, right)
  end subroutine quick_sort

  integer function partition_lomuto(x, left, right) result(p)
    use iso_fortran_env, only: real64
    implicit none
    real(real64), intent(inout) :: x(:)
    integer, intent(in) :: left, right
    real(real64) :: pivot, tmp
    integer :: i, j

    pivot = x(right)
    i = left - 1

    do j = left, right - 1
      if (x(j) <= pivot) then
        i = i + 1
        tmp = x(i); x(i) = x(j); x(j) = tmp
      end if
    end do

    tmp = x(i+1); x(i+1) = x(right); x(right) = tmp
    p = i + 1
  end function partition_lomuto

end program quick_sort_lomuto
