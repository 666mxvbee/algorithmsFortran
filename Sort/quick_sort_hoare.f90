program quick_sort_hoare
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
    integer :: i, j
    real(real64) :: pivot, tmp

    i = left
    j = right
    pivot = x((left + right) / 2)

    do
      do while (x(i) < pivot)
        i = i + 1
      end do
      do while (x(j) > pivot)
        j = j - 1
      end do

      if (i <= j) then
        tmp = x(i)
        x(i) = x(j)
        x(j) = tmp
        i = i + 1
        j = j - 1
      end if

      if (i > j) exit
    end do

    if (left < j) call quick_sort(x, left, j)
    if (i < right) call quick_sort(x, i, right)
  end subroutine quick_sort

end program quick_sort_hoare
