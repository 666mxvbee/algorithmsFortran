program demo_bubble_sort
  implicit none

  integer :: n, i
  integer, allocatable :: a(:)

  print *, "Enter n:"
  read *, n
  if (n <= 0) stop "n must be positive"

  allocate(a(n))

  print *, "Enter ", n, " integers:"
  do i = 1, n
    read *, a(i)
  end do

  call bubble_sort(a)

  print *, "Sorted:"
  do i = 1, n
    write(*,'(I0,1X)', advance='no') a(i)
  end do
  print *
contains

  subroutine bubble_sort(x)
    implicit none
    integer, intent(inout) :: x(:)
    integer :: i, j, tmp
    logical :: swapped

    do i = 1, size(x) - 1
      swapped = .false.
      do j = 1, size(x) - i
        if (x(j) > x(j+1)) then
          tmp = x(j)
          x(j) = x(j+1)
          x(j+1) = tmp
          swapped = .true.
        end if
      end do
      if (.not. swapped) exit
    end do
  end subroutine bubble_sort

end program demo_bubble_sort
