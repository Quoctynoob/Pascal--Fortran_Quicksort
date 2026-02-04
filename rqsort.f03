program rqsort
  use intIO
  implicit none
  
  integer, allocatable :: list(:)
  integer :: count
  real :: startTime, endTime
  
  ! Read unsorted data
  call readUnsorted(list, count)
  
  ! Time the sorting
  call cpu_time(startTime)
  call recursiveQsort(list, 1, count)
  call cpu_time(endTime)
  
  ! Display timing
  write(*,*) 'Recursive sort time:', endTime - startTime, 'seconds'
  
  ! Write sorted data
  call writeSorted(list, count)
  
  deallocate(list)
  
contains

  recursive subroutine recursiveQsort(list, left, right)
    implicit none
    integer, intent(inout) :: list(:)
    integer, intent(in) :: left, right
    
    integer :: scanL, scanR
    integer :: pivot, temp
    
    ! Base case
    if (left >= right) return
    
    ! Partition
    scanL = left
    scanR = right
    pivot = list((left + right) / 2)
    
    do
      ! Find element on left that should be on right
      do while (list(scanL) < pivot)
        scanL = scanL + 1
      end do
      
      ! Find element on right that should be on left
      do while (list(scanR) > pivot)
        scanR = scanR - 1
      end do
      
      ! Swap
      if (scanL <= scanR) then
        temp = list(scanL)
        list(scanL) = list(scanR)
        list(scanR) = temp
        scanL = scanL + 1
        scanR = scanR - 1
      end if
      
      ! Exit when indices cross
      if (scanL > scanR) exit
    end do
    
    ! Sort left partition
    if (left < scanR) call recursiveQsort(list, left, scanR)
    
    ! Sort right partition
    if (scanL < right) call recursiveQsort(list, scanL, right)
    
  end subroutine recursiveQsort

end program rqsort