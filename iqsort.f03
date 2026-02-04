program iqsort
  use stackADT
  use intIO
  implicit none
  
  integer, allocatable :: list(:)
  integer :: count
  real :: startTime, endTime
  
  ! Read unsorted data
  call readUnsorted(list, count)
  
  ! Time the sorting
  call cpu_time(startTime)
  call iterativeQsort(list, count)
  call cpu_time(endTime)
  
  ! Display timing
  write(*,*) 'Iterative sort time:', endTime - startTime, 'seconds'
  
  ! Write sorted data
  call writeSorted(list, count)
  
  deallocate(list)
  
contains

  subroutine iterativeQsort(list, count)
    use stackADT
    implicit none
    
    integer, intent(inout) :: list(:)
    integer, intent(in) :: count
    
    integer :: left, right
    integer :: scanL, scanR
    integer :: pivot, temp
    
    call initStack(100)
    call push(1, count)
    
    do
      call pop(left, right)
      
      do
        scanL = left
        scanR = right
        pivot = list((left + right) / 2)
        
        do
          do while (list(scanL) < pivot)
            scanL = scanL + 1
          end do
          
          do while (list(scanR) > pivot)
            scanR = scanR - 1
          end do
          
          if (scanL <= scanR) then
            temp = list(scanL)
            list(scanL) = list(scanR)
            list(scanR) = temp
            scanL = scanL + 1
            scanR = scanR - 1
          end if
          
          if (scanL > scanR) exit
        end do
        
        if (scanR - left < right - scanL) then
          if (scanL < right) then
            call push(scanL, right)
          end if
          right = scanR
        else
          if (left < scanR) then
            call push(left, scanR)
          end if
          left = scanL
        end if
        
        if (left >= right) exit
      end do
      
      if (isEmpty()) exit
    end do
    
    call clear()
    
  end subroutine iterativeQsort

end program iqsort