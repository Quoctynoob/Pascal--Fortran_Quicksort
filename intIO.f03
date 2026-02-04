module intIO
  implicit none
  
contains

  ! Read unsorted integers from file into array
  subroutine readUnsorted(list, count)
    integer, allocatable, intent(out) :: list(:)
    integer, intent(out) :: count
    
    character(len=100) :: filename
    logical :: fileExists
    integer :: ios, i, tempVal
    
    ! Get filename from user
    write(*,*) 'Enter filename: '
    read(*,'(A)') filename
    
    ! Check if file exists
    inquire(file=filename, exist=fileExists)
    if (.not. fileExists) then
      write(*,*) 'Error: File does not exist!'
      stop
    end if
    
    ! Count how many numbers
    open(unit=10, file=filename, status='old', action='read')
    count = 0
    do
      read(10, *, iostat=ios) tempVal
      if (ios /= 0) exit  ! End of file or error
      count = count + 1
    end do
    
    ! Allocate array
    allocate(list(count))
    
    ! Read the numbers
    rewind(10)
    do i = 1, count
      read(10, *) list(i)
    end do
    
    close(10)
    
    write(*,*) 'Successfully read'
    
  end subroutine readUnsorted
  
  
  ! Write integers to file
  subroutine writeSorted(list, count)
    integer, intent(in) :: list(:)
    integer, intent(in) :: count
    
    character(len=100) :: filename
    character(len=1) :: response
    logical :: fileExists
    integer :: i
    
    filename = 'sortedNUM.txt'
    
    ! Check if file already exists
    inquire(file=filename, exist=fileExists)

    if (fileExists) then
      write(*,*) 'File already exists. Overwrite? (y/n)'
      read(*,'(A)') response
      if (response /= 'y' .and. response /= 'Y') then
        write(*,*) 'File not written.'
        return
      end if
    end if
    
    ! Write numbers to file
    open(unit=20, file=filename, status='replace', action='write')
    do i = 1, count
      write(20, *) list(i)
    end do
    close(20)
    
    write(*,*) 'Successfully wrote'
    
  end subroutine writeSorted

end module intIO