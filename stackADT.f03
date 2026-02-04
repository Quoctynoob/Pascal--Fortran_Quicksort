module stackADT
  implicit none
  
  type :: stackRange
    integer :: left
    integer :: right
  end type stackRange
  type(stackRange), allocatable :: stack(:)
  integer :: stackTop
  
contains

  ! Initialize the stack
  subroutine initStack(size)
    integer, intent(in) :: size
    
    if (allocated(stack)) deallocate(stack)
    allocate(stack(size))
    stackTop = 0
  end subroutine initStack
  
  
  ! Push subroutine
  subroutine push(left, right)
    integer, intent(in) :: left, right
    
    stackTop = stackTop + 1
    stack(stackTop)%left = left
    stack(stackTop)%right = right
  end subroutine push
  
  
  ! Pop subroutine
  subroutine pop(left, right)
    integer, intent(out) :: left, right
    
    left = stack(stackTop)%left
    right = stack(stackTop)%right
    stackTop = stackTop - 1
  end subroutine pop
  
  
  ! Check if stack is empty
  logical function isEmpty()
    isEmpty = (stackTop == 0)
  end function isEmpty
  
  
  ! Clear the stack
  subroutine clear()
    if (allocated(stack)) deallocate(stack)
    stackTop = 0
  end subroutine clear

end module stackADT