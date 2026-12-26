module names
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  private
  public :: name_table_t, enter, show

  integer, parameter :: name_len = 8

  type :: name_t
    character(len=name_len) :: text = ' '
    integer(int64) :: hash = 0_int64
    logical :: used = .false.
  end type name_t

  type :: name_table_t
    type(name_t), allocatable :: entry(:)
    integer :: count = 0
  end type name_table_t

contains

  subroutine enter(table, text, number)
    type(name_table_t), intent(inout) :: table
    character(len=*), intent(in) :: text
    integer, intent(out) :: number
    type(name_t), allocatable :: larger(:)
    integer :: i
    if (.not. allocated(table%entry)) allocate (table%entry(2))
    do i = 1, table%count
      if (table%entry(i)%text == text) then
        number = i
        return
      end if
    end do
    if (table%count == size(table%entry)) then
      allocate (larger(2 * table%count))
      do i = 1, table%count
        larger(i) = table%entry(i)
      end do
      call move_alloc(larger, table%entry)
    end if
    table%count = table%count + 1
    number = table%count
    table%entry(number)%text = text
    table%entry(number)%hash = hash_of(text)
    table%entry(number)%used = .true.
  end subroutine enter

  function hash_of(text) result(hash)
    character(len=*), intent(in) :: text
    integer(int64) :: hash
    integer :: i
    hash = 0_int64
    do i = 1, len(text)
      hash = iand(hash * 31_int64 + int(ichar(text(i:i)), int64), 4294967295_int64)
    end do
  end function hash_of

  subroutine show(name)
    type(name_t), intent(in) :: name
    external :: put_byte
    integer :: i
    select case (len_trim(name%text))
    case (0)
      return
    case (1:name_len)
      do i = 1, len_trim(name%text)
        call put_byte(ichar(name%text(i:i)))
      end do
    case default
      stop 1
    end select
  end subroutine show
end module names
