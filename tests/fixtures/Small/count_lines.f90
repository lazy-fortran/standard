program count_lines
  implicit none
  external :: get_byte, put_byte, put_error_byte
  integer, parameter :: line_end = 10
  integer :: byte, lines
  lines = 0
  call get_byte(byte)
  do while (byte >= 0)
    if (byte == line_end) lines = lines + 1
    call get_byte(byte)
  end do
  call put_text('lines: ')
  call put_number(lines)
contains
  subroutine put_text(text)
    character(len=*), intent(in) :: text
    integer :: i
    do i = 1, len(text)
      call put_byte(ichar(text(i:i)))
    end do
  end subroutine put_text

  recursive subroutine put_number(n)
    integer, intent(in) :: n
    if (n > 9) call put_number(n / 10)
    call put_byte(ichar('0') + mod(n, 10))
  end subroutine put_number
end program count_lines
