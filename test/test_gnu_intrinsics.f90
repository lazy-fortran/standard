!> The table of the dialect gnu against gfortran: a call for each row with all arguments and one with only those that
!> are needed. The name is declared as intrinsic, so a name that gfortran does not have is an error.
program test_gnu_intrinsics
    use gnu_intrinsics, only: gnu_procedures
    implicit none
    character(len=80), allocatable :: rows(:)
    character(len=*), parameter :: SOURCE = 'build/gnu_calls.f90', MESSAGES = 'build/gnu_calls.txt'
    integer :: unit, i, status

    rows = gnu_procedures()
    open (newunit=unit, file=SOURCE, status='replace', action='write')
    do i = 1, size(rows)
        call write_calls(i, rows(i))
    end do
    close (unit)
    call execute_command_line('gfortran -std=gnu -funsigned -w -fsyntax-only -fmax-errors=0 '//SOURCE//' 2> '//MESSAGES, &
        exitstat=status)
    if (status /= 0) then
        call execute_command_line('cat '//MESSAGES)
        error stop 'the table and gfortran differ'
    end if
    print '(a,i0,a)', 'gnu: ', size(rows), ' procedures as in gfortran'

contains

    subroutine write_calls(number, row)
        integer, intent(in) :: number
        character(len=*), intent(in) :: row
        character(len=30) :: name, form, result
        character(len=:), allocatable :: arguments
        integer :: at
        at = 1
        call next_word(row, at, name)
        call next_word(row, at, form)
        call next_word(row, at, result)
        arguments = trim(adjustl(row(at:)))
        if ((form == 'subroutine') .neqv. (result == 'none')) error stop 'a function needs a result, a subroutine none'
        write (unit, '(a,i0)') 'subroutine s', number
        write (unit, '(a)') 'implicit none', 'intrinsic :: '//trim(name), 'integer :: i, i1(13)', 'real :: r, r1(2)', &
            'complex :: c', 'double complex :: z', 'double precision :: d', 'logical :: l', 'character(len=20) :: h', declaration_of(result)
        if (name == 'selected_unsigned_kind') then   ! gfortran 16 crashes if the argument of these is a variable
            call write_call(name, form, '3')
        else if (name == 'umaskl' .or. name == 'umaskr') then
            call write_call(name, form, '3, 4')
            call write_call(name, form, '3')
        else
            call write_call(name, form, values_of(arguments, .true.))
            call write_call(name, form, values_of(arguments, .false.))
        end if
        write (unit, '(a)') 'end subroutine'
    end subroutine write_calls

    subroutine write_call(name, form, values)
        character(len=*), intent(in) :: name, form, values
        if (form == 'subroutine') write (unit, '(a)') 'call '//trim(name)//'('//values//')'
        if (form /= 'subroutine') write (unit, '(a)') 'x = '//trim(name)//'('//values//')'
    end subroutine write_call

    function declaration_of(result) result(text)
        character(len=*), intent(in) :: result
        character(len=:), allocatable :: text
        select case (result)
        case ('integer', 'short', 'long', 'real', 'double', 'part', 'second')
            text = 'real :: x'
        case ('complex', 'double-complex', 'first')
            text = 'complex :: x'
        case ('unsigned')
            text = 'unsigned :: x'
        case ('logical')
            text = 'logical :: x'
        case ('text')
            text = 'character(len=40) :: x'
        case ('none')
            text = ''
        case default
            error stop 'unknown result'
        end select
    end function declaration_of

    !> A variable for each argument, by the first type that is accepted
    function values_of(arguments, with_optional) result(text)
        character(len=*), intent(in) :: arguments
        logical, intent(in) :: with_optional
        character(len=:), allocatable :: text
        character(len=20) :: word
        character(len=1) :: letter, first
        integer :: at, mark
        text = ''
        at = 1
        first = ' '
        do
            call next_word(arguments, at, word)
            if (word == '') exit
            mark = scan(word, ':?')
            if (word(mark:mark) == '?' .and. .not. with_optional) cycle
            letter = word(mark + 1:mark + 1)
            if (letter == '.') letter = 'r'
            if (letter == 'p') letter = 'i'          ! gfortran takes a number in place of the procedure
            if (letter == 't') letter = first
            if (first == ' ') first = letter
            if (text /= '') text = text//', '
            if (word(:mark - 1) == 'kind') letter = '4'
            text = text//letter
            if (word(mark + 2:mark + 2) == '1') text = text//'1'
        end do
    end function values_of

    subroutine next_word(text, at, word)
        character(len=*), intent(in) :: text
        integer, intent(inout) :: at
        character(len=*), intent(out) :: word
        integer :: first
        word = ''
        do while (at <= len(text))
            if (text(at:at) /= ' ') exit
            at = at + 1
        end do
        first = at
        do while (at <= len(text))
            if (text(at:at) == ' ') exit
            at = at + 1
        end do
        if (at > first) word = text(first:at - 1)
    end subroutine next_word

end program test_gnu_intrinsics
