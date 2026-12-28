!> Shows a language or what one has and the other has not:
!>
!>     show_language 2018            show_language 2018 2023            show_language 2023 lfortran
program show_language
    use fortgram, only: grammar, check, changes
    use fortran_languages, only: fortran, gnu, lfortran, lfortran_infer, GIVEN
    implicit none
    type(grammar) :: g
    character(len=20) :: name, other
    integer :: i

    call get_command_argument(1, name)
    call get_command_argument(2, other)
    if (name == '') error stop 'usage: show_language 1956 | 1958 | 1966 | 1977 | 1990 ... 2028 | gnu | lfortran | infer [another one]'
    g = language(name)
    if (other /= '') then
        print '(a)', changes(g, language(other))
        stop
    end if
    do i = 1, g%count
        print '(i4,1x,a)', g%ways(i)%number, g%ways(i)%rule//' = '//g%ways(i)%text
    end do
    print '(a)', check(g, GIVEN)

contains

    function language(name) result(g)
        character(len=*), intent(in) :: name
        type(grammar) :: g
        integer :: year
        select case (name)
        case ('gnu')
            g = gnu()
        case ('lfortran')
            g = lfortran()
        case ('infer')
            g = lfortran_infer()
        case default
            read (name, *) year
            g = fortran(year)
        end select
    end function language

end program show_language
