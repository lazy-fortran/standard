!> The rules of the editions against what the introductions of the standards say about deleted and new features.
program test_languages
    use fortgram, only: grammar, check
    use fortran_languages, only: fortran, core, lfortran_infer, GIVEN
    implicit none
    character(len=1), parameter :: NL = new_line('a')
    logical :: is_passed = .true.

    ! B.1 of Fortran 95: deleted from Fortran 90
    call expect_years('pause-stmt', 1990, 1990)
    call expect_years('assign-stmt', 1990, 1990)
    call expect_years('assigned-goto-stmt', 1990, 1990)
    ! B.2 of Fortran 2018: deleted from Fortran 2008
    call expect_years('arithmetic-if-stmt', 1990, 2008)
    call expect_years('nonblock-do-construct', 1990, 2008)
    ! new features
    call expect_years('forall-construct', 1995, 2028)
    call expect_years('type-bound-procedure-part', 2003, 2028)
    call expect_years('associate-construct', 2003, 2028)
    call expect_years('block-construct', 2008, 2028)
    call expect_years('submodule', 2008, 2028)
    call expect_years('image-selector', 2008, 2028)
    call expect_years('select-rank-construct', 2018, 2028)
    call expect_years('change-team-construct', 2018, 2028)
    call expect_years('conditional-expr', 2023, 2028)
    call expect_years('enumeration-type-def', 2023, 2028)
    call expect_years('template-construct', 2028, 2028)
    call expect_years('program-stmt', 1990, 2028)

    ! What is left are rules that only constraints use
    call expect_check('1990', check(fortran(1990), GIVEN), unused('character logical-variable char-variable'))
    call expect_check('1995', check(fortran(1995), GIVEN), unused('character logical-variable char-variable'))
    call expect_check('2003', check(fortran(2003), GIVEN), unused('character logical-variable dtv-type-spec'))
    call expect_check('2008', check(fortran(2008), GIVEN), unused('char-constant dimension-spec dtv-type-spec hex-digit-string'))
    call expect_check('2018', check(fortran(2018), GIVEN), unused('dimension-spec numeric-expr dtv-type-spec hex-digit-string'))
    call expect_check('2023', check(fortran(2023), GIVEN), unused('numeric-expr dtv-type-spec hex-digit-string'))
    call expect_check('2028', check(fortran(2028), GIVEN), &
        unused('numeric-expr dtv-type-spec hex-digit-string inline-instantiation'))
    call expect_check('core', check(core(), GIVEN), unused('char-constant dimension-spec dtv-type-spec hex-digit-string'))
    call expect_check('lfortran', check(lfortran_infer(), GIVEN), unused('numeric-expr dtv-type-spec hex-digit-string'))

    if (.not. is_passed) error stop 1
    print '(a)', 'languages: all editions as expected'

contains

    subroutine expect_years(rule, first, last)
        character(len=*), intent(in) :: rule
        integer, intent(in) :: first, last
        integer, parameter :: YEARS(7) = [1990, 1995, 2003, 2008, 2018, 2023, 2028]
        type(grammar) :: g
        integer :: i
        do i = 1, size(YEARS)
            g = fortran(YEARS(i))
            if (g%has_rule(rule) .eqv. (YEARS(i) >= first .and. YEARS(i) <= last)) cycle
            is_passed = .false.
            print '(3a,i0)', 'FAILED: ', rule, ' in Fortran ', YEARS(i)
        end do
    end subroutine expect_years

    subroutine expect_check(language, is, should_be)
        character(len=*), intent(in) :: language, is, should_be
        if (is == should_be) return
        is_passed = .false.
        print '(a)', 'FAILED: '//language//NL//is//'instead of'//NL//should_be
    end subroutine expect_check

    pure function unused(rules) result(text)
        character(len=*), intent(in) :: rules
        character(len=:), allocatable :: text
        integer :: i
        text = 'not needed: '
        do i = 1, len(rules)
            if (rules(i:i) == ' ') then
                text = text//NL//'not needed: '
            else
                text = text//rules(i:i)
            end if
        end do
        text = text//NL
    end function unused

end program test_languages
