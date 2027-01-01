!> The rules of the editions against what the introductions of the standards say about deleted and new features.
program test_languages
    use fortgram, only: grammar, check, operator(-), operator(.only.)
    use fortran_languages, only: fortran, gnu, lfortran_infer, GIVEN
    implicit none
    character(len=1), parameter :: NL = new_line('a')
    integer, parameter :: YEARS(11) = [1956, 1958, 1966, 1977, 1990, 1995, 2003, 2008, 2018, 2023, 2028]
    logical :: is_passed = .true.
    type(grammar) :: editions(size(YEARS)), core
    integer :: edition

    do edition = 1, size(YEARS)
        editions(edition) = fortran(YEARS(edition))
    end do

    ! B.1 of Fortran 95: deleted from Fortran 90
    call expect_years('pause-stmt', 1956, 1990)
    call expect_years('assign-stmt', 1956, 1990)
    call expect_years('assigned-goto-stmt', 1956, 1990)
    ! B.2 of Fortran 2018: deleted from Fortran 2008
    call expect_years('arithmetic-if-stmt', 1956, 2008)
    call expect_years('nonblock-do-construct', 1956, 2008)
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
    call expect_years('program-stmt', 1977, 2028)
    ! statements that the texts describe or do not have
    call expect_years('if-construct', 1977, 2028)
    call expect_years('parameter-stmt', 1977, 2028)
    call expect_years('save-stmt', 1977, 2028)
    call expect_years('open-stmt', 1977, 2028)
    call expect_years('char-literal-constant', 1977, 2028)
    call expect_years('data-stmt', 1966, 2028)
    call expect_years('type-declaration-stmt', 1966, 2028)
    call expect_years('subroutine-stmt', 1958, 2028)
    call expect_years('common-stmt', 1958, 2028)
    call expect_years('assignment-stmt', 1956, 2028)
    call expect_years('module', 1990, 2028)
    call expect_years('case-construct', 1990, 2028)
    call expect_years('frequency-stmt', 1956, 1958)
    call expect_years('hollerith-constant', 1958, 1966)

    ! What is left are rules that only constraints use
    call expect_check('1956', check(fortran(1956), GIVEN), '')
    call expect_check('1958', check(fortran(1958), GIVEN), unused('character logical-variable char-variable'))
    call expect_check('1966', check(fortran(1966), GIVEN), unused('character logical-variable char-variable'))
    call expect_check('1977', check(fortran(1977), GIVEN), unused('character logical-variable char-variable'))
    call expect_check('1990', check(fortran(1990), GIVEN), unused('character logical-variable char-variable'))
    call expect_check('1995', check(fortran(1995), GIVEN), unused('character logical-variable char-variable'))
    call expect_check('2003', check(fortran(2003), GIVEN), unused('character logical-variable dtv-type-spec'))
    call expect_check('2008', check(fortran(2008), GIVEN), unused('char-constant dimension-spec dtv-type-spec hex-digit-string'))
    call expect_check('2018', check(fortran(2018), GIVEN), unused('dimension-spec numeric-expr dtv-type-spec hex-digit-string'))
    call expect_check('2023', check(fortran(2023), GIVEN), unused('numeric-expr dtv-type-spec hex-digit-string'))
    call expect_check('2028', check(fortran(2028), GIVEN), unused('numeric-expr dtv-type-spec hex-digit-string'))
    call expect_check('gnu', check(gnu(), GIVEN), unused('dtv-type-spec hex-digit-string'))
    call expect_check('lfortran', check(lfortran_infer(), GIVEN), unused('numeric-expr dtv-type-spec hex-digit-string'))

    ! the example of docs/embedded-languages.md
    core = fortran(2018) - 'POINTER image-selector' .only. ['loop-control = WHILE ( scalar-logical-expr )']
    if (core%has('POINTER') .or. core%has('image-selector') .or. core%has('CONCURRENT') .or. .not. core%has('WHILE')) then
        is_passed = .false.
        print '(a)', 'FAILED: the example of a smaller language'
    end if
    call expect_check('the smaller language', check(core, GIVEN), unused('dimension-spec numeric-expr dtv-type-spec hex-digit-string'))

    if (.not. is_passed) error stop 1
    print '(a)', 'languages: all editions as expected'

contains

    subroutine expect_years(rule, first, last)
        character(len=*), intent(in) :: rule
        integer, intent(in) :: first, last
        integer :: i
        do i = 1, size(YEARS)
            if (editions(i)%has_rule(rule) .eqv. (YEARS(i) >= first .and. YEARS(i) <= last)) cycle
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
