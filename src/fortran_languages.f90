!> The editions of Fortran and the languages derived from them.
module fortran_languages
    use fortgram, only: grammar, edition, dialect, operator(+), operator(-), operator(.only.)
    use fortran_rules, only: all_rules
    implicit none
    private
    public :: fortran, core, lfortran_infer, GIVEN

    !> Rules that the standard describes in words.
    character(len=*), parameter :: GIVEN = 'letter digit rep-char'

    !> A line long enough for each way that is written here.
    integer, parameter :: W = 100

    ! Features are the rules that only they need. What needs these rules goes with them.
    character(len=*), parameter :: OLD_FORMS = &
        'data-stmt common-stmt equivalence-stmt namelist-stmt block-data entry-stmt stmt-function-stmt '// &
        'implicit-spec dimension-stmt arithmetic-if-stmt computed-goto-stmt goto-stmt label-do-stmt '// &
        'nonblock-do-construct continue-stmt alt-return-spec format-stmt '
    character(len=*), parameter :: ATTRIBUTES_APART = &
        'allocatable-stmt asynchronous-stmt bind-stmt intent-stmt intrinsic-stmt optional-stmt parameter-stmt '// &
        'protected-stmt save-stmt value-stmt volatile-stmt '
    character(len=*), parameter :: COARRAYS = &
        'image-selector coarray-spec allocate-coarray-spec codimension-stmt critical-construct sync-all-stmt '// &
        'sync-images-stmt sync-memory-stmt lock-stmt unlock-stmt '
    character(len=*), parameter :: POINTERS = &
        'pointer-stmt target-stmt pointer-assignment-stmt nullify-stmt null-init initial-data-target '// &
        'proc-component-def-stmt proc-component-ref proc-decl '
    character(len=*), parameter :: OBJECTS = &
        'type-bound-procedure-part select-type-construct type-param-def-stmt type-param-inquiry sequence-stmt '// &
        'private-components-stmt structure-constructor '
    character(len=*), parameter :: ARRAY_STATEMENTS = &
        'where-stmt where-construct forall-stmt forall-construct ac-implied-do '
    character(len=*), parameter :: OTHER_BLOCKS = &
        'associate-construct block-construct enum-def submodule import-stmt '
    character(len=*), parameter :: OWN_OPERATORS = &
        'defined-unary-op defined-binary-op extended-intrinsic-op procedure-stmt '
    character(len=*), parameter :: INPUT_OUTPUT = &
        'open-stmt close-stmt read-stmt write-stmt print-stmt wait-stmt backspace-stmt endfile-stmt '// &
        'rewind-stmt flush-stmt inquire-stmt defined-io-generic-spec '
    character(len=*), parameter :: OTHER_NUMBERS = &
        'real-literal-constant complex-literal-constant boz-literal-constant power-op complex-part-designator '

contains

    !> An edition of the standard: 1990, 1995, 2003, 2008, 2018, 2023, or the draft of 2028.
    function fortran(year) result(g)
        integer, intent(in) :: year
        type(grammar) :: g
        g = edition(all_rules(), year)
        ! mistakes in the texts
        select case (year)
        case (1990)
            g%start = 'executable-program'
            g = g .only. [character(len=W) :: 'entity-decl = object-name [ ( array-spec ) ] [ * char-length ] '// &
                '[ = initialization-expr ]', 'entity-decl = function-name [ * char-length ]']
        case (1995)
            g = g + ['int-constant-subobject = constant-subobject']
        case (2008)
            g = g + ['other-specification-stmt = contiguous-stmt']
        end select
    end function fortran

    !> Core, in which our compilers are written (docs/core.md).
    function core() result(g)
        type(grammar) :: g
        g = fortran(2008) - (OLD_FORMS//ATTRIBUTES_APART//COARRAYS//POINTERS//OBJECTS//ARRAY_STATEMENTS//OTHER_BLOCKS// &
            OWN_OPERATORS//INPUT_OUTPUT//OTHER_NUMBERS//'concat-op error-stop-stmt separate-module-subprogram')
        g = g .only. [character(len=W) :: &
            'declaration-type-spec = intrinsic-type-spec', &
            'declaration-type-spec = TYPE ( derived-type-spec )', &
            'derived-type-spec = type-name', &
            'derived-type-stmt = TYPE [ , access-spec ] :: type-name', &
            'intrinsic-type-spec = INTEGER [ kind-selector ]', &
            'intrinsic-type-spec = LOGICAL', &
            'intrinsic-type-spec = CHARACTER char-selector', &
            'char-selector = length-selector', &
            'length-selector = ( LEN = type-param-value )', &
            'component-attr-spec = ALLOCATABLE', &
            'attr-spec = access-spec', &
            'attr-spec = ALLOCATABLE', &
            'attr-spec = INTENT ( intent-spec )', &
            'attr-spec = PARAMETER', &
            'attr-spec = EXTERNAL', &
            'array-spec = explicit-shape-spec-list', &
            'array-spec = assumed-shape-spec-list', &
            'array-spec = implied-shape-spec-list', &
            'implied-shape-spec = *', &
            'component-array-spec = explicit-shape-spec-list', &
            'component-array-spec = deferred-shape-spec-list', &
            'entity-decl = object-name [ ( array-spec ) ] [ initialization ]', &
            'component-decl = component-name [ ( component-array-spec ) ] [ component-initialization ]', &
            'array-constructor = lbracket ac-value-list rbracket', &
            'generic-spec = generic-name', &
            'interface-stmt = INTERFACE', &
            'end-interface-stmt = END INTERFACE', &
            'only = generic-spec', &
            'only = rename', &
            'variable = designator', &
            'loop-control = do-variable = scalar-int-expr , scalar-int-expr [ , scalar-int-expr ]', &
            'loop-control = WHILE ( scalar-logical-expr )', &
            'allocate-stmt = ALLOCATE ( allocation-list )', &
            'deallocate-stmt = DEALLOCATE ( allocate-object-list )', &
            'procedure-designator = procedure-name', &
            'actual-arg-spec = actual-arg', &
            'prefix-spec = RECURSIVE', &
            'suffix = RESULT ( result-name )', &
            'dummy-arg = dummy-arg-name', &
            'return-stmt = RETURN', &
            'stop-stmt = STOP [ stop-code ]', &
            'stop-code = scalar-int-constant-expr']
    end function core

    !> Fortran with the inference of LFortran (docs/lfortran-infer.md): a script needs no program unit,
    !> `:=` declares a variable.
    function lfortran_infer() result(g)
        type(grammar) :: g
        g = fortran(2023) + dialect('lfortran', [character(len=W) :: &
            'program-unit = script', &
            'script = script-part [ script-part ] ...', &
            'script-part = use-stmt', &
            'script-part = declaration-construct', &
            'script-part = execution-part-construct', &
            'action-stmt = inferred-declaration-stmt', &
            'inferred-declaration-stmt = variable-name := expr'])
    end function lfortran_infer

end module fortran_languages
