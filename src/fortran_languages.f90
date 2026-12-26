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

    ! Features: words of the language and rules. What needs them goes with them.
    character(len=*), parameter :: OLD_FORMS = &
        'DATA COMMON EQUIVALENCE NAMELIST ENTRY CONTINUE FORMAT GO DOUBLE implicit-spec stmt-function-stmt '// &
        'arithmetic-if-stmt label-do-stmt alt-return-spec char-length external-subprogram '
    character(len=*), parameter :: ATTRIBUTES = &
        'ASYNCHRONOUS BIND CONTIGUOUS DIMENSION OPTIONAL PROTECTED SAVE VALUE VOLATILE '// &
        'allocatable-stmt intent-stmt intrinsic-stmt parameter-stmt '
    character(len=*), parameter :: COARRAYS = &
        'CODIMENSION CRITICAL SYNC LOCK UNLOCK image-selector coarray-spec allocate-coarray-spec '
    character(len=*), parameter :: POINTERS = &
        'POINTER TARGET NULLIFY pointer-assignment-stmt null-init initial-data-target proc-component-ref '
    character(len=*), parameter :: OBJECTS = &
        'CLASS ABSTRACT EXTENDS SEQUENCE PROCEDURE type-bound-procedure-part select-type-construct type-param-def-stmt '// &
        'type-param-inquiry type-param-spec private-components-stmt structure-constructor '
    character(len=*), parameter :: ARRAY_STATEMENTS = &
        'WHERE FORALL CONCURRENT ac-implied-do '
    character(len=*), parameter :: OTHER_BLOCKS = &
        'ASSOCIATE BLOCK ENUM SUBMODULE IMPORT ERROR '
    character(len=*), parameter :: OWN_OPERATORS = &
        'OPERATOR ASSIGNMENT defined-unary-op defined-binary-op concat-op '
    character(len=*), parameter :: INPUT_OUTPUT = &
        'OPEN CLOSE READ WRITE PRINT WAIT BACKSPACE ENDFILE REWIND FLUSH INQUIRE '
    character(len=*), parameter :: OTHER_NUMBERS = &
        'REAL COMPLEX real-literal-constant complex-literal-constant boz-literal-constant power-op complex-part-designator '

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
        g = fortran(2008) - (OLD_FORMS//ATTRIBUTES//COARRAYS//POINTERS//OBJECTS//ARRAY_STATEMENTS//OTHER_BLOCKS// &
            OWN_OPERATORS//INPUT_OUTPUT//OTHER_NUMBERS//'ELEMENTAL IMPURE PURE STAT ERRMSG MOLD SOURCE '// &
            'type-spec keyword assumed-size-spec')
        g = g - [character(len=W) :: &
            'attr-spec = INTRINSIC', &
            'component-attr-spec = access-spec', &
            'declaration-type-spec = TYPE ( intrinsic-type-spec )', &
            'dummy-arg = *', &
            'entity-decl = function-name', &
            'prefix-spec = MODULE', &
            'prefix-spec = declaration-type-spec', &
            'procedure-designator = data-ref % binding-name', &
            'stop-code = scalar-default-char-constant-expr', &
            'variable = expr']
        g = g .only. [character(len=W) :: &
            'array-constructor = lbracket ac-spec rbracket', &
            'char-selector = length-selector', &
            'derived-type-stmt = TYPE [ , access-spec ] :: type-name', &
            'end-interface-stmt = END INTERFACE', &
            'implied-shape-spec = *', &
            'interface-stmt = INTERFACE', &
            'intrinsic-type-spec = INTEGER [ kind-selector ]', &
            'intrinsic-type-spec = LOGICAL', &
            'intrinsic-type-spec = CHARACTER char-selector', &
            'length-selector = ( LEN = type-param-value )', &
            'loop-control = do-variable = scalar-int-expr , scalar-int-expr [ , scalar-int-expr ]', &
            'loop-control = WHILE ( scalar-logical-expr )', &
            'only = generic-spec', &
            'only = rename', &
            'return-stmt = RETURN']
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
