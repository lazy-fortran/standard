!> The editions of Fortran and the languages derived from them.
module fortran_languages
    use fortgram, only: grammar, edition, dialect, used, operator(+), operator(-), operator(.only.)
    use fortran_rules, only: all_rules
    implicit none
    private
    public :: fortran, core, gnu, lfortran_infer, GIVEN

    !> Rules that the standard describes in words.
    character(len=*), parameter :: GIVEN = 'letter digit rep-char'

    !> A line long enough for each way that is written here.
    integer, parameter :: W = 130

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

    !> An edition of the standard: 1966, 1977, 1990, 1995, 2003, 2008, 2018, 2023, the draft of 2028, or a
    !> language of IBM from before the first standard: 1956 is FORTRAN for the 704, 1958 is FORTRAN II.
    recursive function fortran(year) result(g)
        integer, intent(in) :: year
        type(grammar) :: g
        select case (year)
        case (1956)
            g = fortran_i()
            return
        case (1958)
            g = fortran_ii()
            return
        case (1966)
            g = fortran_66()
            return
        case (1977)
            g = fortran_77()
            return
        end select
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

    ! ------ Before Fortran 90. The texts have no rules that a program could read, so each language is written
    ! as the next one without what that one added, and with what it lost.

    !> ANSI X3.9-1978.
    recursive function fortran_77() result(g)
        type(grammar) :: g
        ! names have no underscore, and only one kind of quote
        g = fortran(1990) - (':: => % " _ == < <= > >= MODULE USE INTERFACE CONTAINS TYPE KIND RECURSIVE RESULT '// &
            'ALLOCATABLE ALLOCATE DEALLOCATE POINTER NULLIFY TARGET INTENT OPTIONAL PUBLIC PRIVATE NAMELIST NONE '// &
            'CASE WHERE WHILE CYCLE EXIT ACTION DELIM PAD POSITION READWRITE IOLENGTH ADVANCE EOR SIZE '// &
            'namelist-group-name end-do-stmt nonlabel-do-stmt do-construct-name if-construct-name keyword kind-selector '// &
            'array-constructor structure-constructor boz-literal-constant defined-unary-op defined-binary-op '// &
            'assumed-shape-spec deferred-shape-spec array-section structure-component constant-subobject')
        g = g - [character(len=W) :: &
            'data-edit-desc = B w [ . m ]', &
            'data-edit-desc = O w [ . m ]', &
            'data-edit-desc = Z w [ . m ]', &
            'data-edit-desc = EN w . d [ E e ]', &
            'data-edit-desc = ES w . d [ E e ]', &
            'inquire-spec = READ = scalar-default-char-variable', &
            'inquire-spec = WRITE = scalar-default-char-variable', &
            'parent-string = scalar-constant', &
            'rel-op = /=']
        g = g .only. [character(len=W) :: &
            'array-element = array-name ( subscript-list )', &
            'char-selector = * char-length [ , ]', &
            'control-edit-desc = blank-interp-edit-desc', &
            'control-edit-desc = position-edit-desc', &
            'control-edit-desc = sign-edit-desc', &
            'control-edit-desc = k P', &
            'control-edit-desc = :', &
            'control-edit-desc = /', &
            'end-block-data-stmt = END', &
            'end-function-stmt = END', &
            'end-program-stmt = END', &
            'end-subroutine-stmt = END', &
            'entity-decl = object-name [ ( array-spec ) ] [ * char-length ]', &
            'label-do-stmt = DO label loop-control']
    end function fortran_77

    !> USA Standard FORTRAN, X3.9-1966.
    recursive function fortran_66() result(g)
        type(grammar) :: g
        g = fortran(1977) - ('CHARACTER PARAMETER IMPLICIT INTRINSIC SAVE ENTRY PROGRAM OPEN CLOSE INQUIRE PRINT '// &
            'if-construct concat-op equiv-op substring alt-return-spec assumed-size-spec lower-bound named-constant '// &
            'char-literal-constant blank-interp-edit-desc sign-edit-desc data-implied-do internal-file-unit position-spec')
        g = g .only. [character(len=W) :: &
            'arithmetic-if-stmt = IF ( scalar-numeric-expr ) label , label , label', &
            'assigned-goto-stmt = GO TO scalar-int-variable , ( label-list )', &
            'block-data-stmt = BLOCK DATA', &
            'call-stmt = CALL subroutine-name [ ( actual-arg-spec-list ) ]', &
            'common-stmt = COMMON [ / [ common-block-name ] / ] common-block-object-list '// &
            '[ / [ common-block-name ] / common-block-object-list ] ...', &
            'computed-goto-stmt = GO TO ( label-list ) , scalar-int-variable', &
            'control-edit-desc = k P', &
            'control-edit-desc = n X', &
            'control-edit-desc = /', &
            'data-edit-desc = I w', &
            'data-edit-desc = F w . d', &
            'data-edit-desc = E w . d', &
            'data-edit-desc = G w . d', &
            'data-edit-desc = D w . d', &
            'data-edit-desc = L w', &
            'data-edit-desc = A w', &
            'data-stmt = DATA data-stmt-set [ , data-stmt-set ] ...', &
            'data-stmt-repeat = int-literal-constant', &
            'external-file-unit = do-limit', &
            'format = label', &
            'format = array-name', &
            'function-reference = function-name ( actual-arg-spec-list )', &
            'function-stmt = [ prefix ] FUNCTION function-name ( dummy-arg-name-list )', &
            'imag-part = signed-real-literal-constant', &
            'io-implied-do-control = do-variable = do-limit , do-limit [ , do-limit ]', &
            'loop-control = do-variable = do-limit , do-limit [ , do-limit ]', &
            'main-program = [ specification-part ] execution-part end-program-stmt', &
            'mult-operand = level-1-expr [ power-op level-1-expr ]', &
            'output-item = variable', &
            'output-item = ( output-item-list )', &
            'output-item = io-implied-do', &
            'input-item = variable', &
            'input-item = ( input-item-list )', &
            'input-item = io-implied-do', &
            'read-stmt = READ ( external-file-unit [ , format ] ) [ input-item-list ]', &
            'real-part = signed-real-literal-constant', &
            'return-stmt = RETURN', &
            'stmt-function-stmt = function-name ( dummy-arg-name-list ) = scalar-expr', &
            'stop-code = digit [ digit [ digit [ digit [ digit ] ] ] ]', &
            'subroutine-stmt = SUBROUTINE subroutine-name [ ( dummy-arg-name-list ) ]', &
            'subscript = [ int-literal-constant * ] scalar-int-variable [ add-op int-literal-constant ]', &
            'subscript = int-literal-constant', &
            'upper-bound = do-limit', &
            'write-stmt = WRITE ( external-file-unit , format ) [ output-item-list ]', &
            'write-stmt = WRITE ( external-file-unit ) output-item-list']
        g = g + [character(len=W) :: &
            'do-limit = int-literal-constant', &
            'do-limit = scalar-int-variable-name', &
            'actual-arg = hollerith-constant', &
            'data-stmt-constant = hollerith-constant', &
            'hollerith-constant = c H rep-char [ rep-char ] ...']
    end function fortran_66

    !> FORTRAN II of 1958, from the manual for the IBM 709 and 7090 of January 1961.
    recursive function fortran_ii() result(g)
        type(grammar) :: g
        g = fortran(1966) - ('DATA EXTERNAL type-spec rel-op not-op and-op or-op if-stmt D G L A P '// &
            'complex-literal-constant logical-literal-constant')
        g = g .only. [character(len=W) :: &
            'array-spec = int-literal-constant [ , int-literal-constant [ , int-literal-constant ] ]', &
            'backspace-stmt = BACKSPACE do-limit', &
            'common-block-object = variable-name', &
            'common-stmt = COMMON common-block-object-list', &
            'end-function-stmt = END [ ( int-literal-constant-list ) ]', &
            'end-program-stmt = END [ ( int-literal-constant-list ) ]', &
            'end-subroutine-stmt = END [ ( int-literal-constant-list ) ]', &
            'endfile-stmt = END FILE do-limit', &
            'exponent-letter = E', &
            'read-stmt = READ label [ , input-item-list ]', &
            'read-stmt = READ INPUT TAPE do-limit , label [ , input-item-list ]', &
            'read-stmt = READ TAPE do-limit , input-item-list', &
            'read-stmt = READ DRUM do-limit , do-limit , input-item-list', &
            'rewind-stmt = REWIND do-limit', &
            'write-stmt = WRITE OUTPUT TAPE do-limit , label [ , output-item-list ]', &
            'write-stmt = WRITE TAPE do-limit , output-item-list', &
            'write-stmt = WRITE DRUM do-limit , do-limit , output-item-list']
        g = g + [character(len=W) :: &
            'action-stmt = print-stmt', &
            'action-stmt = punch-stmt', &
            'action-stmt = sense-light-stmt', &
            'action-stmt = sense-stmt', &
            'data-edit-desc = O w', &
            'execution-part-construct = specification-stmt', &
            'print-stmt = PRINT label [ , output-item-list ]', &
            'punch-stmt = PUNCH label [ , output-item-list ]', &
            'sense-light-stmt = SENSE LIGHT do-limit', &
            'sense-stmt = IF ( SENSE LIGHT do-limit ) label , label', &
            'sense-stmt = IF ( SENSE SWITCH do-limit ) label , label', &
            'sense-stmt = IF ACCUMULATOR OVERFLOW label , label', &
            'sense-stmt = IF QUOTIENT OVERFLOW label , label', &
            'sense-stmt = IF DIVIDE CHECK label , label', &
            'specification-stmt = frequency-stmt', &
            'frequency-stmt = FREQUENCY frequency-list', &
            'frequency = label ( int-literal-constant-list )']
    end function fortran_ii

    !> FORTRAN for the IBM 704, from the manual of October 1956: one program without subprograms.
    recursive function fortran_i() result(g)
        type(grammar) :: g
        g = fortran(1958) .only. ['main-program = [ specification-part ] execution-part']
        g%start = 'main-program'
        g = used(g - ('CALL RETURN COMMON stmt-function-stmt hollerith-constant O X '// &
            'end-program-stmt end-function-stmt end-subroutine-stmt'))
    end function fortran_i

    !> The subset that FortFront checks as language(core). It goes when FortFront no longer uses it.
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

    !> Fortran 2023 with what nearly all compilers accept beyond it (docs/gnu.md): deleted features that old
    !> programs still have, and extensions that were never in a standard.
    function gnu() result(g)
        type(grammar) :: g
        g = fortran(2023) + dialect('gnu', [character(len=W) :: &
            'intrinsic-type-spec = REAL * int-literal-constant', &
            'intrinsic-type-spec = COMPLEX * int-literal-constant', &
            'intrinsic-type-spec = LOGICAL * int-literal-constant', &
            'integer-type-spec = INTEGER * int-literal-constant', &
            'intrinsic-type-spec = DOUBLE COMPLEX', &
            'connect-spec = CONVERT = scalar-default-char-expr', &
            'write-stmt = WRITE ( io-control-spec-list ) , output-item-list', &
            'action-stmt = pause-stmt', &
            'pause-stmt = PAUSE [ stop-code ]', &
            'action-stmt = arithmetic-if-stmt', &
            'arithmetic-if-stmt = IF ( scalar-numeric-expr ) label , label , label', &
            'do-construct = nonblock-do-construct', &
            'nonblock-do-construct = action-term-do-construct', &
            'nonblock-do-construct = outer-shared-do-construct', &
            'action-term-do-construct = label-do-stmt do-body do-term-action-stmt', &
            'do-body = [ execution-part-construct ] ...', &
            'do-term-action-stmt = action-stmt', &
            'outer-shared-do-construct = label-do-stmt do-body shared-term-do-construct', &
            'shared-term-do-construct = outer-shared-do-construct', &
            'shared-term-do-construct = inner-shared-do-construct', &
            'inner-shared-do-construct = label-do-stmt do-body do-term-shared-stmt', &
            'do-term-shared-stmt = action-stmt'])
    end function gnu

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
