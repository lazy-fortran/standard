!> The intrinsic procedures of the dialect gnu that Fortran 2023 does not have (docs/gnu.md), one per row:
!>
!>     name  form  result  arguments
!>
!> Form: elemental, function or subroutine. A name can have a row as a function and one as a subroutine.
!> Result: first (the type of the first argument), part (real with the kind of a complex argument), integer,
!> second (that of the second one), unsigned (an integer without sign, with the kind of `kind`), short (integer(int16)), long (integer(int64)), real, double, complex, double-complex, logical, text, none.
!> Arguments: a name, `:` or `?` if it can be missing, then what is accepted: i integer, r real, c complex,
!> d real(real64), z complex(real64), l logical, h character, b a pattern like z'ff', p procedure, t the type of the first argument, . all types. After it `=` one
!> value, `1` an array with one dimension.
module gnu_intrinsics
    implicit none
    private
    public :: gnu_procedures

    integer, parameter :: W = 80

contains

    function gnu_procedures() result(rows)
        character(len=W), allocatable :: rows(:)
        rows = [character(len=W) :: &
            'dcmplx     elemental  double-complex  x:ircb y?irb', &
            'complex    elemental  complex         x:ir y:ir', &
            'dconjg     elemental  first           z:z', &
            'dfloat     elemental  double          a:i', &
            'dreal      elemental  double          a:z', &
            'dimag      elemental  double          z:z', &
            'imag       elemental  part            z:c', &
            'imagpart   elemental  part            z:c', &
            'realpart   elemental  part            z:c', &
            'isnan      elemental  logical         x:r', &
            'cotan      elemental  first           x:rc', &
            'cotand     elemental  first           x:r', &
            'dcotan     elemental  first           x:d', &
            'dcotand    elemental  first           x:d', &
            'dacosd     elemental  first           x:d', &
            'dasind     elemental  first           x:d', &
            'datand     elemental  first           x:d', &
            'datan2d    elemental  first           y:d x:d', &
            'dcosd      elemental  first           x:d', &
            'dsind      elemental  first           x:d', &
            'dtand      elemental  first           x:d', &
            'lnblnk     elemental  integer         string:h', &
            'and        elemental  first           i:il j:t', &
            'or         elemental  first           i:il j:t', &
            'xor        elemental  first           i:il j:t', &
            'dasinh     elemental  first           x:d', &
            'dacosh     elemental  first           x:d', &
            'datanh     elemental  first           x:d', &
            'derf       elemental  first           x:d', &
            'derfc      elemental  first           x:d', &
            'dgamma     elemental  first           x:d', &
            'lgamma     elemental  first           x:r', &
            'algama     elemental  first           x:r', &
            'dlgama     elemental  first           x:d', &
            'besj0      elemental  first           x:r', &
            'dbesj0     elemental  first           x:d', &
            'besj1      elemental  first           x:r', &
            'dbesj1     elemental  first           x:d', &
            'besy0      elemental  first           x:r', &
            'dbesy0     elemental  first           x:d', &
            'besy1      elemental  first           x:r', &
            'dbesy1     elemental  first           x:d', &
            'besjn      elemental  second          n:i x:r', &
            'dbesjn     elemental  second          n:i x:d', &
            'besyn      elemental  second          n:i x:r', &
            'dbesyn     elemental  second          n:i x:d', &
            'cdabs      elemental  part            a:z', &
            'zabs       elemental  part            a:z', &
            'cdcos      elemental  first           x:z', &
            'zcos       elemental  first           x:z', &
            'cdexp      elemental  first           x:z', &
            'zexp       elemental  first           x:z', &
            'cdlog      elemental  first           x:z', &
            'zlog       elemental  first           x:z', &
            'cdsin      elemental  first           x:z', &
            'zsin       elemental  first           x:z', &
            'cdsqrt     elemental  first           x:z', &
            'zsqrt      elemental  first           x:z', &
            'int2       elemental  short           a:irc', &
            'int8       elemental  long            a:irc', &
            'uint       elemental  unsigned        a:ircb kind?i=', &
            'umaskl     elemental  unsigned        i:i kind?i=', &
            'umaskr     elemental  unsigned        i:i kind?i=', &
            'selected_unsigned_kind function integer r:i=', &
            'lshift     elemental  first           i:i shift:i', &
            'rshift     elemental  first           i:i shift:i', &
            'sizeof     function   long            x:.', &
            'loc        function   long            x:.', &
            'access     function   integer         name:h= mode:h=', &
            'chdir      function   integer         name:h=', &
            'chdir      subroutine none            name:h= status?i=', &
            'chmod      function   integer         name:h= mode:h=', &
            'chmod      subroutine none            name:h= mode:h= status?i=', &
            'getcwd     function   integer         c:h=', &
            'getcwd     subroutine none            c:h= status?i=', &
            'link       function   integer         path1:h= path2:h=', &
            'link       subroutine none            path1:h= path2:h= status?i=', &
            'symlnk     function   integer         path1:h= path2:h=', &
            'symlnk     subroutine none            path1:h= path2:h= status?i=', &
            'rename     function   integer         path1:h= path2:h=', &
            'rename     subroutine none            path1:h= path2:h= status?i=', &
            'unlink     function   integer         path:h=', &
            'unlink     subroutine none            path:h= status?i=', &
            'umask      function   integer         mask:i=', &
            'umask      subroutine none            mask:i= old?i=', &
            'stat       function   integer         name:h= values:i1', &
            'stat       subroutine none            name:h= values:i1 status?i=', &
            'lstat      function   integer         name:h= values:i1', &
            'lstat      subroutine none            name:h= values:i1 status?i=', &
            'fstat      function   integer         unit:i= values:i1', &
            'fstat      subroutine none            unit:i= values:i1 status?i=', &
            'fnum       function   integer         unit:i=', &
            'isatty     function   logical         unit:i=', &
            'ttynam     function   text            unit:i=', &
            'ttynam     subroutine none            unit:i= name:h=', &
            'flush      subroutine none            unit?i=', &
            'ftell      function   long            unit:i=', &
            'ftell      subroutine none            unit:i= offset:i=', &
            'fseek      subroutine none            unit:i= offset:i= whence:i= status?i=', &
            'fgetc      function   integer         unit:i= c:h=', &
            'fgetc      subroutine none            unit:i= c:h= status?i=', &
            'fputc      function   integer         unit:i= c:h=', &
            'fputc      subroutine none            unit:i= c:h= status?i=', &
            'fget       function   integer         c:h=', &
            'fget       subroutine none            c:h= status?i=', &
            'fput       function   integer         c:h=', &
            'fput       subroutine none            c:h= status?i=', &
            'iargc      function   integer', &
            'getarg     subroutine none            pos:i= value:h=', &
            'getenv     subroutine none            name:h= value:h=', &
            'system     function   integer         command:h=', &
            'system     subroutine none            command:h= status?i=', &
            'getpid     function   integer', &
            'getuid     function   integer', &
            'getgid     function   integer', &
            'getlog     subroutine none            c:h=', &
            'hostnm     function   integer         c:h=', &
            'hostnm     subroutine none            c:h= status?i=', &
            'kill       function   integer         pid:i= sig:i=', &
            'kill       subroutine none            pid:i= sig:i= status?i=', &
            'signal     function   integer         number:i= handler:pi=', &
            'signal     subroutine none            number:i= handler:pi= status?i=', &
            'alarm      subroutine none            seconds:i= handler:pi= status?i=', &
            'sleep      subroutine none            seconds:i=', &
            'exit       subroutine none            status?i=', &
            'abort      subroutine none', &
            'backtrace  subroutine none', &
            'ierrno     function   integer', &
            'gerror     subroutine none            result:h=', &
            'perror     subroutine none            string:h=', &
            'malloc     function   long            size:i=', &
            'free       subroutine none            ptr:i=', &
            'etime      function   real            values:r1', &
            'etime      subroutine none            values:r1 time:r=', &
            'dtime      function   real            values:r1', &
            'dtime      subroutine none            values:r1 time:r=', &
            'second     function   real', &
            'second     subroutine none            time:r=', &
            'secnds     function   first           x:r=', &
            'mclock     function   integer', &
            'mclock8    function   long', &
            'time       function   integer', &
            'time8      function   long', &
            'ctime      function   text            time:i=', &
            'ctime      subroutine none            time:i= result:h=', &
            'fdate      function   text', &
            'fdate      subroutine none            date:h=', &
            'gmtime     subroutine none            time:i= values:i1', &
            'ltime      subroutine none            time:i= values:i1', &
            'idate      subroutine none            values:i1', &
            'itime      subroutine none            values:i1', &
            'irand      function   integer         i?i=', &
            'rand       function   real            i?i=', &
            'ran        function   real            i?i=', &
            'srand      subroutine none            seed:i=']
    end function gnu_procedures

end module gnu_intrinsics
