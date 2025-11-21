!> =============================================================================
!> @brief Basic smart string module with Python-like print functionality
!>
!> Provides basic string operations and sprint/fprint for convenient output.
!> =============================================================================
module smart_string_module
    use iso_fortran_env, only: output_unit
    implicit none
    private

    public :: smart_string_t
    public :: assignment(=)
    public :: from_integer, from_real, from_logical, from_character
    public :: str
    public :: sprint, fprint

    !> Main smart string type
    type :: smart_string_t
        private
        character(len=:), allocatable :: data
    contains
        procedure :: to_char
        procedure :: as_char
        procedure :: length
        procedure :: append_char
        procedure :: append_smart
        procedure :: lower
        procedure :: upper
        procedure :: strip
        procedure :: split
        procedure :: format => format_method
    end type smart_string_t

    !> Assignment interface
    interface assignment(=)
        module procedure assign_char
    end interface

    !> Screen print interface (Overloaded)
    interface sprint
        module procedure sprint_char      ! print("text")
        module procedure sprint_smart     ! print(smart_obj)
        module procedure sprint_list      ! print([str(1), str("a")]) -> "1 a"
        module procedure sprint_fmt       ! print("Val: {}", [str(1)]) -> "Val: 1"
    end interface

    !> File print interface (Overloaded)
    interface fprint
        module procedure fprint_char
        module procedure fprint_smart
        module procedure fprint_list
        module procedure fprint_fmt
    end interface

contains

    ! ==========================================================================
    ! Core Methods
    ! ==========================================================================

    !> Convert to character string
    function to_char(this) result(res)
        class(smart_string_t), intent(in) :: this
        character(len=:), allocatable :: res
        if (allocated(this%data)) then
            res = this%data
        else
            res = ''
        end if
    end function to_char
    
    !> Convert to character string (alias)
    function as_char(this) result(res)
        class(smart_string_t), intent(in) :: this
        character(len=:), allocatable :: res
        res = this%to_char()
    end function as_char

    !> Get string length
    integer function length(this) result(res)
        class(smart_string_t), intent(in) :: this
        if (allocated(this%data)) then
            res = len(this%data)
        else
            res = 0
        end if
    end function length

    !> Assignment from character string
    subroutine assign_char(this, str)
        type(smart_string_t), intent(out) :: this
        character(len=*), intent(in) :: str
        if (allocated(this%data)) deallocate(this%data)
        allocate(character(len=len(str)) :: this%data)
        this%data = str
    end subroutine assign_char

    !> Append character string
    subroutine append_char(this, str)
        class(smart_string_t), intent(inout) :: this
        character(len=*), intent(in) :: str
        character(len=:), allocatable :: temp
        
        if (.not. allocated(this%data)) then
            this%data = str
            return
        endif
        
        allocate(character(len=len(this%data) + len(str)) :: temp)
        temp = this%data // str
        if (allocated(this%data)) deallocate(this%data)
        allocate(character(len=len(temp)) :: this%data)
        this%data = temp
    end subroutine append_char

    !> Append another smart string
    subroutine append_smart(this, other)
        class(smart_string_t), intent(inout) :: this
        class(smart_string_t), intent(in) :: other
        call this%append_char(other%to_char())
    end subroutine append_smart

    !> Convert to lowercase
    function lower(this) result(result_str)
        class(smart_string_t), intent(in) :: this
        type(smart_string_t) :: result_str
        character(len=:), allocatable :: temp
        integer :: i
        
        if (.not. allocated(this%data)) then
            result_str = ""
            return
        endif
        
        allocate(character(len=len(this%data)) :: temp)
        temp = this%data
        do i = 1, len(temp)
            if (temp(i:i) >= 'A' .and. temp(i:i) <= 'Z') then
                temp(i:i) = char(ichar(temp(i:i)) + 32)
            endif
        end do
        result_str = temp
    end function lower

    !> Convert to uppercase
    function upper(this) result(result_str)
        class(smart_string_t), intent(in) :: this
        type(smart_string_t) :: result_str
        character(len=:), allocatable :: temp
        integer :: i
        
        if (.not. allocated(this%data)) then
            result_str = ""
            return
        endif
        
        allocate(character(len=len(this%data)) :: temp)
        temp = this%data
        do i = 1, len(temp)
            if (temp(i:i) >= 'a' .and. temp(i:i) <= 'z') then
                temp(i:i) = char(ichar(temp(i:i)) - 32)
            endif
        end do
        result_str = temp
    end function upper

    !> Check if character is whitespace
    logical function is_whitespace_char(c) result(res)
        character(len=1), intent(in) :: c
        res = (c == ' ' .or. c == char(9) .or. c == char(10) .or. c == char(13))
    end function is_whitespace_char

    !> Strip whitespace from both ends
    function strip(this) result(result_str)
        class(smart_string_t), intent(in) :: this
        type(smart_string_t) :: result_str
        character(len=:), allocatable :: temp
        integer :: i, j
        
        if (.not. allocated(this%data)) then
            result_str = ""
            return
        endif
        
        temp = this%data
        
        ! Find first non-whitespace character
        i = 1
        do while (i <= len(temp))
            if (.not. is_whitespace_char(temp(i:i))) exit
            i = i + 1
        end do
        
        ! Find last non-whitespace character
        j = len(temp)
        do while (j >= 1)
            if (.not. is_whitespace_char(temp(j:j))) exit
            j = j - 1
        end do
        
        if (j < i) then
            result_str = ""
        else
            result_str = temp(i:j)
        endif
    end function strip

    !> Split string by separator
    function split(this, sep) result(parts)
        class(smart_string_t), intent(in) :: this
        character(len=*), intent(in) :: sep
        type(smart_string_t), allocatable :: parts(:)
        character(len=:), allocatable :: s
        integer :: i, n, start_idx, j
        
        s = this%to_char()
        if (len(s) == 0) then
            allocate(parts(0))
            return
        endif
        
        ! Count number of tokens
        n = 1
        do i = 1, len(s) - len(sep) + 1
            if (s(i:i+len(sep)-1) == sep) then
                n = n + 1
            endif
        end do
        
        allocate(parts(n))
        
        ! Split the string
        start_idx = 1
        j = 1
        do i = 1, len(s) - len(sep) + 1
            if (s(i:i+len(sep)-1) == sep) then
                parts(j) = s(start_idx:i-1)
                j = j + 1
                start_idx = i + len(sep)
            endif
        end do
        parts(j) = s(start_idx:len(s))
    end function split

    !> Format string using Python-style formatting {}
    function format_method(this, values) result(res)
        class(smart_string_t), intent(in) :: this
        type(smart_string_t), intent(in) :: values(:)
        type(smart_string_t) :: res
        character(len=:), allocatable :: result_str
        integer :: pos, count
        
        result_str = this%to_char()
        count = 0
        
        do while (.true.)
            pos = index(result_str, '{}')
            if (pos == 0) exit
            
            count = count + 1
            if (count > size(values)) then
                ! Not enough arguments, leave placeholder or mark error
                result_str = result_str(1:pos-1) // '<missing>' // result_str(pos+2:)
            else
                ! Replace {} with argument
                result_str = result_str(1:pos-1) // values(count)%to_char() // result_str(pos+2:)
            end if
        end do
        
        res = result_str
    end function format_method

    ! ==========================================================================
    ! Constructors
    ! ==========================================================================

    function from_integer(value) result(res)
        integer, intent(in) :: value
        type(smart_string_t) :: res
        character(len=32) :: buffer
        write(buffer, '(I0)') value
        res = trim(adjustl(buffer))
    end function from_integer

    function from_real(value, precision) result(res)
        real, intent(in) :: value
        integer, intent(in), optional :: precision
        type(smart_string_t) :: res
        character(len=64) :: buffer
        character(len=20) :: format_str
        
        if (present(precision)) then
            write(format_str, "('(F0.', I0, ')')") precision
            write(buffer, format_str) value
        else
            write(buffer, '(F0.6)') value
        end if
        res = trim(adjustl(buffer))
    end function from_real

    function from_logical(value) result(res)
        logical, intent(in) :: value
        type(smart_string_t) :: res
        character(len=5) :: buffer
        ! Write Python-like True/False
        if (value) then
            buffer = "True"
        else
            buffer = "False"
        endif
        res = trim(buffer)
    end function from_logical

    function from_character(value) result(res)
        character(len=*), intent(in) :: value
        type(smart_string_t) :: res
        res = value
    end function from_character

    !> Universal constructor using class(*)
    function str(value, precision) result(res)
        class(*), intent(in) :: value
        integer, intent(in), optional :: precision
        type(smart_string_t) :: res
        
        select type (value)
        type is (integer)
            res = from_integer(value)
        type is (real)
            if (present(precision)) then
                res = from_real(value, precision)
            else
                res = from_real(value)
            end if
        type is (logical)
            res = from_logical(value)
        type is (character(len=*))
            res = from_character(value)
        type is (smart_string_t)
            res = value
        class default
            res = 'UNSUPPORTED_TYPE'
        end select
    end function str

    ! ==========================================================================
    ! SPRINT Procedures (Output to Screen)
    ! ==========================================================================

    !> Print single character string
    subroutine sprint_char(msg)
        character(len=*), intent(in) :: msg
        print '(A)', msg
    end subroutine sprint_char

    !> Print single smart string
    subroutine sprint_smart(this)
        type(smart_string_t), intent(in) :: this
        print '(A)', this%to_char()
    end subroutine sprint_smart

    !> Print list of smart strings (space separated)
    !> Usage: call sprint([str(1), str("A"), str(3.14)])
    subroutine sprint_list(args)
        type(smart_string_t), intent(in) :: args(:)
        integer :: i
        
        do i = 1, size(args)
            if (i > 1) write(output_unit, '(A)', advance='no') " "
            write(output_unit, '(A)', advance='no') args(i)%to_char()
        end do
        write(output_unit, *) ! Newline
    end subroutine sprint_list

    !> Print formatted string
    !> Usage: call sprint("Value: {}", [str(10)])
    subroutine sprint_fmt(pattern, args)
        character(len=*), intent(in) :: pattern
        type(smart_string_t), intent(in) :: args(:)
        type(smart_string_t) :: temp, formatted_s_str

        temp = pattern
        formatted_s_str = temp%format(args)
        print '(A)', formatted_s_str%to_char()
    end subroutine sprint_fmt

    ! ==========================================================================
    ! FPRINT Procedures (Output to File Unit)
    ! ==========================================================================

    !> File print single character string
    subroutine fprint_char(unit, msg)
        integer, intent(in) :: unit
        character(len=*), intent(in) :: msg
        write(unit, '(A)') msg
    end subroutine fprint_char

    !> File print single smart string
    subroutine fprint_smart(unit, this)
        integer, intent(in) :: unit
        type(smart_string_t), intent(in) :: this
        write(unit, '(A)') this%to_char()
    end subroutine fprint_smart

    !> File print list of smart strings
    subroutine fprint_list(unit, args)
        integer, intent(in) :: unit
        type(smart_string_t), intent(in) :: args(:)
        integer :: i
        
        do i = 1, size(args)
            if (i > 1) write(unit, '(A)', advance='no') " "
            write(unit, '(A)', advance='no') args(i)%to_char()
        end do
        write(unit, *) ! Newline
    end subroutine fprint_list

    !> File print formatted string
    subroutine fprint_fmt(unit, pattern, args)
        integer, intent(in) :: unit
        character(len=*), intent(in) :: pattern
        type(smart_string_t), intent(in) :: args(:)
        type(smart_string_t) :: temp, formatted_str
        
        temp = pattern
        formatted_str = temp%format(args)
        write(unit, '(A)') formatted_str%to_char()
    end subroutine fprint_fmt

end module smart_string_module