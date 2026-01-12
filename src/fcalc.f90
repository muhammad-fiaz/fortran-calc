!------------------------------------------------------------------------------
! fcalc - Command-line Mathematical Expression Evaluator
! A simple calculator supporting operators, functions, and constants
!
! Author: Muhammad Fiaz
! License: MIT
! Repository: https://github.com/muhammad-fiaz/fortran-calc
!------------------------------------------------------------------------------

! Error state module (integers only - no character variables due to gfortran 15 bug)
module error_state
    implicit none
    integer, save :: err_code = 0
    integer, save :: err_pos = 0
end module error_state

program fcalc
    use error_state
    implicit none

    ! Error codes
    integer, parameter :: ERR_NONE = 0
    integer, parameter :: ERR_INVALID_CHAR = 1
    integer, parameter :: ERR_UNEXPECTED_TOKEN = 2
    integer, parameter :: ERR_MISMATCHED_PAREN = 3
    integer, parameter :: ERR_UNKNOWN_FUNC = 4
    integer, parameter :: ERR_DIV_ZERO = 5
    integer, parameter :: ERR_INVALID_OPERAND = 6
    integer, parameter :: ERR_EMPTY_EXPR = 7
    integer, parameter :: ERR_STACK_UNDERFLOW = 8
    integer, parameter :: ERR_MATH_DOMAIN = 9
    integer, parameter :: ERR_FILE_NOT_FOUND = 10
    integer, parameter :: ERR_SYNTAX = 11

    ! Token types
    integer, parameter :: TOK_NUMBER = 1
    integer, parameter :: TOK_OPERATOR = 2
    integer, parameter :: TOK_LPAREN = 3
    integer, parameter :: TOK_RPAREN = 4
    integer, parameter :: TOK_FUNCTION = 5
    integer, parameter :: TOK_CONSTANT = 6
    integer, parameter :: TOK_END = 7

    ! Mathematical constants
    real(8), parameter :: PI = 3.14159265358979323846d0
    real(8), parameter :: E_CONST = 2.71828182845904523536d0

    ! Limits
    integer, parameter :: MAX_TOKENS = 256
    integer, parameter :: MAX_STACK = 256
    integer, parameter :: MAX_EXPR_LEN = 4096

    ! Token storage
    integer :: tok_types(MAX_TOKENS)
    real(8) :: tok_values(MAX_TOKENS)
    integer :: tok_positions(MAX_TOKENS)
    integer :: tok_count

    ! RPN queue
    integer :: rpn_types(MAX_STACK)
    real(8) :: rpn_values(MAX_STACK)
    integer :: rpn_count

    ! Program variables
    integer :: num_args, i, arg_len
    character(len=MAX_EXPR_LEN) :: expression, arg
    real(8) :: result
    logical :: success, verbose, from_file, show_help

    ! Initialize error state
    err_code = ERR_NONE
    err_pos = 0

    ! Parse command line
    num_args = command_argument_count()
    if (num_args == 0) then
        call print_usage()
        stop
    end if

    expression = ""
    verbose = .false.
    from_file = .false.
    show_help = .false.

    i = 1
    do while (i <= num_args)
        call get_command_argument(i, arg, arg_len)

        if (arg(1:arg_len) == "-h" .or. arg(1:arg_len) == "--help") then
            show_help = .true.
            exit
        else if (arg(1:arg_len) == "-v" .or. arg(1:arg_len) == "--version") then
            call print_version()
            stop
        else if (arg(1:arg_len) == "--verbose") then
            verbose = .true.
        else if (arg(1:arg_len) == "-f" .or. arg(1:arg_len) == "--file") then
            if (i + 1 > num_args) then
                write(0, "(A)") "Error: --file requires a filename"
                stop 1
            end if
            i = i + 1
            call get_command_argument(i, arg, arg_len)
            call read_file(arg(1:arg_len), expression, success)
            if (.not. success) then
                write(0, "(A)") "Error: Cannot read file: " // arg(1:arg_len)
                stop 1
            end if
            from_file = .true.
        else
            if (len_trim(expression) == 0) then
                expression = arg(1:arg_len)
            else
                expression = trim(expression) // " " // arg(1:arg_len)
            end if
        end if
        i = i + 1
    end do

    if (show_help) then
        call print_help()
        stop
    end if

    if (len_trim(expression) == 0) then
        write(0, "(A)") "Error: No expression provided"
        call print_usage()
        stop 1
    end if

    ! Evaluate the expression
    call evaluate(expression, result, success, verbose)

    if (success) then
        if (verbose) then
            write(*, "(A,G0.15)") "Result: ", result
        else
            write(*, "(G0.15)") result
        end if
    else
        stop 1
    end if

contains

    !--------------------------------------------------------------------------
    ! Tokenize: Convert expression string into tokens
    !--------------------------------------------------------------------------
    subroutine tokenize(expr, success)
        character(len=*), intent(in) :: expr
        logical, intent(out) :: success
        integer :: pos, expr_len, start_pos
        character(len=1) :: ch
        character(len=64) :: buffer
        integer :: buf_len
        real(8) :: num_val
        logical :: found_decimal
        integer :: ios

        success = .true.
        tok_count = 0
        pos = 1
        expr_len = len_trim(expr)

        if (expr_len == 0) then
            err_code = ERR_EMPTY_EXPR
            err_pos = 0
            success = .false.
            return
        end if

        do while (pos <= expr_len)
            ch = expr(pos:pos)

            ! Skip whitespace
            if (ch == " " .or. ichar(ch) == 9) then
                pos = pos + 1
                cycle
            end if

            start_pos = pos

            ! Number
            if (is_digit(ch) .or. (ch == "." .and. pos < expr_len .and. &
                is_digit(expr(pos+1:pos+1)))) then
                buffer = ""
                buf_len = 0
                found_decimal = .false.

                do while (pos <= expr_len)
                    ch = expr(pos:pos)
                    if (is_digit(ch)) then
                        buf_len = buf_len + 1
                        buffer(buf_len:buf_len) = ch
                        pos = pos + 1
                    else if (ch == "." .and. .not. found_decimal) then
                        found_decimal = .true.
                        buf_len = buf_len + 1
                        buffer(buf_len:buf_len) = ch
                        pos = pos + 1
                    else if (ch == "e" .or. ch == "E") then
                        buf_len = buf_len + 1
                        buffer(buf_len:buf_len) = ch
                        pos = pos + 1
                        if (pos <= expr_len) then
                            ch = expr(pos:pos)
                            if (ch == "+" .or. ch == "-") then
                                buf_len = buf_len + 1
                                buffer(buf_len:buf_len) = ch
                                pos = pos + 1
                            end if
                        end if
                    else
                        exit
                    end if
                end do

                read(buffer(1:buf_len), *, iostat=ios) num_val
                if (ios /= 0) then
                    err_code = ERR_SYNTAX
                    err_pos = start_pos
                    success = .false.
                    return
                end if

                call add_token(TOK_NUMBER, num_val, start_pos)
                cycle
            end if

            ! Operators
            if (ch == "+" .or. ch == "-" .or. ch == "*" .or. &
                ch == "/" .or. ch == "^") then
                call add_token(TOK_OPERATOR, real(ichar(ch), 8), start_pos)
                pos = pos + 1
                cycle
            end if

            ! Parentheses
            if (ch == "(") then
                call add_token(TOK_LPAREN, 0.0d0, start_pos)
                pos = pos + 1
                cycle
            end if

            if (ch == ")") then
                call add_token(TOK_RPAREN, 0.0d0, start_pos)
                pos = pos + 1
                cycle
            end if

            ! Identifier (function or constant)
            if (is_alpha(ch)) then
                buffer = ""
                buf_len = 0

                do while (pos <= expr_len)
                    ch = expr(pos:pos)
                    if (is_alpha(ch) .or. is_digit(ch) .or. ch == "_") then
                        buf_len = buf_len + 1
                        buffer(buf_len:buf_len) = ch
                        pos = pos + 1
                    else
                        exit
                    end if
                end do

                call to_lower(buffer(1:buf_len))

                ! Check for constants
                if (buffer(1:buf_len) == "pi") then
                    call add_token(TOK_CONSTANT, PI, start_pos)
                else if (buffer(1:buf_len) == "e") then
                    call add_token(TOK_CONSTANT, E_CONST, start_pos)
                ! Check for functions
                else if (is_function(buffer(1:buf_len))) then
                    call add_token(TOK_FUNCTION, get_func_id(buffer(1:buf_len)), start_pos)
                else
                    err_code = ERR_UNKNOWN_FUNC
                    err_pos = start_pos
                    success = .false.
                    return
                end if
                cycle
            end if

            ! Invalid character
            err_code = ERR_INVALID_CHAR
            err_pos = pos
            success = .false.
            return
        end do

        call add_token(TOK_END, 0.0d0, expr_len + 1)
    end subroutine tokenize

    !--------------------------------------------------------------------------
    ! Parse: Convert tokens to RPN using Shunting-Yard algorithm
    !--------------------------------------------------------------------------
    subroutine parse(success)
        logical, intent(out) :: success
        integer :: op_stack_types(MAX_STACK)
        real(8) :: op_stack_values(MAX_STACK)
        integer :: op_top
        integer :: i, tok_type
        real(8) :: tok_val
        logical :: expect_operand

        success = .true.
        rpn_count = 0
        op_top = 0
        expect_operand = .true.

        do i = 1, tok_count
            tok_type = tok_types(i)
            tok_val = tok_values(i)

            if (tok_type == TOK_NUMBER .or. tok_type == TOK_CONSTANT) then
                call add_rpn(tok_type, tok_val)
                expect_operand = .false.

            else if (tok_type == TOK_FUNCTION) then
                op_top = op_top + 1
                op_stack_types(op_top) = TOK_FUNCTION
                op_stack_values(op_top) = tok_val
                expect_operand = .true.

            else if (tok_type == TOK_OPERATOR) then
                ! Handle unary minus
                if (expect_operand .and. nint(tok_val) == ichar("-")) then
                    call add_rpn(TOK_NUMBER, 0.0d0)
                else if (expect_operand .and. nint(tok_val) == ichar("+")) then
                    cycle
                end if

                do while (op_top > 0)
                    if (op_stack_types(op_top) == TOK_LPAREN) exit
                    if (op_stack_types(op_top) == TOK_FUNCTION) then
                        call add_rpn(op_stack_types(op_top), op_stack_values(op_top))
                        op_top = op_top - 1
                    else if (op_stack_types(op_top) == TOK_OPERATOR) then
                        if (should_pop(op_stack_values(op_top), tok_val)) then
                            call add_rpn(op_stack_types(op_top), op_stack_values(op_top))
                            op_top = op_top - 1
                        else
                            exit
                        end if
                    else
                        exit
                    end if
                end do

                op_top = op_top + 1
                op_stack_types(op_top) = TOK_OPERATOR
                op_stack_values(op_top) = tok_val
                expect_operand = .true.

            else if (tok_type == TOK_LPAREN) then
                op_top = op_top + 1
                op_stack_types(op_top) = TOK_LPAREN
                op_stack_values(op_top) = 0.0d0
                expect_operand = .true.

            else if (tok_type == TOK_RPAREN) then
                do while (op_top > 0)
                    if (op_stack_types(op_top) == TOK_LPAREN) exit
                    call add_rpn(op_stack_types(op_top), op_stack_values(op_top))
                    op_top = op_top - 1
                end do

                if (op_top == 0) then
                    err_code = ERR_MISMATCHED_PAREN
                    err_pos = tok_positions(i)
                    success = .false.
                    return
                end if

                op_top = op_top - 1

                if (op_top > 0) then
                    if (op_stack_types(op_top) == TOK_FUNCTION) then
                        call add_rpn(op_stack_types(op_top), op_stack_values(op_top))
                        op_top = op_top - 1
                    end if
                end if
                expect_operand = .false.

            else if (tok_type == TOK_END) then
                exit
            end if
        end do

        do while (op_top > 0)
            if (op_stack_types(op_top) == TOK_LPAREN) then
                err_code = ERR_MISMATCHED_PAREN
                err_pos = 0
                success = .false.
                return
            end if
            call add_rpn(op_stack_types(op_top), op_stack_values(op_top))
            op_top = op_top - 1
        end do

        if (rpn_count == 0) then
            err_code = ERR_EMPTY_EXPR
            err_pos = 0
            success = .false.
        end if
    end subroutine parse

    !--------------------------------------------------------------------------
    ! Evaluate RPN: Compute the result using stack-based evaluation
    !--------------------------------------------------------------------------
    subroutine eval_rpn(result, success)
        real(8), intent(out) :: result
        logical, intent(out) :: success
        real(8) :: stack(MAX_STACK)
        integer :: top, i
        integer :: rtype
        real(8) :: rval, a, b, func_res
        logical :: func_ok

        success = .true.
        top = 0
        result = 0.0d0

        do i = 1, rpn_count
            rtype = rpn_types(i)
            rval = rpn_values(i)

            if (rtype == TOK_NUMBER .or. rtype == TOK_CONSTANT) then
                top = top + 1
                stack(top) = rval

            else if (rtype == TOK_OPERATOR) then
                if (top < 2) then
                    err_code = ERR_INVALID_OPERAND
                    err_pos = 0
                    success = .false.
                    return
                end if

                b = stack(top)
                top = top - 1
                a = stack(top)

                if (nint(rval) == ichar("+")) then
                    stack(top) = a + b
                else if (nint(rval) == ichar("-")) then
                    stack(top) = a - b
                else if (nint(rval) == ichar("*")) then
                    stack(top) = a * b
                else if (nint(rval) == ichar("/")) then
                    if (abs(b) < 1.0d-300) then
                        err_code = ERR_DIV_ZERO
                        err_pos = 0
                        success = .false.
                        return
                    end if
                    stack(top) = a / b
                else if (nint(rval) == ichar("^")) then
                    if (a < 0.0d0 .and. abs(b - nint(b)) > 1.0d-10) then
                        err_code = ERR_MATH_DOMAIN
                        err_pos = 0
                        success = .false.
                        return
                    end if
                    stack(top) = a ** b
                end if

            else if (rtype == TOK_FUNCTION) then
                if (top < 1) then
                    err_code = ERR_INVALID_OPERAND
                    err_pos = 0
                    success = .false.
                    return
                end if

                a = stack(top)
                call eval_function(nint(rval), a, func_res, func_ok)
                if (.not. func_ok) then
                    success = .false.
                    return
                end if
                stack(top) = func_res
            end if
        end do

        if (top /= 1) then
            err_code = ERR_SYNTAX
            err_pos = 0
            success = .false.
            return
        end if

        result = stack(1)
    end subroutine eval_rpn

    !--------------------------------------------------------------------------
    ! Main evaluation routine
    !--------------------------------------------------------------------------
    subroutine evaluate(expr, result, success, verbose)
        character(len=*), intent(in) :: expr
        real(8), intent(out) :: result
        logical, intent(out) :: success
        logical, intent(in) :: verbose

        err_code = ERR_NONE
        err_pos = 0
        result = 0.0d0

        if (verbose) then
            write(*, "(A,A)") "Expression: ", trim(expr)
        end if

        call tokenize(expr, success)
        if (.not. success) then
            call print_error(expr)
            return
        end if

        call parse(success)
        if (.not. success) then
            call print_error(expr)
            return
        end if

        call eval_rpn(result, success)
        if (.not. success) then
            call print_error(expr)
            return
        end if
    end subroutine evaluate

    !--------------------------------------------------------------------------
    ! Helper: Add token to list
    !--------------------------------------------------------------------------
    subroutine add_token(ttype, tval, tpos)
        integer, intent(in) :: ttype
        real(8), intent(in) :: tval
        integer, intent(in) :: tpos

        tok_count = tok_count + 1
        tok_types(tok_count) = ttype
        tok_values(tok_count) = tval
        tok_positions(tok_count) = tpos
    end subroutine add_token

    !--------------------------------------------------------------------------
    ! Helper: Add to RPN queue
    !--------------------------------------------------------------------------
    subroutine add_rpn(rtype, rval)
        integer, intent(in) :: rtype
        real(8), intent(in) :: rval

        rpn_count = rpn_count + 1
        rpn_types(rpn_count) = rtype
        rpn_values(rpn_count) = rval
    end subroutine add_rpn

    !--------------------------------------------------------------------------
    ! Helper: Check if character is digit
    !--------------------------------------------------------------------------
    function is_digit(ch) result(res)
        character(len=1), intent(in) :: ch
        logical :: res
        integer :: ic
        ic = ichar(ch)
        res = (ic >= ichar("0") .and. ic <= ichar("9"))
    end function is_digit

    !--------------------------------------------------------------------------
    ! Helper: Check if character is alphabetic
    !--------------------------------------------------------------------------
    function is_alpha(ch) result(res)
        character(len=1), intent(in) :: ch
        logical :: res
        integer :: ic
        ic = ichar(ch)
        res = (ic >= ichar("a") .and. ic <= ichar("z")) .or. &
              (ic >= ichar("A") .and. ic <= ichar("Z"))
    end function is_alpha

    !--------------------------------------------------------------------------
    ! Helper: Convert string to lowercase
    !--------------------------------------------------------------------------
    subroutine to_lower(str)
        character(len=*), intent(inout) :: str
        integer :: i, ic

        do i = 1, len(str)
            ic = ichar(str(i:i))
            if (ic >= 65 .and. ic <= 90) then
                str(i:i) = char(ic + 32)
            end if
        end do
    end subroutine to_lower

    !--------------------------------------------------------------------------
    ! Helper: Check if string is a known function
    !--------------------------------------------------------------------------
    function is_function(name) result(res)
        character(len=*), intent(in) :: name
        logical :: res

        res = (name == "sin" .or. name == "cos" .or. name == "tan" .or. &
               name == "log" .or. name == "ln" .or. name == "sqrt" .or. &
               name == "exp" .or. name == "abs")
    end function is_function

    !--------------------------------------------------------------------------
    ! Helper: Get function ID
    !--------------------------------------------------------------------------
    function get_func_id(name) result(id)
        character(len=*), intent(in) :: name
        real(8) :: id

        if (name == "sin") then
            id = 1.0d0
        else if (name == "cos") then
            id = 2.0d0
        else if (name == "tan") then
            id = 3.0d0
        else if (name == "log") then
            id = 4.0d0
        else if (name == "ln") then
            id = 5.0d0
        else if (name == "sqrt") then
            id = 6.0d0
        else if (name == "exp") then
            id = 7.0d0
        else if (name == "abs") then
            id = 8.0d0
        else
            id = 0.0d0
        end if
    end function get_func_id

    !--------------------------------------------------------------------------
    ! Helper: Evaluate mathematical function
    !--------------------------------------------------------------------------
    subroutine eval_function(func_id, arg, result, success)
        integer, intent(in) :: func_id
        real(8), intent(in) :: arg
        real(8), intent(out) :: result
        logical, intent(out) :: success

        success = .true.
        result = 0.0d0

        if (func_id == 1) then  ! sin
            result = sin(arg)
        else if (func_id == 2) then  ! cos
            result = cos(arg)
        else if (func_id == 3) then  ! tan
            if (abs(cos(arg)) < 1.0d-15) then
                err_code = ERR_MATH_DOMAIN
                err_pos = 0
                success = .false.
                return
            end if
            result = tan(arg)
        else if (func_id == 4) then  ! log (base 10)
            if (arg <= 0.0d0) then
                err_code = ERR_MATH_DOMAIN
                err_pos = 0
                success = .false.
                return
            end if
            result = log10(arg)
        else if (func_id == 5) then  ! ln (natural log)
            if (arg <= 0.0d0) then
                err_code = ERR_MATH_DOMAIN
                err_pos = 0
                success = .false.
                return
            end if
            result = log(arg)
        else if (func_id == 6) then  ! sqrt
            if (arg < 0.0d0) then
                err_code = ERR_MATH_DOMAIN
                err_pos = 0
                success = .false.
                return
            end if
            result = sqrt(arg)
        else if (func_id == 7) then  ! exp
            if (arg > 709.0d0) then
                err_code = ERR_MATH_DOMAIN
                err_pos = 0
                success = .false.
                return
            end if
            result = exp(arg)
        else if (func_id == 8) then  ! abs
            result = abs(arg)
        end if
    end subroutine eval_function

    !--------------------------------------------------------------------------
    ! Helper: Get operator precedence
    !--------------------------------------------------------------------------
    function get_precedence(op_code) result(prec)
        integer, intent(in) :: op_code
        integer :: prec

        if (op_code == ichar("+") .or. op_code == ichar("-")) then
            prec = 1
        else if (op_code == ichar("*") .or. op_code == ichar("/")) then
            prec = 2
        else if (op_code == ichar("^")) then
            prec = 3
        else
            prec = 0
        end if
    end function get_precedence

    !--------------------------------------------------------------------------
    ! Helper: Check if should pop operator from stack
    !--------------------------------------------------------------------------
    function should_pop(stack_op, current_op) result(res)
        real(8), intent(in) :: stack_op, current_op
        logical :: res
        integer :: stack_prec, current_prec

        stack_prec = get_precedence(nint(stack_op))
        current_prec = get_precedence(nint(current_op))

        ! Right associativity for ^
        if (nint(current_op) == ichar("^")) then
            res = (stack_prec > current_prec)
        else
            res = (stack_prec >= current_prec)
        end if
    end function should_pop

    !--------------------------------------------------------------------------
    ! Helper: Read file contents
    !--------------------------------------------------------------------------
    subroutine read_file(filename, content, success)
        character(len=*), intent(in) :: filename
        character(len=*), intent(out) :: content
        logical, intent(out) :: success
        character(len=1024) :: line
        integer :: ios, unit_num
        logical :: exists

        success = .true.
        content = ""

        inquire(file=filename, exist=exists)
        if (.not. exists) then
            success = .false.
            return
        end if

        unit_num = 20
        open(unit=unit_num, file=filename, status="old", action="read", iostat=ios)
        if (ios /= 0) then
            success = .false.
            return
        end if

        do
            read(unit_num, "(A)", iostat=ios) line
            if (ios /= 0) exit
            if (len_trim(line) == 0) cycle
            if (line(1:1) == "#") cycle

            if (len_trim(content) == 0) then
                content = trim(line)
            else
                content = trim(content) // " " // trim(line)
            end if
        end do

        close(unit_num)
    end subroutine read_file

    !--------------------------------------------------------------------------
    ! Print error message
    !--------------------------------------------------------------------------
    subroutine print_error(expr)
        character(len=*), intent(in) :: expr
        character(len=64) :: error_type
        integer :: i

        if (err_code == ERR_NONE) return

        if (err_code == ERR_INVALID_CHAR) then
            error_type = "Invalid Character"
        else if (err_code == ERR_UNEXPECTED_TOKEN) then
            error_type = "Unexpected Token"
        else if (err_code == ERR_MISMATCHED_PAREN) then
            error_type = "Mismatched Parentheses"
        else if (err_code == ERR_UNKNOWN_FUNC) then
            error_type = "Unknown Function"
        else if (err_code == ERR_DIV_ZERO) then
            error_type = "Division by Zero"
        else if (err_code == ERR_INVALID_OPERAND) then
            error_type = "Invalid Operand"
        else if (err_code == ERR_EMPTY_EXPR) then
            error_type = "Empty Expression"
        else if (err_code == ERR_STACK_UNDERFLOW) then
            error_type = "Stack Underflow"
        else if (err_code == ERR_MATH_DOMAIN) then
            error_type = "Math Domain Error"
        else if (err_code == ERR_FILE_NOT_FOUND) then
            error_type = "File Not Found"
        else if (err_code == ERR_SYNTAX) then
            error_type = "Syntax Error"
        else
            error_type = "Unknown Error"
        end if

        write(0, "(A,A)") "Error: ", trim(error_type)
        write(0, "(A,A)") "  ", trim(expr)

        if (err_pos > 0 .and. err_pos <= len_trim(expr)) then
            write(0, "(A)", advance="no") "  "
            do i = 1, err_pos - 1
                write(0, "(A)", advance="no") " "
            end do
            write(0, "(A)") "^"
        end if
    end subroutine print_error

    !--------------------------------------------------------------------------
    ! Print usage
    !--------------------------------------------------------------------------
    subroutine print_usage()
        write(*, "(A)") "Usage: fcalc [OPTIONS] EXPRESSION"
        write(*, "(A)") "       fcalc -f FILE"
        write(*, "(A)") ""
        write(*, "(A)") 'Run "fcalc --help" for more information.'
    end subroutine print_usage

    !--------------------------------------------------------------------------
    ! Print version
    !--------------------------------------------------------------------------
    subroutine print_version()
        write(*, "(A)") "fcalc 1.0.0"
        write(*, "(A)") "Copyright (c) 2026 Muhammad Fiaz"
        write(*, "(A)") "License: MIT"
    end subroutine print_version

    !--------------------------------------------------------------------------
    ! Print help
    !--------------------------------------------------------------------------
    subroutine print_help()
        write(*, "(A)") "fcalc - Command-line Mathematical Expression Evaluator"
        write(*, "(A)") ""
        write(*, "(A)") "USAGE:"
        write(*, "(A)") "    fcalc [OPTIONS] EXPRESSION"
        write(*, "(A)") "    fcalc -f FILE"
        write(*, "(A)") ""
        write(*, "(A)") "OPTIONS:"
        write(*, "(A)") "    -h, --help      Show this help message"
        write(*, "(A)") "    -v, --version   Show version information"
        write(*, "(A)") "    -f, --file      Read expression from file"
        write(*, "(A)") "    --verbose       Show detailed output"
        write(*, "(A)") ""
        write(*, "(A)") "OPERATORS:"
        write(*, "(A)") "    +   Addition"
        write(*, "(A)") "    -   Subtraction"
        write(*, "(A)") "    *   Multiplication"
        write(*, "(A)") "    /   Division"
        write(*, "(A)") "    ^   Exponentiation"
        write(*, "(A)") ""
        write(*, "(A)") "FUNCTIONS:"
        write(*, "(A)") "    sin(x)    Sine"
        write(*, "(A)") "    cos(x)    Cosine"
        write(*, "(A)") "    tan(x)    Tangent"
        write(*, "(A)") "    log(x)    Base-10 logarithm"
        write(*, "(A)") "    ln(x)     Natural logarithm"
        write(*, "(A)") "    sqrt(x)   Square root"
        write(*, "(A)") "    exp(x)    Exponential"
        write(*, "(A)") "    abs(x)    Absolute value"
        write(*, "(A)") ""
        write(*, "(A)") "CONSTANTS:"
        write(*, "(A)") "    pi        3.14159265358979..."
        write(*, "(A)") "    e         2.71828182845904..."
        write(*, "(A)") ""
        write(*, "(A)") "EXAMPLES:"
        write(*, "(A)") '    fcalc "2 + 3 * 4"'
        write(*, "(A)") '    fcalc "sin(pi/2)"'
        write(*, "(A)") '    fcalc "sqrt(2) * e^2"'
        write(*, "(A)") "    fcalc -f expressions.txt"
        write(*, "(A)") ""
        write(*, "(A)") "For more information, visit:"
        write(*, "(A)") "    https://github.com/muhammad-fiaz/fortran-calc"
    end subroutine print_help

end program fcalc
