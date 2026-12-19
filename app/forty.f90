program forty
    !! forty: the lazy-fortran apps for agents and scripts, and Forty's
    !! window. Five verbs work on every file type an installed app handles,
    !! routed by the file's extension; `forty mcp` offers them as one MCP
    !! server; `forty ask` has Forty, the assistant, do a task with them on
    !! a local model; `forty` alone or with files opens Forty's window.
    use forty_cli, only: cli_main
    use forty_window, only: window_run
    implicit none
    character(len=1024), allocatable :: names(:)
    character(len=1024) :: first
    integer :: k, n
    n = command_argument_count()
    first = ""
    if (n > 0) call get_command_argument(1, first)
    if (n == 0 .or. (index(first, ".") > 0 .and. first(1:1) /= "-")) then
        allocate (names(n))
        do k = 1, n
            call get_command_argument(k, names(k))
        end do
        call window_run(names)
    else
        call cli_main()
    end if
end program forty
