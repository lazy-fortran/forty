module forty_window
    !! Forty's own window: Forty with its bubble and question box over a
    !! short list of the files it may work on (the command's arguments).
    !! A question runs as `forty ask` does, the bubble showing the answer
    !! as it is written.
    use fortui
    use fortui_backends, only: ui_init
    use fortui_layout, only: layout_available
    use forty_face, only: forty_t, forty_frame, forty_busy, forty_say, forty_react, forty_set_cheek
    use forty_brain, only: brain_t, BRAIN_IDLE
    use forty_cli, only: ask_start, ask_step
    implicit none
    private

    public :: window_run

    type(forty_t), save :: me
    type(brain_t), save :: b
    logical, save :: working = .false.
    character(len=:), allocatable, save :: files

contains

    subroutine window_run(names)
        !! The window until it is closed, for the files `names`.
        character(*), intent(in) :: names(:)
        integer :: stat, k
        files = ""
        do k = 1, size(names)
            files = files // trim(names(k)) // achar(10)
        end do
        call ui_init("auto", 520, 520, "Forty", stat=stat)
        if (stat /= 0) then
            print '(a)', "forty: no window here; use forty ask"
            return
        end if
        call forty_react(me, "open", ui_time())
        call forty_say(me, "Hello! I'm Forty. What shall I do with your documents?", ui_time(), 8.0)
        do while (.not. ui_should_close())
            call ui_frame_begin()
            call frame()
            call ui_present()
        end do
        call ui_shutdown()
    end subroutine window_run

    subroutine frame()
        real :: w, h
        character(len=:), allocatable :: action, said
        logical :: finished, failed
        double precision :: now
        now = ui_time()
        call column_begin(8.0)
        call text("Forty", style=UI_TITLE)
        if (len(files) > 0) then
            call text("Files: " // shown(files), style=UI_CAPTION, width=UI_FILL)
        else
            call text("Name the files in your question, or start forty with them.", style=UI_CAPTION, width=UI_FILL)
        end if
        call column_end()
        call layout_available(w, h)
        if (working) then
            call ask_step(b, said, finished, failed)
            call forty_busy(me, .not. finished, said, now)
            if (finished) working = .false.
        end if
        action = forty_frame(me, now, max(0.0, w - 240.0), max(60.0, h - 190.0), 1.0, 60.0)
        if (len(action) > 4) then
            if (action(1:4) == "ask:" .and. .not. working) then
                call ask_start(b, action(5:), files, said, failed)
                if (failed) then
                    call forty_say(me, said, now, 8.0)
                else
                    working = .true.
                    call forty_busy(me, .true., "", now)
                end if
            end if
        end if
        select case (action)
        case ("cheek:0"); call forty_set_cheek(me, 0)
        case ("cheek:1"); call forty_set_cheek(me, 1)
        case ("cheek:2"); call forty_set_cheek(me, 2)
        case ("hide"); call ui_request_quit()
        end select
    end subroutine frame

    function shown(list) result(s)
        !! The files of a list, one a line, joined by commas.
        character(*), intent(in) :: list
        character(len=:), allocatable :: s
        integer :: k
        s = trim(list)
        if (len(s) > 0) then
            if (s(len(s):len(s)) == achar(10)) s = s(:len(s) - 1)
        end if
        do while (index(s, achar(10)) > 0)
            k = index(s, achar(10))
            s = s(:k - 1) // ", " // s(k + 1:)
        end do
    end function shown

end module forty_window
