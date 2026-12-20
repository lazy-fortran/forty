module forty_apps
    !! The lazy-fortran apps Forty and its command reach: each is a program
    !! that describes itself (`APP tool --list`: its file types and its
    !! tools, each with the verb it serves: read, find, edit, render,
    !! export) and runs a tool on a file (`APP tool NAME ARGS-FILE`, its
    !! answer as JSON with "result" and "error"). A file open in an app's
    !! window is handled there, so its user sees the change. Apps are
    !! found on the PATH by name: FORTY_APPS (colon-separated) or the known
    !! ones.
    use iso_c_binding, only: c_int
    use fortstd, only: status_t, read_file, write_file, str_to_bytes
    use forty_brain, only: json_value, json_pairs, pair_t
    implicit none
    private

    public :: app_t, tool_t, apps_find, app_for, app_tool, app_call, VERBS

    ! the verbs on files, then those on what is open: present drives a deck's
    ! show in its window, open lists the documents the windows hold
    character(len=7), parameter :: VERBS(7) = [character(7) :: "read", "find", "edit", "render", "export", &
        "present", "open"]
    character(len=16), parameter :: KNOWN(1) = [character(16) :: "fortoffice"]

    type :: tool_t
        character(len=:), allocatable :: verb, name, description, schema, annotations
    end type tool_t

    type :: app_t
        character(len=:), allocatable :: name, command
        character(len=16), allocatable :: extensions(:)
        type(tool_t), allocatable :: tools(:)
    end type app_t

contains

    subroutine apps_find(apps)
        !! The apps that answer `tool --list`.
        type(app_t), allocatable, intent(out) :: apps(:)
        character(len=:), allocatable :: names, one
        character(len=4096) :: env
        integer :: n, a, b
        type(app_t) :: app
        logical :: ok
        allocate (apps(0))
        call get_environment_variable("FORTY_APPS", env, n)
        if (n > 0) then
            names = trim(env)
        else
            names = trim(KNOWN(1))
            do a = 2, size(KNOWN)
                names = names // ":" // trim(KNOWN(a))
            end do
        end if
        a = 1
        do while (a <= len(names))
            b = index(names(a:), ":")
            if (b == 0) then
                b = len(names) + 1
            else
                b = a + b - 1
            end if
            one = trim(names(a:b - 1))
            a = b + 1
            if (len(one) == 0) cycle
            call describe(one, app, ok)
            if (ok) apps = [apps, app]
        end do
    end subroutine apps_find

    subroutine describe(command, app, ok)
        !! An app's own description, from `COMMAND tool --list`.
        character(*), intent(in) :: command
        type(app_t), intent(out) :: app
        logical, intent(out) :: ok
        character(len=:), allocatable :: out, base
        type(pair_t), allocatable :: pairs(:)
        type(tool_t) :: t
        integer :: k, j, n
        ok = .false.
        call capture(command // " tool --list", out)
        if (len(out) == 0) return
        app%command = command
        app%name = json_value(out, "app")
        if (len(app%name) == 0) return
        call json_pairs(out, pairs)
        allocate (app%extensions(0), app%tools(0))
        do k = 1, size(pairs)
            if (index(pairs(k)%path, "extensions.") == 1) app%extensions = [app%extensions, &
                [character(16) :: pairs(k)%value]]
        end do
        n = 0
        do
            base = "tools." // itoa(n) // "."
            if (len(json_value(out, base // "name")) == 0) exit
            t%verb = json_value(out, base // "verb")
            t%name = json_value(out, base // "name")
            t%description = json_value(out, base // "description")
            t%schema = object_at(out, n, "inputSchema")
            t%annotations = object_at(out, n, "annotations")
            call add_tool(app, t)
            n = n + 1
        end do
        j = size(app%tools)
        ok = j > 0
    end subroutine describe

    subroutine add_tool(app, t)
        type(app_t), intent(inout) :: app
        type(tool_t), intent(in) :: t
        type(tool_t), allocatable :: more(:)
        integer :: k
        allocate (more(size(app%tools) + 1))
        do k = 1, size(app%tools)
            more(k) = app%tools(k)
        end do
        more(size(more)) = t
        call move_alloc(more, app%tools)
    end subroutine add_tool

    function object_at(text, n, key) result(obj)
        !! The JSON object under tools[n].key of an app's description, as
        !! text ("{}" without one).
        character(*), intent(in) :: text, key
        integer, intent(in) :: n
        character(len=:), allocatable :: obj
        integer :: p, k, depth, start
        character(len=:), allocatable :: tag
        logical :: quoted, escaped
        obj = "{}"
        ! the n-th occurrence of "key": then its balanced object
        tag = '"' // key // '":'
        p = 0
        do k = 0, n
            start = index(text(p + 1:), tag)
            if (start == 0) return
            p = p + start + len(tag) - 1
        end do
        start = p + 1
        do while (start <= len(text))
            if (text(start:start) == "{") exit
            start = start + 1
        end do
        depth = 0
        quoted = .false.
        escaped = .false.
        do k = start, len(text)
            if (quoted) then
                if (escaped) then
                    escaped = .false.
                else if (text(k:k) == "\") then
                    escaped = .true.
                else if (text(k:k) == '"') then
                    quoted = .false.
                end if
                cycle
            end if
            select case (text(k:k))
            case ('"'); quoted = .true.
            case ("{"); depth = depth + 1
            case ("}")
                depth = depth - 1
                if (depth == 0) then
                    obj = text(start:k)
                    return
                end if
            end select
        end do
    end function object_at

    integer function app_for(apps, file) result(k)
        !! The app for `file` by its extension, 0 if none.
        type(app_t), intent(in) :: apps(:)
        character(*), intent(in) :: file
        character(len=:), allocatable :: ext
        integer :: dot, j
        k = 0
        dot = index(file, ".", back=.true.)
        if (dot == 0) return
        ext = lower(file(dot + 1:))
        do k = 1, size(apps)
            do j = 1, size(apps(k)%extensions)
                if (trim(apps(k)%extensions(j)) == ext) return
            end do
        end do
        k = 0
    end function app_for

    integer function app_tool(app, verb) result(k)
        !! The app's tool for `verb`, 0 if it has none.
        type(app_t), intent(in) :: app
        character(*), intent(in) :: verb
        do k = 1, size(app%tools)
            if (app%tools(k)%verb == verb) return
        end do
        k = 0
    end function app_tool

    subroutine app_call(app, tool, args, result, failed)
        !! Tool `tool` of the app with JSON `args` (they name the file).
        type(app_t), intent(in) :: app
        character(*), intent(in) :: tool, args
        character(len=:), allocatable, intent(out) :: result
        logical, intent(out) :: failed
        character(len=:), allocatable :: path, out
        type(status_t) :: st
        path = scratch("args.json")
        call write_file(path, str_to_bytes(args), st)
        call capture(app%command // " tool " // tool // " " // path, out)
        result = json_value(out, "result")
        failed = json_value(out, "error") /= "false"
        if (len(out) == 0) result = app%name // " gave no answer"
    end subroutine app_call

    subroutine capture(command, out)
        !! The standard output of `command`.
        character(*), intent(in) :: command
        character(len=:), allocatable, intent(out) :: out
        character(len=:), allocatable :: path
        integer(kind=1), allocatable :: bytes(:)
        type(status_t) :: st
        integer :: ios, k, cs
        path = scratch("out.json")
        ! a program that is not there fails quietly (gfortran stops the
        ! caller on a failed command unless it asks for cmdstat)
        call execute_command_line(command // " > " // path // " 2>/dev/null", exitstat=ios, cmdstat=cs)
        out = ""
        call read_file(path, bytes, st)
        if (.not. st%ok()) return
        deallocate (out)
        allocate (character(len=size(bytes)) :: out)
        do k = 1, size(bytes)
            out(k:k) = achar(iand(int(bytes(k)), 255))
        end do
        open (newunit=k, file=path, status="old", iostat=ios)
        if (ios == 0) close (k, status="delete")
    end subroutine capture

    function scratch(name) result(path)
        !! A file of this process in the temporary directory.
        character(*), intent(in) :: name
        character(len=:), allocatable :: path
        character(len=1024) :: dir
        integer :: n
        call get_environment_variable("TMPDIR", dir, n)
        if (n == 0) dir = "/tmp"
        path = trim(dir) // "/forty-" // itoa(getpid_c()) // "-" // name
    end function scratch

    integer function getpid_c()
        interface
            integer(c_int) function getpid() bind(C, name="getpid")
                import :: c_int
            end function getpid
        end interface
        getpid_c = getpid()
    end function getpid_c

    function lower(s) result(t)
        character(*), intent(in) :: s
        character(len=len(s)) :: t
        integer :: k
        t = s
        do k = 1, len(s)
            if (s(k:k) >= "A" .and. s(k:k) <= "Z") t(k:k) = achar(iachar(s(k:k)) + 32)
        end do
    end function lower

    function itoa(n) result(s)
        integer, intent(in) :: n
        character(len=:), allocatable :: s
        character(len=16) :: b
        write (b, '(i0)') n
        s = trim(b)
    end function itoa

end module forty_apps
