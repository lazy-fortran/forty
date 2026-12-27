module forty_cli
    !! The forty command:
    !!
    !!     forty apps                      the apps, their file types and tools
    !!     forty read|find|edit|render|export|present FILE [JSON]
    !!     forty open                      the documents open in windows
    !!                                     the verb's tool of FILE's app, with
    !!                                     JSON's further arguments
    !!     forty mcp                       the verbs as one MCP server
    !!     forty ask "REQUEST" [FILE...]   Forty does it on a local model
    !!                                     (FORTY_ENDPOINT, FORTY_MODEL,
    !!                                     FORTY_KEY, FORTY_EFFORT: high)
    use fortmcp, only: mcp_server_t, mcp_server_init, mcp_server_add_tool, mcp_server_run, mcp_extract_param
    use iso_fortran_env, only: int64
    use fortstd_json_build, only: json_escape_string
    use fortstd_system, only: time_sleep
    use forty_apps, only: app_t, apps_find, app_for, app_tool, app_call, VERBS
    use forty_brain, only: brain_t, brain_ask, brain_poll, brain_results, brain_tools, brain_images, json_value, &
        BRAIN_BUSY, BRAIN_DONE, BRAIN_FAILED, BRAIN_CALLS
    implicit none
    private

    public :: cli_main, verb_call, ask, ask_start, ask_step

    type(app_t), allocatable, save :: apps(:)
    character(len=*), parameter :: NL = achar(10)
    character(len=*), parameter :: SYSTEM = "You are Forty, the assistant of the lazy-fortran apps, a cheerful " // &
        "punch card. You work on the user's files with the tools read, find, edit, render and export, each " // &
        "given the file's absolute path. Read or find first to get the addresses edits take, then make the " // &
        "changes in as few edit calls as you can. Say you did something only if the tool's answer shows it, " // &
        "and fix the problems an edit's answer lists. After changing how a document looks, render it and look " // &
        "at the pages before you answer. Answer in at most three short sentences, in the language of the " // &
        "request, without markdown."

contains

    subroutine cli_main()
        character(len=:), allocatable :: cmd, file, extra, out, request, files
        logical :: failed
        integer :: k, n
        cmd = arg(1)
        select case (cmd)
        case ("apps")
            call apps_find(apps)
            if (size(apps) == 0) then
                print '(a)', "No apps found: install fortoffice, or name apps in FORTY_APPS."
                return
            end if
            do k = 1, size(apps)
                print '(a)', apps(k)%name // " (" // apps(k)%command // "): " // joined(apps(k)%extensions)
            end do
        case ("open")
            call apps_find(apps)
            call verb_call(cmd, "{}", out, failed)
            print '(a)', out
            if (failed) stop 1, quiet=.true.
        case ("read", "find", "edit", "render", "export", "present")
            file = arg(2)
            extra = arg(3)
            if (len(file) == 0) then
                print '(a)', "usage: forty " // cmd // " FILE [JSON]"
                stop 2, quiet=.true.
            end if
            call apps_find(apps)
            call verb_call(cmd, merged(file, extra), out, failed)
            print '(a)', out
            if (failed) stop 1, quiet=.true.
        case ("mcp")
            call serve()
        case ("ask")
            request = arg(2)
            files = ""
            n = command_argument_count()
            do k = 3, n
                files = files // arg(k) // NL
            end do
            call apps_find(apps)
            call ask(request, files, out, failed)
            print '(a)', out
            if (failed) stop 1, quiet=.true.
        case ("", "-h", "--help", "help")
            print '(a)', "forty [FILE...] | forty apps | forty read|find|edit|render|export|present FILE [JSON] | " // &
                'forty open | forty mcp | forty ask "REQUEST" [FILE...]'
        case default
            print '(a)', "forty: unknown command " // cmd // "; try forty --help"
            stop 2, quiet=.true.
        end select
    end subroutine cli_main

    subroutine verb_call(verb, args, out, failed)
        !! The verb's tool of the app for the file `args` name.
        character(*), intent(in) :: verb, args
        character(len=:), allocatable, intent(out) :: out
        logical, intent(out) :: failed
        character(len=:), allocatable :: file, one
        integer :: a, t
        logical :: one_failed
        failed = .true.
        if (.not. allocated(apps)) call apps_find(apps)
        if (verb == "open") then
            ! every app's open documents
            out = ""
            failed = .false.
            do a = 1, size(apps)
                t = app_tool(apps(a), verb)
                if (t == 0) cycle
                call app_call(apps(a), apps(a)%tools(t)%name, "{}", one, one_failed)
                if (.not. one_failed) out = out // one
            end do
            if (len(out) == 0) out = "No document is open in an app's window."
            return
        end if
        file = json_value(args, "file")
        if (len(file) == 0) then
            out = "Missing file: the absolute path of the document."
            return
        end if
        a = app_for(apps, file)
        if (a == 0) then
            out = "No installed app opens " // file // "; forty apps lists them."
            return
        end if
        t = app_tool(apps(a), verb)
        if (t == 0) then
            out = apps(a)%name // " cannot " // verb // " " // file // "."
            return
        end if
        call app_call(apps(a), apps(a)%tools(t)%name, args, out, failed)
    end subroutine verb_call

    ! --- MCP ------------------------------------------------------------------------------

    subroutine serve()
        !! The verbs as MCP tools, each described by the first app that has
        !! it and naming every app's file types.
        type(mcp_server_t) :: s
        integer :: v, a, t
        character(len=:), allocatable :: kinds
        call apps_find(apps)
        kinds = ""
        do a = 1, size(apps)
            if (a > 1) kinds = kinds // ", "
            kinds = kinds // joined(apps(a)%extensions)
        end do
        call mcp_server_init(s, "forty", "The lazy-fortran apps' documents (" // kinds // ") read, found, edited, " // &
            "rendered and exported.")
        do v = 1, size(VERBS)
            do a = 1, size(apps)
                t = app_tool(apps(a), trim(VERBS(v)))
                if (t == 0) cycle
                call mcp_server_add_tool(s, trim(VERBS(v)), apps(a)%tools(t)%description // " Files: " // kinds // &
                    ".", apps(a)%tools(t)%schema, apps(a)%tools(t)%annotations)
                exit
            end do
        end do
        call mcp_server_run(s, act)
    end subroutine serve

    subroutine act(action, params, response, is_error)
        character(len=*), intent(in) :: action, params
        character(len=:), allocatable, intent(out) :: response
        logical, intent(out) :: is_error
        character(len=:), allocatable :: args, images
        call mcp_extract_param(params, "arguments", args)
        if (len_trim(args) == 0) args = "{}"
        call verb_call(action, args, response, is_error)
        ! rendered pages as images the agent can look at
        if (action == "render" .and. .not. is_error) then
            images = brain_images(response, .true.)
            if (len(images) > 0) response = '{"content":[{"type":"text","text":"' // json_escape_string(response) // &
                '"},' // images // '],"isError":false}'
        end if
    end subroutine act

    ! --- Forty on its own -----------------------------------------------------------------

    subroutine ask(request, files, out, failed)
        !! Forty does `request` with the apps' tools on the files (one a
        !! line), looking at what it renders, until it answers in words.
        character(*), intent(in) :: request, files
        character(len=:), allocatable, intent(out) :: out
        logical, intent(out) :: failed
        type(brain_t) :: b
        logical :: finished
        call headless_network()
        call ask_start(b, request, files, out, failed)
        if (failed) return
        do
            call ask_step(b, out, finished, failed)
            if (finished) return
            call time_sleep(50000000_int64)
        end do
    end subroutine ask

    subroutine ask_start(b, request, files, out, failed)
        !! The request sent to the model (FORTY_ENDPOINT, FORTY_MODEL,
        !! FORTY_KEY) with the apps' tools; `failed` with the reason in `out`
        !! when there are no apps.
        type(brain_t), intent(inout) :: b
        character(*), intent(in) :: request, files
        character(len=:), allocatable, intent(out) :: out
        logical, intent(out) :: failed
        character(len=:), allocatable :: tools
        character(len=4096) :: env
        character(len=8) :: no_commands(0)
        integer :: n, v, a, t
        failed = .true.
        out = ""
        if (.not. allocated(apps)) call apps_find(apps)
        call get_environment_variable("FORTY_ENDPOINT", env, n)
        b%endpoint = "http://127.0.0.1:8080/v1"
        if (n > 0) b%endpoint = trim(env)
        call get_environment_variable("FORTY_MODEL", env, n)
        b%model = "local"
        if (n > 0) b%model = trim(env)
        call get_environment_variable("FORTY_KEY", env, n)
        b%key = ""
        if (n > 0) b%key = trim(env)
        call get_environment_variable("FORTY_EFFORT", env, n)
        b%effort = "high"
        if (n > 0) b%effort = trim(env)
        tools = ""
        do v = 1, size(VERBS)
            do a = 1, size(apps)
                t = app_tool(apps(a), trim(VERBS(v)))
                if (t == 0) cycle
                if (len(tools) > 0) tools = tools // ","
                tools = tools // '{"type":"function","function":{"name":"' // trim(VERBS(v)) // '","description":"' // &
                    json_escape_string(apps(a)%tools(t)%description) // '","parameters":' // &
                    apps(a)%tools(t)%schema // '}}'
                exit
            end do
        end do
        if (len(tools) == 0) then
            out = "No apps found: install fortoffice, or name apps in FORTY_APPS."
            return
        end if
        b%tools = brain_tools(no_commands, tools)
        call brain_ask(b, SYSTEM, request, "Files:" // NL // files)
        failed = .false.
    end subroutine ask_start

    subroutine ask_step(b, out, finished, failed)
        !! What arrived from the model: tool calls run and answered (pages
        !! it rendered shown to it), or its answer in `out` once finished.
        type(brain_t), intent(inout) :: b
        character(len=:), allocatable, intent(out) :: out
        logical, intent(out) :: finished, failed
        character(len=:), allocatable :: pictures, one, images
        character(len=:), allocatable :: outs(:)
        integer :: k
        logical :: bad
        finished = .false.
        failed = .false.
        out = ""
        if (allocated(b%answer)) out = b%answer
        select case (brain_poll(b))
        case (BRAIN_BUSY)
            continue
        case (BRAIN_CALLS)
            allocate (character(len=65536) :: outs(b%n_calls))
            pictures = ""
            do k = 1, b%n_calls
                call verb_call(b%calls(k)%name, b%calls(k)%args, one, bad)
                outs(k) = one
                if (tracing()) write (0, '(a)') "forty: " // b%calls(k)%name // " " // clip(b%calls(k)%args, 400) // &
                    NL // "  -> " // clip(one, 400)
                if (b%calls(k)%name == "render" .and. .not. bad) then
                    images = brain_images(one, .false.)
                    if (len(pictures) > 0 .and. len(images) > 0) pictures = pictures // ","
                    pictures = pictures // images
                end if
            end do
            call brain_results(b, outs, pictures)
        case (BRAIN_DONE)
            out = b%answer
            finished = .true.
        case default
            out = "Forty could not finish: " // b%error
            finished = .true.
            failed = .true.
        end select
    end subroutine ask_step

    subroutine headless_network()
        !! FortUI without a window, with its network of the system for the model's
        !! stream (a window brings its own).
        use iso_c_binding, only: c_null_funptr
        use fortui_backends, only: ui_init
        use fortui_net, only: net_use
        use fortui_net_system, only: system_transport
        integer :: stat
        call ui_init("headless", 80, 24, "forty", stat=stat)
        call net_use(system_transport(c_null_funptr))
    end subroutine headless_network

    ! --- helpers --------------------------------------------------------------------------

    logical function tracing()
        !! FORTY_TRACE set: each tool call and its answer on standard error.
        integer :: n
        call get_environment_variable("FORTY_TRACE", length=n)
        tracing = n > 0
    end function tracing

    function clip(t, n) result(s)
        character(*), intent(in) :: t
        integer, intent(in) :: n
        character(len=:), allocatable :: s
        s = t
        if (len(s) > n) s = s(:n) // "..."
    end function clip

    function arg(k) result(s)
        integer, intent(in) :: k
        character(len=:), allocatable :: s
        integer :: n
        call get_command_argument(k, length=n)
        allocate (character(len=n) :: s)
        if (n > 0) call get_command_argument(k, s)
    end function arg

    function merged(file, extra) result(json)
        !! {"file":FILE} with the members of JSON object `extra` added.
        character(*), intent(in) :: file, extra
        character(len=:), allocatable :: json, inner
        json = '{"file":"' // json_escape_string(file) // '"'
        inner = trim(adjustl(extra))
        if (len(inner) >= 2) then
            if (inner(1:1) == "{" .and. len_trim(inner(2:len(inner) - 1)) > 0) json = json // "," // inner(2:len(inner) - 1)
        end if
        json = json // "}"
    end function merged

    function joined(list) result(s)
        character(*), intent(in) :: list(:)
        character(len=:), allocatable :: s
        integer :: k
        s = ""
        do k = 1, size(list)
            if (k > 1) s = s // " "
            s = s // trim(list(k))
        end do
    end function joined

end module forty_cli
