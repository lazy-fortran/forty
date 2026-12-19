program test_forty
    !! Forty: its poses within the stage, reactions that move it, no frames
    !! while it stands still, offers only when it may be playful; its tools
    !! without a window; and the forty command finding an app by the file's
    !! type and running the verb's tool there.
    use iso_c_binding, only: c_int, c_char, c_null_char
    use fortstd, only: status_t, write_file, str_to_bytes
    use forty_face, only: forty_t, forty_quads, forty_react, forty_next_frame, forty_set_cheek, forty_offer, &
        HINT_NONE
    use forty_brain, only: brain_tools, brain_images
    use forty_apps, only: app_t, apps_find, app_for, app_tool
    use forty_cli, only: verb_call
    implicit none
    integer :: failures = 0
    call check_face()
    call check_tools()
    call check_routing()
    if (failures > 0) then
        print '(i0, a)', failures, " forty checks failed"
        error stop 1
    end if
contains

    subroutine check_face()
        type(forty_t) :: p
        real :: c(2, 4, 80), uv(2, 4, 80), a(80), eye_open, eye_shut
        integer :: n, m
        call forty_quads("idle", 0.0, c, uv, a, n)
        call check(n > 20 .and. all(c(:, :, 1:n) > -5.0) .and. all(c(1, :, 1:n) < 245.0) .and. &
            all(c(2, :, 1:n) < 195.0), "standing, every part on the stage")
        call check(all(uv(:, :, 1:n) >= 0.0 .and. uv(:, :, 1:n) <= 1.0), "parts inside the texture")
        ! the eyes (parts 9 and 10 in drawing order) close in a blink
        eye_open = c(2, 4, 9) - c(2, 1, 9)
        call forty_quads("blink", 0.1, c, uv, a, m)
        eye_shut = c(2, 4, 9) - c(2, 1, 9)
        call check(m == n .and. eye_shut < 0.2 * eye_open, "a blink closes the eyes")
        call forty_quads("celebrate", 0.5, c, uv, a, m)
        call check(m > n + 10, "confetti when it celebrates")
        p%last_input = 0.0d0
        call forty_react(p, "save", 1.0d0)
        call check(p%anim == "save" .and. abs(forty_next_frame(p, 1.0d0) - 1.0 / 30.0) < 1e-6, &
            "saving makes it move, thirty frames a second")
        p%anim = "idle"
        p%next_blink = 5.0d0
        p%next_antic = 50.0d0
        call check(abs(forty_next_frame(p, 2.0d0) - 3.0) < 1e-4, "standing still: no frame until the next blink")
        call forty_set_cheek(p, 0)
        p%next_blink = 500.0d0
        call check(forty_next_frame(p, 2.0d0) > 400.0, "calm: no antics and no sleep wake it")
        call forty_offer(p, 2, "A list?", "format.numbering", 3.0d0)
        call check(p%offer_kind == HINT_NONE, "calm: no offers")
        call forty_set_cheek(p, 1)
        call forty_offer(p, 2, "A list?", "format.numbering", 3.0d0)
        call check(p%offer_kind == 2 .and. p%bubble == "A list?" .and. p%offer_cmd == "format.numbering", &
            "playful: the app's offer with its command")
    end subroutine check_face

    subroutine check_tools()
        character(len=8) :: none(0)
        character(len=:), allocatable :: json
        json = brain_tools(none, '{"type":"function","function":{"name":"read"}}')
        call check(index(json, "run_command") == 0 .and. json(1:1) == "[", "without a window no run_command")
        json = brain_tools([character(16) :: "file.save"], '{"type":"function","function":{"name":"read"}}')
        call check(index(json, '"run_command"') > 0 .and. index(json, '"file.save"') > 0, "with one its commands")
        call check(len(brain_images("no pictures here", .true.)) == 0, "no images without PNG files")
    end subroutine check_tools

    subroutine check_routing()
        !! A stand-in app, a shell script that describes itself and echoes
        !! the tool and the arguments it was given.
        interface
            integer(c_int) function setenv(name, value, overwrite) bind(C, name="setenv")
                import :: c_int, c_char
                character(kind=c_char), intent(in) :: name(*), value(*)
                integer(c_int), value :: overwrite
            end function setenv
        end interface
        type(app_t), allocatable :: apps(:)
        type(status_t) :: st
        character(len=:), allocatable :: script, out
        logical :: failed
        integer :: ios
        script = "build/fake-app.sh"
        call write_file(script, str_to_bytes('#!/bin/sh' // achar(10) // &
            'if [ "$2" = "--list" ]; then' // achar(10) // &
            '  echo ''{"app":"fake","extensions":["fk"],"tools":[{"verb":"read","name":"fake_read",' // &
            '"description":"Reads","inputSchema":{"type":"object"},"annotations":{}}]}''' // achar(10) // &
            'else' // achar(10) // &
            '  echo "{\"result\":\"$2 $(cat $3 | tr -d ''\"'')\",\"error\":false}"' // achar(10) // &
            'fi' // achar(10)), st)
        call execute_command_line("chmod +x " // script, exitstat=ios)
        if (setenv("FORTY_APPS" // c_null_char, "no-such-app-anywhere:" // script // c_null_char, 1_c_int) /= 0) &
            error stop "setenv"
        call apps_find(apps)
        call check(size(apps) == 1, "the stand-in app found, a missing one passed over")
        if (size(apps) /= 1) return
        call check(apps(1)%name == "fake" .and. app_for(apps, "/x/a.FK") == 1 .and. app_for(apps, "a.docx") == 0, &
            "chosen by the file's type")
        call check(app_tool(apps(1), "read") == 1 .and. app_tool(apps(1), "edit") == 0, "its tools by verb")
        call verb_call("read", '{"file":"/x/a.fk"}', out, failed)
        call check(.not. failed .and. index(out, "fake_read") == 1 .and. index(out, "/x/a.fk") > 0, &
            "the verb ran the app's tool with the arguments: " // out)
        call verb_call("edit", '{"file":"/x/a.fk"}', out, failed)
        call check(failed .and. index(out, "cannot edit") > 0, "a verb the app lacks refused")
        call verb_call("read", '{"file":"/x/a.zz"}', out, failed)
        call check(failed .and. index(out, "No installed app") > 0, "a file no app opens refused")
    end subroutine check_routing

    subroutine check(ok, what)
        logical, intent(in) :: ok
        character(*), intent(in) :: what
        if (ok) return
        failures = failures + 1
        print '(a)', "FAIL: " // what
    end subroutine check
end program test_forty
