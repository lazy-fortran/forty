program forty
    !! forty: the lazy-fortran apps for agents and scripts. Five verbs work
    !! on every file type an installed app handles, routed by the file's
    !! extension; `forty mcp` offers them as one MCP server; `forty ask`
    !! has Forty, the assistant, do a task with them on a local model.
    use forty_cli, only: cli_main
    implicit none
    call cli_main()
end program forty
