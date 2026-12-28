# This file is a part of Julia. License is MIT: https://julialang.org/license

# This file tests the new Julia 1.6+ extension interface of TerminalMenus
# To trigger the new interface, at least one configuration keyword argument must be supplied.

# Check to make sure types are imported properly
@test RadioMenu{TerminalMenus.Config} <: TerminalMenus.ConfiguredMenu  # TODO Julia 2.0: delete parameter

# Constructor
@test RadioMenu(["one", "two", "three"]; charset=:ascii).pagesize == 3
@test RadioMenu(string.(1:30), pagesize=-1, charset=:ascii).pagesize == 30
@test RadioMenu(string.(1:4), pagesize=10, charset=:ascii).pagesize == 4
@test RadioMenu(string.(1:100); charset=:ascii).pagesize == 10

radio_menu = RadioMenu(string.(1:20); charset=:ascii)
@test TerminalMenus.options(radio_menu) == string.(1:20)
radio_menu.selected = 2
TerminalMenus.cancel(radio_menu)
@test radio_menu.selected == -1
@test TerminalMenus.header(radio_menu) == ""

# Output
for kws in ((charset=:ascii,),
            (charset=:unicode,),
            (cursor='@',))
    local radio_menu
    radio_menu = RadioMenu(string.(1:10); kws...)
    c = isdefined(kws, :cursor) ? kws.cursor : (kws.charset === :ascii ? '>' : '→')
    buf = IOBuffer()
    TerminalMenus.writeline(buf, radio_menu, 1, true)
    @test String(take!(buf)) == "1"
    TerminalMenus.printmenu(buf, radio_menu, 1; init=true)
    @test startswith(String(take!(buf)), "\e[2K $c 1")
    TerminalMenus.printmenu(buf, radio_menu, 2; init=true)
    @test startswith(String(take!(buf)), string("\e[2K   1\r\n\e[2K $c 2"))
end
@testset begin "cursor page"
    radio_menu = RadioMenu(string.(1:20); charset=:ascii)
    buf = IOBuffer()
    TerminalMenus.printmenu(buf, radio_menu, 19; init=true)
    @test String(take!(buf)) == "\e[2K^  11\r\n\e[2K   12\r\n\e[2K   13\r\n\e[2K   14\r\n\e[2K   15\r\n\e[2K   16\r\n\e[2K   17\r\n\e[2K   18\r\n\e[2K > 19\r\n\e[2K   20"
    TerminalMenus.printmenu(buf, radio_menu, 8; init=true)
    @test String(take!(buf)) == "\e[2K^  4\r\n\e[2K   5\r\n\e[2K   6\r\n\e[2K   7\r\n\e[2K > 8\r\n\e[2K   9\r\n\e[2K   10\r\n\e[2K   11\r\n\e[2K   12\r\n\e[2Kv  13"
    # a page of one line shows the cursor
    radio_menu = RadioMenu(string.(1:3); pagesize=1, charset=:ascii)
    TerminalMenus.printmenu(buf, radio_menu, 2; init=true)
    @test String(take!(buf)) == "\e[2KI> 2"
end
@testset "lines wider than the screen (#39198)" begin
    # the lines that are drawn on a screen of 12 columns
    function drawn(menu)
        str = sprint(context=:displaysize => (24, 12)) do io
            TerminalMenus.printmenu(io, menu, 1; init=true)
        end
        lines = split(str, "\r\n")
        @test all(startswith("\e[2K"), lines)
        return chopprefix.(lines, "\e[2K")
    end
    @test drawn(RadioMenu(["a"^9, "b"^10, "c"^200]; charset=:ascii)) ==
        [" > aaaaaaaaa", "   bbbbbbbb…", "   cccccccc…"]
    # wide characters, tabs and invalid UTF-8
    @test drawn(RadioMenu(["ハ"^4, "ハ"^5, "a\tb", "abcdef\tb", "\xff"^9, "\xff"^10]; charset=:ascii)) ==
        [" > ハハハハ", "   ハハハハ…", "   a\tb", "   abcdef…", "   " * "\xff"^9, "   " * "\xff"^8 * "…"]
    # escape sequences take no space, and are kept after the cut
    red(text) = "\e[1;31m$text\e(B\e[m"
    link(text) = "\e]8;;https://julialang.org\e\\$text\e]8;;\e\\"
    @test drawn(RadioMenu([red("a"^9), red("b"^10), link("c"^9), link("d"^10)]; charset=:ascii)) ==
        [" > " * red("a"^9), "   " * red("b"^8) * "…", "   " * link("c"^9), "   " * link("d"^8) * "…"]
    # the header, and the legacy interface
    @test drawn(MultiSelectMenu(["aaaaa", "bbbbbb"]; charset=:ascii)) ==
        ["[press: Ent…", " > [ ] aaaaa", "   [ ] bbbb…"]
    @test drawn(RadioMenu(["a"^9, "b"^10]; warn=false))[2] == "   bbbbbbbb…"
end

# Test using stdin
radio_menu = RadioMenu(string.(1:10); charset=:ascii)
@test simulate_input(radio_menu, :down, :down, :enter) == 3
radio_menu = RadioMenu(["single option"], charset=:ascii)
@test simulate_input(radio_menu, :up, :up, :down, :up, :enter) == 1
radio_menu = RadioMenu(string.(1:3), pagesize=1, charset=:ascii)
@test simulate_input(radio_menu, :down, :down, :down, :down, :enter) == 3
radio_menu = RadioMenu(["apple", "banana", "cherry"]; keybindings=collect('a':'c'), charset=:ascii)
@test simulate_input(radio_menu, 'b') == 2

# paging, home/end and cancelling
radio_menu = RadioMenu(string.(1:30), pagesize=5, charset=:ascii)
@test simulate_input(radio_menu, "\e[6~", "\e[6~", :enter) == 11
@test simulate_input(radio_menu, "\e[F", "\e[5~", :enter) == 25
@test simulate_input(radio_menu, "\e[F", "\e[H", :enter) == 1
@test radio_menu.pageoffset == 0
@test simulate_input(radio_menu, 'q') == -1
@test_throws InterruptException simulate_input(radio_menu, '\x03')
@test simulate_input(RadioMenu(["a", "b"]; ctrl_c_interrupt=false, charset=:ascii), '\x03') == -1

# with output and a message; the input is not a TTY, so raw mode is unavailable
let new_stdin = Base.BufferStream(), out = IOBuffer()
    write(new_stdin, "\e[B\r")
    term = TerminalMenus.default_terminal(; in=new_stdin, out=out)
    radio_menu = RadioMenu(["a", "b", "c", "d"], pagesize=2, charset=:ascii)
    @test (@test_logs (:warn, r"Unable to enter raw mode") request(term, "Pick one:", radio_menu)) == 2
    # a page with options above and below it shows both arrows
    @test String(take!(out)) == "Pick one:\n\e[2K > a\r\n\e[2Kv  b\r\e[1A\e[2K^> b\r\n\e[2Kv  c\n"
end
