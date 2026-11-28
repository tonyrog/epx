%%% @doc Regression tests for the defects listed in epx_bugs.md
%%%
%%% Run: erl -pa ebin -pa test -noshell -eval 'eunit:test(epx_regression_tests, [verbose]), halt().'
%%%
%%% Many of the original defects crashed the VM, so a failing test
%%% may show up as a dead emulator rather than an eunit failure.
-module(epx_regression_tests).
-include_lib("eunit/include/eunit.hrl").
-include("../include/epx_image.hrl").

-define(RED,   {255,255,0,0}).
-define(BLUE,  {255,0,0,255}).
-define(BLACK, {255,0,0,0}).

%% pixel helpers
px(P, X, Y) -> epx:pixmap_get_pixel(P, X, Y).

new(W, H) -> new(W, H, argb).
new(W, H, Fmt) ->
    P = epx:pixmap_create(W, H, Fmt),
    epx:pixmap_fill(P, ?BLACK),
    P.

%% Set of {X,Y} where pixel is not black
painted(P) ->
    W = epx:pixmap_info(P, width),
    H = epx:pixmap_info(P, height),
    [{X,Y} || Y <- lists:seq(0,H-1), X <- lists:seq(0,W-1),
	      px(P,X,Y) =/= ?BLACK].

rows(P) -> lists:usort([Y || {_,Y} <- painted(P)]).
cols(P) -> lists:usort([X || {X,_} <- painted(P)]).

solid_gc() ->
    Gc = epx:gc_create(),
    epx:gc_set(Gc, fill_style, solid),
    epx:gc_set(Gc, fill_color, ?RED),
    epx:gc_set(Gc, foreground_color, ?RED),
    epx:gc_set(Gc, border_color, ?BLUE),
    Gc.

%% 1. sub pixmap has transform and bytes_per_pixel
sub_pixmap_test() ->
    P = new(4, 4),
    S1 = epx:pixmap_sub_pixmap(P, -1, -1, 2, 2),
    ?BLACK = px(S1, 0, 0),
    S2 = epx:pixmap_sub_pixmap(P, 1, 1, 2, 2),
    ok = epx:pixmap_put_pixel(S2, 0, 0, ?RED),
    ?RED = px(P, 1, 1),
    ?assertEqual(4, epx:pixmap_info(S2, bytes_per_pixel)).

%% 2. horizontal scroll by more than the width, and rotate between two
scroll_horizontal_test() ->
    [begin
	 P = new(4, 3),
	 epx:pixmap_put_pixel(P, 0, 0, ?RED),
	 ok = epx:pixmap_scroll(P, P, A, 0, false, ?BLUE),
	 ?BLUE = px(P, 0, 0)
     end || A <- [4, 5, 6, 100, -4, -5, -100]],
    S = new(4, 3),
    D = new(4, 3),
    epx:pixmap_put_pixel(S, 0, 0, ?RED),
    ok = epx:pixmap_scroll(S, D, 1, 0, true, ?BLUE),
    ?RED = px(D, 1, 0),
    ok = epx:pixmap_scroll(S, D, -1, 0, true, ?BLUE),
    ?RED = px(D, 3, 0),
    ok = epx:pixmap_scroll(S, D, 9, 0, true, ?BLUE),
    ?RED = px(D, 1, 0).

%% 3. vertical scroll into a smaller target, in place rotate with padding
scroll_vertical_test() ->
    S = new(4, 100),
    D = new(4, 2),
    epx:pixmap_put_pixel(S, 0, 1, ?RED),
    ok = epx:pixmap_scroll(S, D, 0, 1, false, ?BLUE),
    ?RED = px(D, 0, 0),
    ok = epx:pixmap_scroll(S, D, 0, -1, false, ?BLUE),
    ?BLUE = px(D, 0, 0),
    P = new(3, 100),
    epx:pixmap_put_pixel(P, 2, 0, ?RED),
    ok = epx:pixmap_scroll(P, P, 0, -50, true, ?BLUE),
    ?RED = px(P, 2, 50),
    ok = epx:pixmap_scroll(P, P, 0, 50, true, ?BLUE),
    ?RED = px(P, 2, 0).

%% 4. short data and formats without unpack
put_pixels_test() ->
    P = new(2, 2),
    ?assertError(badarg, epx:pixmap_put_pixels(P,0,0,2,2,argb,
					       <<0:(15*8)>>,[])),
    ?assertError(badarg, epx:pixmap_put_pixels(P,0,0,2,2,argb,
					       <<0:(12*8)>>,[])),
    ok = epx:pixmap_put_pixels(P,0,0,2,2,argb,
			       <<255,255,0,0, 0:(12*8)>>,[]),
    ?RED = px(P, 0, 0),
    [?assertError(badarg, epx:pixmap_put_pixels(P,0,0,1,1,F,<<0:64>>,[])) ||
	F <- [r16, a16, l16, r4g4b4a4, r3g3b2, r2g3b2, r10g10b10a2]].

%% 5. get_pixels copies the pixels, an empty rectangle has none
get_pixels_all_test() ->
    P = new(2, 2),
    <<>> = epx:pixmap_get_pixels(P, 0, 0, 0, 0),
    B = epx:pixmap_get_pixels(P, 0, 0, 2, 2),
    16 = byte_size(B),
    epx:pixmap_fill(P, ?RED),
    ?assertEqual(B, epx:pixmap_get_pixels(new(2, 2), 0, 0, 2, 2)).

%% 6. copy area with source cut by its clip moves the target too
copy_area_clip_test() ->
    S = new(3, 1),
    T = new(3, 1),
    epx:pixmap_put_pixel(S, 0, 0, ?RED),
    epx:pixmap_copy_area(S, T, -1, 0, 0, 0, 3, 1),
    ?BLACK = px(T, 0, 0),
    ?RED = px(T, 1, 0).

%% 7. huge pixmaps are refused or allocated fully (not 15 bytes)
huge_pixmap_test() ->
    try epx:pixmap_create(65536, 65536, argb) of
	P ->
	    epx:pixmap_put_pixel(P, 0, 100, ?RED),
	    ?RED = px(P, 0, 100)
    catch
	error:_ -> ok
    end.

%% 8. right edge past 2^31-1 does not wrap
fill_area_edge_test() ->
    P = new(3, 1),
    epx:pixmap_fill_area(P, 1, 0, 2147483647, 1, ?RED),
    ?BLACK = px(P, 0, 0),
    ?RED = px(P, 1, 0),
    ?RED = px(P, 2, 0).

%% 9. thick horizontal/vertical lines stay inside the clip and are centered
thick_line_clip_test() ->
    P = new(4, 2),
    Gc = solid_gc(),
    epx:gc_set(Gc, line_width, 9),
    ok = epx:pixmap_draw_line(P, Gc, 0, 1, 3, 1),
    ok = epx:pixmap_draw_line(P, Gc, 3, 0, 3, 1),
    Q = new(4, 4),
    epx:gc_set(Gc, line_width, 3),
    ok = epx:pixmap_draw_line(Q, Gc, 0, -100, 3, -100),
    [] = painted(Q).

%% 10. a thick diagonal line is centered on itself
thick_line_center_test() ->
    P = new(20, 20),
    Gc = solid_gc(),
    epx:gc_set(Gc, line_width, 5),
    ok = epx:pixmap_draw_line(P, Gc, 2, 4, 15, 9),
    Rs = rows(P),
    ?assert(lists:min(Rs) >= 1),
    ?assert(lists:max(Rs) =< 12),
    P2 = new(10, 10),
    epx:gc_set(Gc, line_width, 3),
    ok = epx:pixmap_draw_line(P2, Gc, 3, 3, 4, 4),
    ?RED = px(P2, 3, 3),
    ?RED = px(P2, 4, 4),
    ?assert(lists:min(rows(P2)) >= 2).

%% 11. rectangle border placement
rectangle_border_test() ->
    P = new(20, 20),
    Gc = solid_gc(),
    epx:gc_set(Gc, border_width, 1),
    ok = epx:pixmap_draw_rectangle(P, Gc, 6, 5, 6, 4),
    %% default (outside): fill at 6..11 x 5..8, border around
    ?RED  = px(P, 6, 5),
    ?RED  = px(P, 11, 8),
    ?BLUE = px(P, 5, 4),
    ?BLUE = px(P, 12, 9),
    ?BLACK = px(P, 13, 10),
    Q = new(5, 5),
    epx:gc_set(Gc, border_width, 2),
    epx:gc_set(Gc, border_style, [solid, inside]),
    ok = epx:pixmap_draw_rectangle(Q, Gc, 2, 2, 1, 1),
    [{2,2}] = painted(Q),
    [solid, inside] = epx:gc_get(Gc, border_style),
    epx:gc_set(Gc, border_style, [solid, outside]),
    [solid, outside] = epx:gc_get(Gc, border_style).

%% 12. ellipse ring closed, each pixel blended once, big radius ends
ellipse_ring_test() ->
    P = new(21, 21),
    Gc = solid_gc(),
    epx:gc_set(Gc, fill_style, none),
    epx:gc_set(Gc, border_width, 1),
    epx:gc_set(Gc, border_style, [blend]),
    epx:gc_set(Gc, border_color, {128,0,0,255}),
    ok = epx:pixmap_draw_ellipse(P, Gc, 0, 0, 20, 20),
    Bs = lists:usort([element(4, px(P,X,Y)) || {X,Y} <- painted(P)]),
    ?assertEqual(1, length(Bs)),
    %% every row and column of the 20x20 box has border pixels, no more
    ?assertEqual(lists:seq(0,19), rows(P)),
    ?assertEqual(lists:seq(0,19), cols(P)),
    Big = new(10, 10),
    epx:gc_set(Gc, border_style, [solid]),
    ok = epx:pixmap_draw_ellipse(Big, Gc, 0, 0, 131072, 131072).

%% 13. rounded rectangle symmetric and inside its rectangle
roundrect_test() ->
    P = new(30, 30),
    Gc = solid_gc(),
    ok = epx:pixmap_draw_roundrect(P, Gc, 5, 5, 16, 12, 4, 4),
    Ps = painted(P),
    ?assertEqual(lists:seq(5,20), cols(P)),
    ?assertEqual(lists:seq(5,16), rows(P)),
    %% symmetric top/bottom and left/right
    ?assertEqual(lists:sort(Ps), lists:sort([{X, 21-Y} || {X,Y} <- Ps])),
    ?assertEqual(lists:sort(Ps), lists:sort([{25-X, Y} || {X,Y} <- Ps])),
    Q = new(30, 30),
    ok = epx:pixmap_draw_roundrect(Q, Gc, 5, 5, 10, 10, 100, 100),
    ?assertEqual(lists:seq(5,14), cols(Q)),
    R = new(10, 10),
    epx:gc_set(Gc, border_width, 1),
    ok = epx:pixmap_draw_roundrect(R, Gc, 0, 0, 16777216, 10, 4194304, 2).

%% 14. polygon fill in fill color, empty polygon, bad points
poly_test() ->
    P = new(18, 14),
    Gc = solid_gc(),
    ok = epx:pixmap_draw_poly(P, Gc, [{3,2},{14,2},{14,10},{3,10}]),
    Cs = lists:usort([px(P,X,Y) || {X,Y} <- painted(P)]),
    ?assertEqual([?RED], Cs),
    ?assertEqual(lists:seq(2,10), rows(P)),
    D = new(18, 14),
    ok = epx:pixmap_draw_poly(D, Gc, [{8,1},{14,6},{8,12},{2,6}]),
    ?assertEqual([?RED], lists:usort([px(D,X,Y) || {X,Y} <- painted(D)])),
    ?BLACK = px(D, 0, 6),
    ?RED = px(D, 8, 6),
    ok = epx:pixmap_draw_poly(P, Gc, []),
    epx:gc_set(Gc, fill_style, none),
    ok = epx:pixmap_draw_poly(P, Gc, []),
    ?assertError(badarg, epx:pixmap_draw_poly(P, Gc, [{1}])),
    ?assertError(badarg, epx:pixmap_draw_poly(P, Gc, [{1,2,3},{4,5}])).

%% 15. style none
style_none_test() ->
    Gc = solid_gc(),
    ok = epx:gc_set(Gc, border_style, none),
    ok = epx:gc_set(Gc, line_style, none),
    P = new(5, 5),
    ok = epx:pixmap_draw_point(P, Gc, 1, 1),
    ok = epx:pixmap_draw_line(P, Gc, 0, 0, 4, 3),
    [] = painted(P),
    epx:gc_set(Gc, line_style, []),
    ok = epx:pixmap_draw_line(P, Gc, 0, 0, 4, 3),
    [] = painted(P).

%% png reader: rows were passed to put_pixels with bytes per row as
%% width, palette, 16 bit and 1,2,4 bit gray formats were not converted
png_formats_test() ->
    Tmp = filename:join(os:getenv("TMPDIR", "/tmp"),
			"epx_png_test_"++os:getpid()++".png"),
    try
	%% 3x2 2-bit gray, 2 bits padding at end of each row
	ok = file:write_file(Tmp, png(3, 2, 2, 0, [], [<<2#00011011>>, <<2#11100100>>])),
	{ok, G} = epx_image:load(Tmp),
	[Pg] = G#epx_image.pixmaps,
	[{255,0,0,0},{255,85,85,85},{255,170,170,170}] =
	    [epx:pixmap_get_pixel(Pg, X, 0) || X <- [0,1,2]],
	{255,255,255,255} = epx:pixmap_get_pixel(Pg, 0, 1),
	%% 4x1 4-bit palette with transparency
	Plte = <<255,0,0, 0,255,0, 0,0,255>>,
	ok = file:write_file(Tmp, png(4, 1, 4, 3, [{"PLTE",Plte},{"tRNS",<<128>>}],
				      [<<16#01, 16#2F>>])),
	{ok, I} = epx_image:load(Tmp),
	[Pi] = I#epx_image.pixmaps,
	rgba = epx:pixmap_info(Pi, pixel_format),
	[{128,255,0,0},{255,0,255,0},{255,0,0,255},{0,0,0,0}] =
	    [epx:pixmap_get_pixel(Pi, X, 0) || X <- [0,1,2,3]],
	%% 2x1 16-bit rgb
	ok = file:write_file(Tmp, png(2, 1, 16, 2, [],
				      [<<1,2,3,4,5,6, 255,255,0,0,128,0>>])),
	{ok, R} = epx_image:load(Tmp),
	[Pr] = R#epx_image.pixmaps,
	[{255,1,3,5},{255,255,0,128}] =
	    [epx:pixmap_get_pixel(Pr, X, 0) || X <- [0,1]]
    after
	file:delete(Tmp)
    end.

png(W, H, Depth, ColorType, Chunks, Rows) ->
    Chunk = fun(T, D) ->
		    TD = <<(list_to_binary(T))/binary, D/binary>>,
		    <<(byte_size(D)):32, TD/binary, (erlang:crc32(TD)):32>>
	    end,
    Data = zlib:compress([[0,Row] || Row <- Rows]),
    iolist_to_binary(
      [<<137,$P,$N,$G,$\r,$\n,26,$\n>>,
       Chunk("IHDR", <<W:32,H:32,Depth,ColorType,0,0,0>>),
       [Chunk(T, D) || {T,D} <- Chunks],
       Chunk("IDAT", Data),
       Chunk("IEND", <<>>)]).

%% epxy: a child of a window other than "screen" was stored under its
%% short name so set/get/delete with "win.id" failed with enoent
epxy_names_test_() ->
    {setup,
     fun() -> {ok,_} = epxy:start([]) end,
     fun(_) -> epxy:stop() end,
     fun() ->
	     ok = epxy:new("w", [{type,window},{width,100},{height,50}]),
	     ok = epxy:new("v", [{type,window},{width,100},{height,50}]),
	     ok = epxy:new("w.btn", [{type,button},{x,1}]),
	     ok = epxy:new("v.btn", [{type,button},{x,2}]),
	     ok = epxy:new("btn", [{type,button},{x,3}]),
	     {error,ealready} = epxy:new("w.btn", [{type,button}]),
	     {error,ealready} = epxy:new("screen.btn", [{type,button}]),
	     [{x,1}] = epxy:get("w.btn", [x]),
	     [{x,2}] = epxy:get("v.btn", [x]),
	     [{x,3}] = epxy:get("btn", [x]),
	     [{x,3}] = epxy:get("screen.btn", [x]),
	     ok = epxy:set("w.btn", [{x,4}]),
	     [{x,4}] = epxy:get("w.btn", [x]),
	     [{x,2}] = epxy:get("v.btn", [x]),
	     ok = epxy:delete("w"),
	     [] = epxy:get("w.btn", [x]),
	     [{x,2}] = epxy:get("v.btn", [x])
     end}.

%%%===================================================================
%%% Second report (2026-11), numbered as filed
%%%===================================================================

%% numbered rgb pixmap, pixel value = Y*W+X in the red channel
numbered(W, H) ->
    P = epx:pixmap_create(W, H, rgb),
    [epx:pixmap_put_pixel(P, X, Y, {255,Y*W+X,0,0}) ||
	Y <- lists:seq(0,H-1), X <- lists:seq(0,W-1)],
    P.

nums(P) ->
    W = epx:pixmap_info(P, width), H = epx:pixmap_info(P, height),
    [element(2, px(P,X,Y)) || Y <- lists:seq(0,H-1), X <- lists:seq(0,W-1)].

%% 36. flip of a sub-pixmap flips the sub only
d36_sub_flip_test() ->
    P = numbered(4, 3),
    ok = epx:pixmap_flip(epx:pixmap_sub_pixmap(P, 1, 0, 2, 3)),
    [0,9,10,3,4,5,6,7,8,1,2,11] = nums(P),
    [begin
	 Q = epx:pixmap_create(2000, 2000, argb),
	 epx:pixmap_flip(epx:pixmap_sub_pixmap(Q, 1990, 1000, 10, 1000))
     end || _ <- lists:seq(1, 20)].

%% 37. copy_to into and from a sub-pixmap copies the sub's area only
d37_sub_copy_to_test() ->
    P = numbered(4, 4),
    Q = epx:pixmap_create(2, 2, rgb),
    epx:pixmap_fill(Q, {255,99,0,0}),
    ok = epx:pixmap_copy_to(Q, epx:pixmap_sub_pixmap(P, 1, 1, 2, 2)),
    [0,1,2,3, 4,99,99,7, 8,99,99,11, 12,13,14,15] = nums(P),
    R = epx:pixmap_create(2, 2, rgb),
    ok = epx:pixmap_copy_to(epx:pixmap_sub_pixmap(numbered(4,4), 1, 2, 2, 2), R),
    [9,10,13,14] = nums(R).

%% 26. a sub-pixmap keeps its parent alive
d26_sub_parent_test() ->
    Subs = [epx:pixmap_sub_pixmap(epx:pixmap_create(16,16,argb), 1, 1, 4, 4) ||
	       _ <- lists:seq(1, 50)],
    erlang:garbage_collect(),
    [16 = epx:pixmap_info(epx:pixmap_info(S, parent), width) || S <- Subs].

%% 44. a draw the backend takes before the pixmap's attach, or after
%% its detach, draws nothing (x11 was given a NULL image). The attach
%% takes a second process to race, the detach does not.
d44_draw_unattached_test() ->
    {ok, _} = application:ensure_all_started(epx),
    Be = epx_backend:default(),
    Win = epx:window_create(0, 0, 16, 16),
    ok = epx:window_attach(Win, Be),
    P = new(16, 16),
    ok = epx:pixmap_attach(P, Be),
    ok = epx:pixmap_detach(P),
    %% badarg if the backend took the detach first
    try epx:pixmap_draw(P, Win, 0, 0, 0, 0, 16, 16)
    catch error:badarg -> ok
    end,
    ok = epx:window_sync(Win),
    receive {epx_event, Win, synced} -> ok after 5000 -> exit(no_sync) end,
    ok = epx:window_detach(Win).

%% 7. a row longer than an int can address is refused
d7_row_stride_test() ->
    ?assertError(badarg, epx:pixmap_create(600000000, 2, argb)).

%% 8. a width that rounds to 2^32 covers the pixmap
d8_huge_width_test() ->
    P = new(4, 2),
    ok = epx:pixmap_fill_area(P, 1, 0, 4294967295, 1, ?RED),
    [{1,0},{2,0},{3,0}] = painted(P).

%% 12 + 23. an ellipse covers its box exactly, the ring is symmetric
%% and as wide as the filled ellipse on every row
d12_ellipse_ring_test() ->
    Fill = new(24, 24), Ring = new(24, 24),
    G1 = solid_gc(), epx:gc_set(G1, border_width, 0),
    ok = epx:pixmap_draw_ellipse(Fill, G1, 2, 2, 20, 20),
    G2 = solid_gc(), epx:gc_set(G2, border_width, 2),
    epx:gc_set(G2, fill_style, none),
    ok = epx:pixmap_draw_ellipse(Ring, G2, 2, 2, 20, 20),
    [2,21] = [lists:min(cols(Fill)), lists:max(cols(Fill))],
    ?assertEqual(lists:seq(2,21), rows(Ring)),
    Span = fun(P, Y) -> Xs = [X || {X,Y1} <- painted(P), Y1 =:= Y],
			{lists:min(Xs), lists:max(Xs)} end,
    [?assertEqual(Span(Fill, Y), Span(Ring, Y)) || Y <- lists:seq(2,21)],
    %% left/right and top/bottom mirror images
    Ps = painted(Ring),
    ?assertEqual(lists:sort(Ps), lists:sort([{23-X,Y} || {X,Y} <- Ps])),
    ?assertEqual(lists:sort(Ps), lists:sort([{X,23-Y} || {X,Y} <- Ps])).

%% 31. a rounded rectangle with radius 0 has the border of a rectangle
d31_roundrect_border_test() ->
    [begin
	 G = solid_gc(),
	 epx:gc_set(G, border_width, Bw),
	 epx:gc_set(G, border_style, [solid, inside]),
	 R = new(16, 13), Q = new(16, 13),
	 ok = epx:pixmap_draw_rectangle(R, G, 2, 2, W, H),
	 ok = epx:pixmap_draw_roundrect(Q, G, 2, 2, W, H, 0, 0),
	 ?assertEqual(epx:pixmap_get_pixels(R, 0, 0, 16, 13),
		      epx:pixmap_get_pixels(Q, 0, 0, 16, 13))
     end || {W,H,Bw} <- [{12,9,1},{12,9,2},{12,9,3},{12,8,3}]].

%% 25. a diagonal line has both ends, nfirst and nlast take them away
d25_line_ends_test() ->
    Line = fun(Style) -> P = new(8, 8), G = solid_gc(),
			 epx:gc_set(G, line_style, Style),
			 ok = epx:pixmap_draw_line(P, G, 0, 0, 5, 3),
			 lists:sort(painted(P)) end,
    [{0,0},{1,1},{2,1},{3,2},{4,2},{5,3}] = Line([solid]),
    [{1,1},{2,1},{3,2},{4,2},{5,3}] = Line([solid,nfirst]),
    [{0,0},{1,1},{2,1},{3,2},{4,2}] = Line([solid,nlast]),
    [{0,0},{1,0},{2,0}] = (fun() -> P = new(4,4), G = solid_gc(),
				    epx:gc_set(G, line_style, [solid,nlast]),
				    epx:pixmap_draw_line(P, G, 0, 0, 3, 0),
				    lists:sort(painted(P)) end)().

%% 35 + 32. a polygon outline has every vertex, each drawn once
d35_poly_outline_test() ->
    P = new(8, 8), G = solid_gc(),
    epx:gc_set(G, fill_style, none),
    ok = epx:pixmap_draw_poly(P, G, [{0,0},{6,0},{6,6},{3,3},{0,6}]),
    Ps = painted(P),
    [?assert(lists:member(V, Ps)) || V <- [{0,0},{6,0},{6,6},{3,3},{0,6}]],
    Q = new(10, 10), G2 = solid_gc(),
    epx:gc_set(G2, fill_style, none),
    epx:gc_set(G2, line_style, [blend]),
    epx:gc_set(G2, foreground_color, {128,255,0,0}),
    ok = epx:pixmap_draw_poly(Q, G2, [{1,1},{8,1},{8,8},{1,8}]),
    ?assertEqual(px(Q, 4, 1), px(Q, 8, 1)),
    ?assertEqual(px(Q, 4, 1), px(Q, 1, 1)).

%% 29. a translated pixmap moves a polygon once
d29_poly_translate_test() ->
    P = new(10, 10), G = solid_gc(),
    epx:pixmap_ltm_translate(P, 2, 1),
    ok = epx:pixmap_draw_poly(P, G, [{0,0},{2,0},{2,2},{0,2}]),
    epx:pixmap_ltm_reset(P),
    Ps = painted(P),
    {{2,1},{4,3}} = {lists:min(Ps), lists:max(Ps)}.

%% 30. a filled polygon scans only the rows in the clip
d30_poly_clip_rows_test() ->
    P = new(16, 16), G = solid_gc(),
    {T, ok} = timer:tc(fun() ->
			       epx:pixmap_draw_poly(P, G, [{0,0},{10,0},{10,100000000},
							   {0,100000000}])
		       end),
    ?assert(T < 100000),
    ?RED = px(P, 5, 15).

%% 33. an unknown color name is refused
d33_color_name_test() ->
    G = epx:gc_create(),
    ?assertError(badarg, epx:gc_set(G, fill_color, nosuchcolor)),
    ok = epx:gc_set(G, fill_color, red),
    {255,255,0,0} = epx:gc_get(G, fill_color),
    P = new(2, 2),
    ?assertError(badarg, epx:pixmap_fill(P, nosuchcolor)).

%% 46. an interpolated pixel weighs the pixel right of it by the
%% fraction across and the one below by the fraction down
interp_2x2() ->
    P = epx:pixmap_create(2, 2, argb),
    [epx:pixmap_put_pixel(P, X, Y, {255,R,0,0}) ||
	{X,Y,R} <- [{0,0,10},{1,0,20},{0,1,30},{1,1,40}]],
    P.

d46_interp_axes_test() ->
    P = interp_2x2(),
    {255,28,0,0} = epx:pixmap_interp_pixel(P, 0.5, 1.4),
    {255,19,0,0} = epx:pixmap_interp_pixel(P, 1.4, 0.5).

%% a sample past an edge takes the pixels on that edge only
d46_interp_edge_test() ->
    P = interp_2x2(),
    {255,15,0,0} = epx:pixmap_interp_pixel(P, 1.0, 0.1),
    {255,35,0,0} = epx:pixmap_interp_pixel(P, 1.0, 1.9),
    {255,30,0,0} = epx:pixmap_interp_pixel(P, 0.5, 1.9),
    {255,20,0,0} = epx:pixmap_interp_pixel(P, 0.1, 1.0),
    {255,30,0,0} = epx:pixmap_interp_pixel(P, 1.9, 1.0).

%% 34. a polygon that is not a list is badarg
d34_poly_badarg_test() ->
    P = new(4, 4),
    ?assertError(badarg, epx:pixmap_draw_poly(P, solid_gc(), notalist)),
    ?assertError(badarg, epx:pixmap_draw_poly(P, solid_gc(), notalist, 0, 0)).

%% 41. a scale to many rows or columns keeps the last of them in the
%% source: it is the source's last, and none is transparent
d41_scale_rows_test() ->
    S = epx:pixmap_create(4, 4, argb),
    [epx:pixmap_fill_area(S, 0, Y, 4, 1, {255,10,20,30+Y}) ||
	Y <- lists:seq(0,3)],
    [begin
	 D = epx:pixmap_create(1, H, argb),
	 ok = epx:pixmap_scale(S, D, 1, H),
	 {255,10,20,33} = px(D, 0, H-1),
	 [] = [P || <<P:32>> <= epx:pixmap_get_pixels(D, 0, 0, 1, H), P =:= 0]
     end || H <- [70000, 131072, 131073, 140000]].

d41_scale_cols_test() ->
    S = epx:pixmap_create(4, 4, argb),
    [epx:pixmap_fill_area(S, X, 0, 1, 4, {255,10,20,30+X}) ||
	X <- lists:seq(0,3)],
    [begin
	 D = epx:pixmap_create(W, 1, argb),
	 ok = epx:pixmap_scale(S, D, W, 1),
	 {255,10,20,33} = px(D, W-1, 0),
	 [] = [P || <<P:32>> <= epx:pixmap_get_pixels(D, 0, 0, W, 1), P =:= 0]
     end || W <- [70000, 131072, 131073, 140000]].

%% 27 + 28. a scroll between two pixmaps does both steps, 0,0 copies
d27_scroll_two_pixmaps_test() ->
    Dst = epx:pixmap_create(4, 4, rgb),
    ok = epx:pixmap_scroll(numbered(4,4), Dst, 1, 1, false, {255,77,0,0}),
    [77,4,5,6, 77,8,9,10, 77,12,13,14, 77,77,77,77] = nums(Dst),
    Dst2 = epx:pixmap_create(4, 4, rgb),
    ok = epx:pixmap_scroll(numbered(4,4), Dst2, 0, 0, false, {255,77,0,0}),
    ?assertEqual(lists:seq(0,15), nums(Dst2)).

%% 47. a scale that halves an odd height or width reads the source
%% only, so a source of one color scales to that color
d47_shrink_odd_test() ->
    [begin
	 S = epx:pixmap_create(W, H, argb),
	 epx:pixmap_fill_area(S, 0, 0, W, H, {255,0,255,0}),
	 D = epx:pixmap_create(4, 4, argb),
	 ok = epx:pixmap_scale(S, D, 4, 4),
	 ?assertEqual([{255,0,255,0}],
		      lists:usort([px(D,X,Y) || Y <- lists:seq(0,3),
						X <- lists:seq(0,3)]))
     end || {W,H} <- [{12,9},{9,12}]].

%% 47. a scale that halves twice takes an odd last column or row into
%% the second halving: 9 to 2 halves 9 to 5 and 5 to 3, the third of
%% which is the source's last column, and the target's last column
%% samples the second level at 1.625, 7/8 of its column 1 and 1/8 of
%% its column 2. So a source black but for a blue last column scales
%% to blue 255/8, rounded to 32, in the last column, and likewise rows
d47_shrink_odd_levels_test() ->
    Last = {255,0,0,32},
    [begin
	 S = new(9, 9),
	 epx:pixmap_fill_area(S, X, Y, W, H, ?BLUE),
	 D = epx:pixmap_create(2, 2, argb),
	 ok = epx:pixmap_scale(S, D, 2, 2),
	 ?assertEqual(Expect, [px(D,Dx,Dy) || Dy <- [0,1], Dx <- [0,1]])
     end || {{X,Y,W,H},Expect} <- [{{8,0,1,9}, [?BLACK,Last,?BLACK,Last]},
				    {{0,8,9,1}, [?BLACK,?BLACK,Last,Last]}]].

%% 38. a wrapped scroll in place needs no buffer (rotation by reversal)
d38_rotate_in_place_test() ->
    P = numbered(4, 3),
    ok = epx:pixmap_scroll(P, P, 0, 1, true, {255,0,0,0}),
    [4,5,6,7, 8,9,10,11, 0,1,2,3] = nums(P),
    ok = epx:pixmap_scroll(P, P, 0, -1, true, {255,0,0,0}),
    ?assertEqual(lists:seq(0,11), nums(P)),
    S = epx:pixmap_sub_pixmap(P, 1, 0, 2, 3),
    ok = epx:pixmap_scroll(S, S, 0, 1, true, {255,0,0,0}),
    [0,5,6,3, 4,9,10,7, 8,1,2,11] = nums(P).

%% 39. a scroll by both amounts stays in the common area of the two
filled(W, H) ->
    P = epx:pixmap_create(W, H, rgb),
    epx:pixmap_fill(P, {255,99,0,0}),
    P.

d39_scroll_fill_test() ->
    T = filled(4, 4),
    ok = epx:pixmap_scroll(numbered(2,2), T, 1, 1, false, {255,77,0,0}),
    [77,2,99,99, 77,77,99,99, 99,99,99,99, 99,99,99,99] = nums(T).

d39_scroll_rotate_test() ->
    T = filled(4, 4),
    ok = epx:pixmap_scroll(numbered(2,2), T, 1, 1, true, {255,77,0,0}),
    [3,2,99,99, 1,0,99,99, 99,99,99,99, 99,99,99,99] = nums(T).

%% a target wider only, and one taller but narrower
d39_scroll_one_axis_test() ->
    T = filled(4, 3),
    ok = epx:pixmap_scroll(numbered(2,3), T, -1, -1, false, {255,77,0,0}),
    [77,77,99,99, 1,77,99,99, 3,77,99,99] = nums(T),
    U = filled(2, 4),
    ok = epx:pixmap_scroll(numbered(3,2), U, 1, -1, false, {255,77,0,0}),
    [77,77, 77,0, 99,99, 99,99] = nums(U).

%% 19. a window larger than a window system takes is refused
d19_window_size_test() ->
    ?assertError(badarg, epx:window_create(0, 0, 40000, 100)),
    ?assertError(badarg, epx:window_create(0, 0, 100, 70000)),
    ?assertError(badarg, epx:window_create(40000, 0, 100, 100)).

%% 45. a filled triangle or polygon covers the edges it draws with no fill

triangle(Style, {X0,Y0,X1,Y1,X2,Y2}) ->
    P = new(16, 16), G = solid_gc(),
    epx:gc_set(G, fill_style, Style),
    ok = epx:pixmap_draw_triangle(P, G, X0, Y0, X1, Y1, X2, Y2),
    lists:sort(painted(P)).

poly(Style, Points) ->
    P = new(16, 16), G = solid_gc(),
    epx:gc_set(G, fill_style, Style),
    ok = epx:pixmap_draw_poly(P, G, Points),
    lists:sort(painted(P)).

%% every pixel from the leftmost to the rightmost of Ps on each row
row_spans(Ps) ->
    lists:sort([{X,Y} || Y <- lists:usort([Yp || {_,Yp} <- Ps]),
			 Xs <- [[Xp || {Xp,Yp} <- Ps, Yp =:= Y]],
			 X <- lists:seq(lists:min(Xs), lists:max(Xs))]).

%% a filled triangle is on each row every pixel from the leftmost to
%% the rightmost of the pixels its edges draw, its corners among them
d45_triangle_fill_test() ->
    T = {10,13,13,14,14,8},
    Fill = triangle(solid, T),
    ?assert(lists:member({13,14}, Fill)),
    ?assertEqual(row_spans(triangle(none, T)), Fill).

%% a triangle with its corners on one row is the line between them
d45_triangle_row_test() ->
    [{2,5},{3,5},{4,5},{5,5},{6,5},{7,5},{8,5},{9,5}] =
	triangle(solid, {2,5,9,5,5,5}).

%% a triangle with its corners at one pixel is that pixel
d45_triangle_pixel_test() ->
    [{4,4}] = triangle(solid, {4,4,4,4,4,4}).

%% a filled polygon covers its outline
d45_poly_fill_test() ->
    [?assertEqual([], poly(none, Ps) -- poly(solid, Ps)) ||
	Ps <- [[{2,1},{14,9},{9,7},{7,11}],
	       [{14,15},{10,7},{14,7},{15,13}],
	       [{12,3},{3,7},{2,13},{10,5}]]].

%% a blended fill writes each pixel once, its edges among them
d45_blend_once_test() ->
    G = solid_gc(),
    epx:gc_set(G, fill_style, blend),
    epx:gc_set(G, fill_color, {128,255,0,0}),
    R = new(1, 1),
    ok = epx:pixmap_draw_rectangle(R, G, 0, 0, 1, 1),
    Once = px(R, 0, 0),
    P = new(16, 16),
    ok = epx:pixmap_draw_triangle(P, G, 10, 13, 13, 14, 14, 8),
    ?assertEqual([], triangle(none, {10,13,13,14,14,8}) -- painted(P)),
    [Once] = lists:usort([px(P,X,Y) || {X,Y} <- painted(P)]),
    Ps = [{2,1},{14,9},{9,7},{7,11}],
    Q = new(16, 16),
    ok = epx:pixmap_draw_poly(Q, G, Ps),
    ?assertEqual([], poly(none, Ps) -- painted(Q)),
    [Once] = lists:usort([px(Q,X,Y) || {X,Y} <- painted(Q)]).
