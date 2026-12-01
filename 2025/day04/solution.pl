use_module(library(clpfd)).

read_lines(Filename, Mat) :-
    open(Filename, read, Stream),
    read_string(Stream, _Len, Content),
    close(Stream),
    split_string(Content, "\n", "\n", Lines),
    maplist(string_chars, Lines, Mat).

slice_list(_, From, From, []) :- !.
slice_list(List, From, To, [H|Tail]) :-
    From < To,
    length(List, Len),
    From_ is max(From, 0),
    To_ is min(To, Len),
    nth0(From_, List, H),
    NFrom is From_ + 1,
    slice_list(List, NFrom, To_, Tail).

neighborhood(Rows, R, C, Neigh) :-
    RTop is R - 1,
    RBot is R + 2,
    slice_list(Rows, RTop, RBot, NeighRows),
    transpose(NeighRows, Cols),
    CLeft is C - 1,
    CRight is C + 2,
    slice_list(Cols, CLeft, CRight, NeighCols),
    flatten(NeighCols, Neigh).

list_count([], _, 0).
list_count([X|XS], Y, Count) :-
    list_count(XS, Y, Count_),
    (X = Y ->
        Count is Count_ + 1;
        Count is Count_).
    
mat_get(Rows, R, C, Val) :-
    length(Rows, NRows),
    between(0, NRows, R),

    nth0(R, Rows, Row),
    length(Row, NCols),
    between(0, NCols, C),

    nth0(C, Row, Val).

is_movable(Rows, R, C) :-
    mat_get(Rows, R, C, '@'),
    neighborhood(Rows, R, C, Neigh),
    list_count(Neigh, '@', Count),
    Count =< 4.

part1(Filename, Solution) :-
    read_lines(Filename, Mat),
    findall(pos(R, C), is_movable(Mat, R, C), Positions),
    length(Positions, Solution).

test1(Solution) :- part1("day04/test_input.txt", Solution).
solution1(Solution) :- part1("day04/input.txt", Solution).
% test2(Solution) :- part2("day01/test_input.txt", Solution).
% solution2(Solution) :- part2("day01/input.txt", Solution).
