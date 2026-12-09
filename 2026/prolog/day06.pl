:- use_module(library(dcg/basics), [integer//1, eos//0, eol//0]).
:- use_module(library(pio),        [phrase_from_file/2]).

graph --> eos, !.
graph --> integer(Node), "-", node_list(Node), graph.
node_list(Node) --> integer(ConnectingNode), eol, { make_edge(Node, ConnectingNode) }.
node_list(Node) --> integer(ConnectingNode), ",", { make_edge(Node, ConnectingNode) }, node_list(Node). 

% Edges are added by the DCG
make_edge(FirstNode, SecondNode) :-
  assertz(edge(FirstNode, SecondNode)),
  assertz(edge(SecondNode, FirstNode)).

% Make all nodes that contain links to their connections
add_node(Node) :-
  findall(Other, edge(Node, Other), List),
  length(List, Count),
  assertz(node(Node, Count, List)).

add_nodes :-
  setof(Node, Connecting^edge(Node, Connecting), Nodes),
  maplist(add_node, Nodes).

% Create the grid
first_line(Node, _) :- node(Node, 2, _), !.
first_line(Node, Y) :-
  node(Node, 3, Connections),
  member(Next, Connections),
  node(Next, Count, _), Count < 4, \+ (pos(Next, _)),
  assertz(pos(Next, (0, Y))),
  YNext is Y + 1, first_line(Next, YNext).
first_line :-
  node(Corner, 2, [First|_]),
  assertz(pos(Corner, (0, 0))),
  assertz(pos(First, (0, 1))),
  first_line(First, 2).

add_line(X, Y) :-
  XPrev is X - 1,
  pos(Node, (XPrev, Y)),
  node(Next, _, Connections), member(Node, Connections), \+ (pos(Next, _)),
  assertz(pos(Next, (X, Y))),
  YNext is Y + 1,
  add_line(X, YNext).
add_line(X, _) :-
  node(ANode, _, _),
  \+ (pos(ANode, _)),
  XNext is X + 1,
  add_line(XNext, 0).
add_line(_, _).

make_grid :-
  add_nodes,
  first_line,
  add_line(1, 0).

value(true).
value(false).
orientation((Swap, XFlip, YFlip)) :-
  value(Swap), value(XFlip), value(YFlip).

swap(true, (X, Y), (Y, X)).
swap(false, (X, Y), (X, Y)).
flip(true, X, XNew) :- XNew is -X.
flip(false, X, X).

t((Swap, XFlip, YFlip), (X, Y), (NewX, NewY)) :-
  swap(Swap, (X, Y), (X1, Y1)),
  flip(XFlip, X1, NewX), flip(YFlip, Y1, NewY).

tpos(Orient, Node, Post) :- pos(Node, Pre), t(Orient, Pre, Post).

find_target(Target, (PosX, PosY)) :-
  orientation(Orient),
  tpos(Orient, 1, (AX, AY)),
  tpos(Orient, 2, (BX, BY)),
  18 is AX - BX, % 47 - 29
  29 is BY - AY, % 59 - 30
  OffsetX is 47 - AX,
  OffsetY is 30 - AY,
  tpos(Orient, Target, (TX, TY)),
  PosX is TX + OffsetX,
  PosY is TY + OffsetY.

:- phrase_from_file(graph, '2026/input/day06.txt'),
   make_grid,
   pos(CentreNode, (20, 20)), !,
   writeln(CentreNode),
   find_target(2026, Position),
   writeln(Position),
   halt.

