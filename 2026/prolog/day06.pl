:- use_module(library(dcg/basics), [integer//1, eos//0, eol//0]).
:- use_module(library(pio),        [phrase_from_file/2]).
:- use_module(library(clpfd),      [all_distinct/1]).

graph --> eos, !.
graph --> integer(Node), "-", node_list(Node), graph.
node_list(Node) --> integer(ConnectingNode), eol, { make_edge(Node, ConnectingNode) }.
node_list(Node) --> integer(ConnectingNode), ",", { make_edge(Node, ConnectingNode) }, node_list(Node). 

make_edge(FirstNode, SecondNode) :-
  assertz(edge(FirstNode, SecondNode)),
  assertz(edge(SecondNode, FirstNode)).

inner_node(Node) :-
  all_distinct([First, Second, Third, Fourth]),
  edge(Node, First), edge(Node, Second),
  edge(Node, Third), edge(Node, Fourth).
outer_node(Node) :-
  edge(Node, _), \+ inner_node(Node).

outer_nodes(Nodes) :-
  setof(Node, outer_node(Node), Nodes).
all_nodes(Nodes) :-
  setof(Node, Connecting^edge(Node, Connecting), Nodes).

move_inward(Nodes, NewNodes) :-
  maplist(
    [Node, Connections]>>findall(Connection, edge(Node, Connection), Connections),
    Nodes,
    AllConnections),
  flatten(AllConnections, AllNodes),
  sort(AllNodes, NewNodes).

recurse_inward(TargetNumber, Nodes, Nodes) :- length(Nodes, TargetNumber), !.
recurse_inward(TargetNumber, Nodes, FinalNodes) :-
  move_inward(Nodes, NewNodes),
  recurse_inward(TargetNumber, NewNodes, FinalNodes).
recurse_inward(CentreNode) :-
  all_nodes(Nodes),
  outer_nodes(OuterNodes),
  length(Nodes, NodeCount),
  TargetNumber is NodeCount - 1,
  recurse_inward(TargetNumber, OuterNodes, FinalNodes),
  subtract(Nodes, FinalNodes, [CentreNode]).

:- phrase_from_file(graph, '2026/input/day06.txt').

