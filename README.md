A search based graph coloring program. Has an implementation of using
both options and exceptions to indicate when a valid coloring is
found. Uses 3 colors, so not every graph will have a valid coloring.

In these solutions the search space looks for valid colors of graphs,
where each graph can not have 2 adjacent nodes the same color.

The search space checks whether the coloring is valid for each color
of a node, and returns a valid coloring or raises an exception when a
valid coloring is found.D
