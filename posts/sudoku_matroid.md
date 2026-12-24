---
title: Sudoku Matroids
author: Yu Cong
tags: matroid
lang: en
date: 2025-12-16
showtoc: true
---

*I wrote the original draft. **ChatGPT Astra** completed the proofs and finished the post.*

In a 3×3 sudoku there are 9×9 cells and 3×9 constraints (9 rows, 9 columns and 9 blocks).
Given a filled sudoku, how many constraints are necessary to verify that the solution is correct?

Refs:

- <https://matroidunion.org/?p=1070>
- <https://mathoverflow.net/questions/129143>

We need some sudoku notations.

```
       [3x3 sudoku]
      +---+---+---+
  +---+-B | B | B |  ← band 1 (each 3 rows)
  ↓   +---+---+---+
Block | B | B | B |  ← band 2
  ↑   +---+---+---+
  +---+-B | B | B |  ← band 3
      +---+---+---+
        ↑   ↑   ↑
          stacks (each 3 columns)
```

Note that an $n\times n$ sudoku contains $n$ bands, $n$ stacks and $n^2$ blocks. So there are $n^4$ cells and each cell can be filled with some number in $[n^2]$.

We assume $n\ge 2$. Solving $n\times n$ sudoku is NP-hard.^[see [wikipedia](https://en.wikipedia.org/wiki/Mathematics_of_Sudoku#cite_note-8)]

# matroid on constraint set

We will see that there is a matroid with constraints as its groundset.[^1]

Let $S$ be the set of constraints. Take a subset $T\subseteq S$ of constraints.
We say that $T$ **spans** a constraint $s\in S$ if every filled sudoku grid (with fixed dimension) satisfying $T$ also satisfies $s$. Then $\span_\#(T)$ is the set of all constraints spanned by $T$.[^4]

::: {.Theorem #spanmatroid}
Let $S$ be a finite set. A function $\span:2^S\to 2^S$ is the span function of a matroid iff

(@extensive) $T\subseteq \span(T)$ for all $T\subseteq S$;
(@monotone) if $T,U\subseteq S$ and $U\subseteq \span(T)$, then $\span(U)\subseteq \span(T)$;
(@span) if $T\subset S, t\in S\setminus \span(T)$, and $s\in \span(T+t)\setminus \span(T)$, then $t\in \span(T+s)$.
:::

It follows immediately from the definition of our span function that (@extensive) and (@monotone) are satisfied.
We need to prove (@span). Here $T+t$ means $T\cup\{t\}$.

Let's forget about matroids for now and try to understand why some constraints are not necessary.
A vague idea is that the sudoku grid structure comes with some information about the occurrence of the correctly filled numbers in some cells.

The definition of "satisfy" does not reveal much information about the sudoku structure. To solve this issue, consider a mapping $\phi_G:S\to \Z^{n^2}$ for every filled sudoku grid $G$. For a constraint $x\in S$, we define $\phi_G(x)$ to be an $n^2$ dimensional vector, which indicates the number of occurrences of each number in $[n^2]$. Then $x$ is satisfied by sudoku grid $G$ iff $\phi_G(x)=\mathbf 1$.

We want $\phi_G$ to work on linear combinations of $S$, so we extend it linearly to $\phi_G:V\to \mathbb Q^{n^2}$ where $V$ is the vector space over $\mathbb Q$ with basis $S$.[^3]
Consider vectors $\sum_{j\in [n]} r_{ij}$ (sum of rows in a band $i$) and $\sum_{j\in [n]} b_{ij}$ (sum of blocks in the same band). They cover exactly the same set of cells. So for any grid $G$, $\phi_G(\sum_{j\in [n]} r_{ij} - \sum_{j\in [n]} b_{ij})=0$. The same happens for columns and blocks in the same stack. We denote by $V_0$ the subspace of $V$ in which $\phi_G$ is $0$ for all grids $G$.

::: {.Lemma #lemspan}
Let $T\subset S$ be a set of constraints and let $s\notin T$ be a constraint.
Then $T$ spans $s$ in the sudoku if and only if $s\in \span(T\cup V_0)$ in the vector space $V$.[^2]
:::

Note that $T$ spans $s$ means that for any sudoku grid $G$ such that $\phi_G(t)=\mathbf 1$ for all $t\in T$, we have $\phi_G(s)=\mathbf 1$.

**[the if part]** Since $s\in \span(T\cup V_0)$, we can write $s$ as $\sum_i \alpha_i t_i+y$ where $t_i\in T$ and $y\in V_0$.
It follows from the linearity of $\phi$ that $\phi_G(s)=\sum_i \alpha_i \mathbf{1}+0$ holds for every grid satisfying $T$. Then we pick a correctly filled grid $G^*$.
One can see that $\mathbf{1}=\phi_{G^*}(s)= (\sum_i \alpha_i) \mathbf{1}$ which implies $\sum_i \alpha_i=1$.
Then we have $\phi_G(s)=\mathbf 1$ for every grid satisfying $T$.

**[the only if part]** Suppose that $s\notin \span(T\cup V_0)$. We need to find a grid $G$ satisfying $T$ but not $s$.[^5]

Let's draw a multigraph $D$ with $n$ vertices for bands, $n$ vertices for stacks and one more vertex $o$.
Each constraint is an edge in $D$.

- A row joins $o$ to its band.
- A block joins its band to its stack.
- A column joins its stack to $o$.

Orient each edge from the first vertex to the second. Note that at each vertex, the sum of incoming edges minus the sum of outgoing edges is in $V_0$. For a band this is exactly the vector $\sum_j r_{ij}-\sum_j b_{ij}$ we considered before.

Now delete the edges in $T$. If $s$ is a bridge in $D-T$, we sum the above vectors over the vertices in one component of $D-T-s$ incident with $s$. All the edges inside this component cancel out. We are left with $\pm s$ and some edges in $T$, which implies $s\in\span(T\cup V_0)$, a contradiction.

So there is a simple cycle in $D-T$ containing $s$ (ignoring the orientations). We are going to find a grid in which exactly the constraints on this cycle are not satisfied.

If the cycle consists of two rows in the same band, take a correctly filled sudoku and exchange the two numbers in these rows in any one column. They are in the same block, so only the two rows are affected. The same works for two columns.

Otherwise, delete $o$ from the cycle if it is there. What remains is a path or a cycle of blocks. Mark the blocks alternately with two numbers $x,y$. This is possible since a cycle of blocks has even length.
Pick a row in each band and a column in each stack on the path or cycle. At the ends of a path we pick the rows or columns given by the edges incident with $o$ on the original cycle.

Suppose we have a correctly filled sudoku such that in each marked block the intersection of the picked row and column contains the marked number. Now change $x$ to $y$ and $y$ to $x$ at these intersections.
Each marked block is wrong. At an internal vertex of the path we have just exchanged $x$ and $y$ in the same row or column. Only the two ends have one number changed. For a cycle of blocks all rows and columns are still correct.

It remains to find such a correctly filled sudoku. Let's index everything from $0$ and use $\Z_n^2$ as our set of numbers. In block $ij$, fill the cell in local row $r$ and local column $c$ with
\[
  (r+\pi_i(j), c+\sigma_j(i))
\]
where $\pi_i$ and $\sigma_j$ are permutations of $\Z_n$. One can see that each block contains all the numbers. In a row, the first coordinate runs through $\Z_n$ as we go through the stacks and the second coordinate runs through $\Z_n$ inside each block. Similarly for columns.

Take $x=(0,0)$ and $y=(1,1)$. For the picked row $r$ in band $i$, we only need to specify $\pi_i(j)=-r$ for a block marked $x$ and $\pi_i(j)=1-r$ for a block marked $y$. There is at most one of each and the two values are distinct. So we can complete $\pi_i$ arbitrarily. The same works for $\sigma_j$ independently. Changing the marked numbers as above gives the desired $G$.

Now we show (@span) in [@spanmatroid] for sudoku span.

::: {.Proof title="of (3)"}
It follows by [@lemspan] that $\span(T\cup V_0)\cap S = \span_\#(T)$ for $T\subset S$.
Note that $f(T)=\span(T\cup V_0)$ satisfies condition (@span).
It is easy to see that if $f(T)$ satisfies (@span) then $f(T)\cap S$ also satisfies (@span).
Then it follows that $\span_\#(T)$ is a span function of a matroid.
:::

So how many constraints do we need to check?

One can see from the proof of [@lemspan] that $T$ spans $S$ iff $D-T$ is a forest. So for a minimal such $T$, $D-T$ is a spanning tree of $D$. There are $2n+1$ vertices in $D$, so we need to check $3n^2-2n$ constraints, which is **21** for a 3×3 sudoku.

For example, we can skip one row in each band and one column in each stack. The corresponding spanning tree is a star centered at $o$. In fact our sudoku matroid is the cographic matroid of $D$.

# sudoku on graphs

We are going to play Sudoku on a class of connected graphs whose clique number $\omega(G)$ equals the chromatic number $\chi(G)$, and in which every edge belongs to some maximum clique.
For example, bipartite graphs, sudoku graphs and the octahedron belong to this class.

We use $k=\omega(G)\ge 2$ colors to color the vertices. A constraint is satisfied if all the $k$ colors appear in the corresponding maximum clique. Since every edge belongs to some maximum clique, satisfying all the constraints is equivalent to a proper $k$-coloring of $G$.

In a sudoku graph two cells are adjacent if they are in the same row, column or block. Note that if two cells in different blocks are in the same row, then any cell adjacent to both has to be in that row. Similarly for columns. So the maximum cliques are exactly the rows, columns and blocks.

Here are some graph classes in which every edge belongs to some maximum clique.

- odd cycles of length at least 5. $\omega(G)\neq \chi(G)$
- bipartite graphs. $\omega(G)= \chi(G)$ and we have sudoku matroid on maximum cliques.
- sudoku graphs. $\omega(G)= \chi(G)$ and sudoku matroid ✓
- octahedron. $\omega(G)= \chi(G)$ and sudoku matroid ×

Is there a nice characterization of graphs that

1. $\omega(G)=\chi(G)$ and that
2. maximum cliques cover all edges?

## solvability

Let $G$ be a graph in which every edge is in a maximum clique.
Let $H$ be the clique line graph of $G$, in which the vertex set is the set of maximum cliques and there are $t$ parallel edges if two cliques share $t$ vertices.

Note that one can also think about the $k$-uniform hypergraph $\mathcal H$ of maximum cliques and see that $H$ is the [line graph of a uniform hypergraph](https://en.wikipedia.org/wiki/Line_graph_of_a_hypergraph).

There are some existing works on uniform hypergraph coloring.
Czumaj and Sohler [@czumaj_testing_2001] showed an $\e$-tester for $\ell$-colorability of $k$-uniform hypergraphs with running time $\exp(\tilde O(k\ell/\e)^2)$.
Note that the definition of proper coloring on hypergraphs is no monochromatic hyperedge.

We can ask our sudoku question in two equivalent ways.

1. Is $\mathcal H$ *$k$-rainbow colorable*?
A hypergraph is $k$-rainbow colorable if there exists a vertex coloring using $k$ colors such that each hyperedge has all the $k$ colors. See [@guruswami_hardness_2018] and [@guruswami_rainbow_2020] for references. Another equivalent question is whether $\mathcal H$ is $k$-partite.[^6]
2. What is the strong chromatic number $\gamma(\mathcal H)$? A coloring is strong if no color appears twice in the same hyperedge. (see [@agnarsson_strong_2005]) We want to check if $\gamma(\mathcal H)=k$.

So one way to get exactly the graphs in our question is to take a $k$-partite $k$-uniform hypergraph and make each hyperedge a clique. The $k$ parts give a proper coloring. Conversely, given such a graph, take its color classes as the parts and its maximum cliques as the hyperedges. We get back the original graph since every edge belongs to some maximum clique.

We try to characterize this subclass of $k$-uniform hypergraphs using line graphs.

::: Lemma
If $H$ is a tree, then $G$ is a perfect graph.
:::

::: Proof
Take a leaf of $H$. The corresponding clique shares vertices with only one other maximum clique. All its remaining vertices have their neighbors inside this clique, since every edge is covered by a maximum clique. Delete these vertices and repeat. This gives a perfect elimination ordering, so $G$ is chordal and thus perfect.
:::

::: Lemma
If $H$ is bipartite, then $\omega(G)=\chi(G)$.
:::

::: Proof
Let $C$ be a maximum clique in $G$. Let $C_i$'s be the other maximum cliques sharing vertices with $C$. We write $S_i=C\cap C_i$ for the vertex intersections. One can see that if $S_i\cap S_j$ is nonempty then we will have a triangle in the clique line graph $H$.
So the $S_i$'s are disjoint since $H$ is bipartite. In particular $\Delta(H)\le k$.

Now consider an edge coloring of $H$ and recover from it a proper vertex coloring of $G$.
It follows from Kőnig's theorem that $H$ has an edge coloring using exactly $\Delta$ colors where $\Delta$ is the max degree in $H$. Note that each edge in $H$ corresponds to a shared vertex of two cliques.
We color the vertex with the same color as the corresponding edge in $H$.
Now the partial coloring is proper for each clique since colors are taken from a proper edge coloring.
Finally, one can see that for each maximum clique the number of uncolored vertices is exactly the number of unused colors among the $k$ colors. Each uncolored vertex belongs to only one maximum clique, so we can use the remaining colors arbitrarily in each clique.
:::

::: Remark
Bipartite $H$ covers even cycles but excludes both the octahedron and sudoku graphs. In fact a vertex belonging to three maximum cliques already gives a triangle in $H$.
:::

First we need to find a nice characterization of line graph or something else that covers sudoku graphs but excludes odd cycles of length at least 5.
I guess there should be some connections in group theory.
The plan is to try graph classes in [Graph families defined by their automorphisms](https://en.wikipedia.org/wiki/Graph_automorphism#Graph_families_defined_by_their_automorphisms).
Note that regular graphs, vertex-transitive graphs and Cayley graphs won't work.

## integral, Cayley and NEPS

[Sudoku graphs](https://en.wikipedia.org/wiki/Sudoku_graph) are [integral](https://en.wikipedia.org/wiki/Integral_graph) [Cayley](https://en.wikipedia.org/wiki/Cayley_graph) graphs.

I guess integral might be a key property to separate odd cycles and sudoku graphs, since the only integral odd cycle is $C_3$ which does not contradict the $\chi=\omega$ condition.

### integral & NEPS

Torsten Sander [@Sander_2009] proved that sudoku graphs are integral.
By integral it means that the eigenvalues of the adjacency matrix are all integral.

Sander's proof basically shows that sudoku graphs are NEPS of four complete graphs and then uses an existing theorem on eigenvalues of NEPS.
Given a set $B\subset \set{0,1}^n\setminus\{\mathbf 0\}$ and graphs $G_1,\ldots,G_n$, the non-complete extended $p$-sum (NEPS) of these graphs with respect to basis $B$ is the graph $G$ with vertex set $V(G)=V(G_1)\times \dots \times V(G_n)$ and edge set $E(G)$ such that $(x_1,\ldots,x_n),(y_1,\ldots,y_n)\in V(G)$ are adjacent iff there exists some $n$-tuple $(b_1,\ldots,b_n)\in B$ such that $x_i=y_i$ whenever $b_i=0$ and $x_i,y_i$ are adjacent in $G_i$ whenever $b_i=1$.

::: Lemma
Let $n\geq 2$ be an integer and $G_1=\cdots=G_4=K_n$.
If $G$ is the NEPS of $G_i$ for basis
\[
\begin{aligned}
  B=\{&(0,0,0,1),\\
   &(0,0,1,0),\\
   &(0,1,0,0),\\
   &(1,0,0,0),\\
   &(0,1,0,1),\\
   &(1,1,0,0),\\
   &(0,0,1,1)\}
\end{aligned}
\]
then $G$ is a sudoku graph.
:::

See Figure 3 in [@Sander_2009] for the proof.

### Cayley

Let $G$ be a group and let $S$ be a generating set of $G$. The Cayley graph $\Gamma(G,S)$ is a directed regular graph in which the vertices are the elements in $G$ and there is an edge from $u$ to $su$ with label $s$ for every $s\in S$.

A sudoku graph with $n^2\times n^2$ vertices is a Cayley graph of the abelian group $\Z_n^4$.
(Sudoku graphs are undirected. Consider a bi-directional edge undirected.)
There's a one-to-one mapping from every vertex in sudoku graph (every cell in sudoku grid) to $\Z_n^4$.
The tuple $(a,b,c,d)$ indexes the vertex in the $a$-th band, $b$-th row in that band, $c$-th stack and $d$-th column in that stack (assuming numbers are 0-indexed).
Then the generating set is as follows, where $X=\Z_n\setminus\{0\}$.
\[
\begin{aligned}
S   &=    \{(0,0,0,x): x\in X\}\\
    &\cup \{(0,0,x,0): x\in X\}\\
    &\cup \{(0,x,0,0): x\in X\}\\
    &\cup \{(x,0,0,0): x\in X\}\\
    &\cup \{(0,x,0,y): x,y\in X\}\\
    &\cup \{(x,y,0,0): x,y\in X\}\\
    &\cup \{(0,0,x,y): x,y\in X\}.
\end{aligned}
\]

Now one can see that each tuple in the basis of NEPS corresponds to a pattern of elements in the generating set.

So does being an integral Cayley graph help?

Consider the Cayley graph of $\Z_2^4$ with generating set $S=\{e_1,e_2,e_3,e_4,(1,1,1,1)\}$ where the $e_i$'s are the unit vectors. It is integral since for each $a\in\Z_2^4$ the function $x\mapsto(-1)^{a\cdot x}$ is an eigenvector with eigenvalue $\sum_{s\in S}(-1)^{a\cdot s}$, and these 16 vectors are orthogonal.
No two generators sum to a generator, so there is no triangle. But adding the five generators one by one gives a 5-cycle. So we still have $\omega(G)=2<\chi(G)$.

## matroid on maximum cliques

Let's go back to (@span). What happens if $G$ is bipartite?

The maximum cliques are just edges. Let $T\subseteq E(G)$ and $uv\in E(G)\setminus T$. If there is a $u,v$-path in $T$, it has odd length. So in any 2-coloring satisfying $T$, $u$ and $v$ have different colors. Otherwise we can start with a proper 2-coloring of $G$ and exchange the two colors in the component of $u$ in $(V(G),T)$ to make $u$ and $v$ have the same color.

So we get exactly the span function of the graphic matroid of $G$.

Now consider the octahedron $K_{2,2,2}$. Let the three parts be $\{a_0,a_1\},\{b_0,b_1\},\{c_0,c_1\}$. We write $ij\ell$ for the maximum clique $\{a_i,b_j,c_\ell\}$.

Take $T=\{010,001\}$. One can see that $T$ does not span $000$ since we can give $b_0,c_0$ the same color, $b_1,c_1$ another color and $a_0$ the third color.
But $T+100$ spans $000$ since all three edges of $000$ are covered. On the other hand $T+000$ does not span $100$ since we haven't even used $a_1$. So (@span) fails.

In fact this gives a characterization for complete $k$-partite graphs.

::: Lemma
A complete $k$-partite graph with nonempty parts has a sudoku matroid on its maximum cliques iff at most two parts have more than one vertex.
:::

::: Proof
If three parts have at least two vertices each, pick two from each of them and one from each remaining part. Give the $k-3$ single vertices distinct colors and add them to each of the above triangles. The same example works with the remaining three colors.

Otherwise all the maximum cliques have $k-2$ fixed vertices in common. Once we check one clique, these vertices use up $k-2$ colors. So we are left with the bipartite graph on the other two parts. Vertices in no checked clique can still be colored arbitrarily, and the empty set spans nothing. Thus we get the graphic matroid of this bipartite graph.
:::

[^1]: The idea is from the answers of François Brunault and Emil Jeřábek in the [MathOverflow question](https://mathoverflow.net/questions/129143).

[^2]: Note that $\span(T\cup V_0)$ is the subspace of $V$ spanned by vectors in $T\cup V_0$.

[^3]: The constraints are linearly independent in $V$. We will see that their images in $V/V_0$ are not.

[^4]: We will work on vector spaces. To avoid confusions we use $\span_\#$ for sudoku span function and use $\span$ for the span function in vector spaces and matroids.

[^5]: This requires some properties of the [sudoku graph](https://en.wikipedia.org/wiki/Sudoku_graph) and does not hold for all perfect graphs. See the $K_{2,2,2}$ example in the matroid union post.

[^6]: For fixed $k\ge 3$ this is NP-complete. Given a graph, add $k-2$ new vertices to each edge to make a hyperedge, using different new vertices for different edges. The resulting hypergraph is $k$-partite iff the original graph is $k$-colorable.
