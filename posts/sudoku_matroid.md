---
title: Sudoku Matroids
author: Yu Cong
tags: matroid
lang: en
date: 2025-12-16
showtoc: true
---

*I wrote the original draft. **ChatGPT Astra** completed the proofs and finished the post.*

Suppose somebody has filled a $9\times 9$ Sudoku and won't show it to me.
I can ask whether a row, a column or a block contains each of the nine digits exactly once.
How many questions do I have to ask to verify the solution?

Here is a way to save six questions. Check the nine blocks. In the first three rows together, each digit now occurs three times. So if the first two rows pass, I can skip the third one. This saves one row in each *band* of three rows, and similarly one column in each *stack* of three columns.

Can I save one more question by skipping some blocks instead?

I came across this problem in [Tony Huynh's post on The Matroid Union](https://matroidunion.org/?p=1070).
The answer is no. In fact, **every inclusion-minimal set of checks that suffices has size 21**.
I like the proof in [the MathOverflow discussion](https://mathoverflow.net/questions/129143/verifying-the-correctness-of-a-sudoku-solution), especially the combination of François Brunault's linear map and Emil Jeřábek's alternating paths. I'll describe it using a graph with seven vertices.

Then I want to ask two questions about playing Sudoku on graphs.

1. [Which graphs can occur](#which-graphs-give-a-board) if we put a digit at each vertex and check the maximum cliques?
2. [When does implication among these checks give a matroid?](#when-is-there-a-matroid)

The second question has an exact test using graph coloring. I'll show why the obstructions can be arbitrarily large, then give [simpler criteria for several graph classes](#some-graph-classes).

# A matroid on the checks

Let $S$ be the set of checks. For $T\subseteq S$, write $s\in\span_\#(T)$ if **every** filling passing all checks in $T$ also passes $s$. A *verifier* is a set $T$ with $\span_\#(T)=S$. Even if we choose queries adaptively, the queries on the all-yes branch must form a verifier.

This span is extensive, monotone and idempotent. To get a matroid we only need exchange [@oxley_matroid_2011]. Writing $T+t$ for $T\cup\{t\}$, we want
\[
 s\in\span_\#(T+t)\setminus\span_\#(T)
 \quad\Longrightarrow\quad t\in\span_\#(T+s).
\]
Then the minimal verifiers are precisely the bases.

## Counting digits

For now a check is any set of $k$ cells, and we have $k$ digits. Write $a_s$ for the incidence vector of $s$ in $\mathbb Q^{\text{cells}}$.
A filling $f$ gives a linear map $\phi_f$ sending the unit vector of cell $v$ to the unit vector of digit $f(v)$. Thus $\phi_f(a_s)$ counts the occurrences of each digit in $s$, and $s$ passes iff $\phi_f(a_s)=\mathbf 1$.

If $a_s=\sum_{t\in T}\alpha_t a_t$, summing coordinates gives $k=k\sum_t\alpha_t$. Applying $\phi_f$ to the same equation gives
\[
 a_s\in\span\{a_t:t\in T\}
 \quad\Longrightarrow\quad s\in\span_\#(T).
\]

I originally tried to reverse this argument. If $a_s$ is outside the span, linear algebra gives me a linear functional vanishing on the checked vectors and nonzero on $a_s$. How do I turn such a functional into a filling of the grid?

## The graph of unchecked constraints

In an order $n$ Sudoku, $n\ge 2$, there are $n$ bands, $n$ stacks and $n^2$ blocks. Each block has $n\times n$ cells. So $k=n^2$ and there are $3n^2$ checks on $n^4$ cells.

Make a multigraph $D$ with one vertex $o$, one vertex $B_i$ per band and one vertex $P_j$ per stack. Each check is an edge. Orient them as follows.

\[
  o \xrightarrow{\text{row in band }i} B_i
    \xrightarrow{\text{block }ij} P_j
    \xrightarrow{\text{column in stack }j} o
\]

There are $n$ parallel edges from $o$ to each $B_i$ and from each $P_j$ to $o$. A cell corresponds to a triangle in this picture. Its three edges are exactly the checks containing that cell.

::: {.Theorem #bridges}
Delete the edges in $T$ from $D$. An unchecked $s$ is in $\span_\#(T)$ iff it is a bridge of $D-T$.
:::

::: Proof
At each vertex the sum of the incoming incidence vectors equals the sum of the outgoing ones. At a band this just says that its rows and its blocks cover the same cells.

If $s$ is a bridge, sum these equalities over the vertices on one side of the bridge in its component of $D-T$. Internal edges cancel. The only unchecked edge across the cut is $s$, with coefficient $\pm1$. Thus $a_s$ is in the span of the checked vectors.

For the converse, let $s$ lie on a simple cycle of unchecked edges, ignoring orientations. We'll make a filling in which **exactly the checks on this cycle fail**.

For two parallel row edges, start with a correct grid and swap the entries of the two rows in one column. They are in the same block. Only the two rows fail. Similarly for two columns.

Otherwise, the block edges of our cycle form either an even cycle between bands and stacks, or a path obtained by removing $o$. Mark the successive blocks alternately with digits $x$ and $y$. Choose one row in each visited band and one column in each visited stack. At an endpoint of the path use the row or column specified by the edge to $o$.

Suppose we have a correct grid with the marked digit at the intersection of the chosen row and column in each marked block. Change $x$ to $y$ and $y$ to $x$ at just these cells. Here is a path of three blocks, showing only the chosen rows and columns. The dot is an untouched cell.

~~~
               before       after
first row       x   ·       y   ·
second row      y   x       x   y
                                ↑
                          last column
~~~

Each marked block has one wrong digit. In the example the second row and first column still pass. In general, at an internal vertex of the path the two changes in the chosen row or column cancel. The endpoints get just one change each. On a cycle of blocks all changes cancel in the rows and columns.

It remains to construct the grid we just assumed. Index everything from $0$ and take digits in $\Z_n^2$, with $x=(0,0)$ and $y=(1,1)$. In block $ij$ put the following digit in local row $r$ and local column $c$.
\[
 f(i,r,j,c)=\big(r+\pi_i(j),\,c+\sigma_j(i)\big)\pmod n.
\]
Here $\pi_i$ is any permutation of the stacks for band $i$, and $\sigma_j$ any permutation of the bands for stack $j$. Each block is correct by translation. Along a row, the first coordinate runs through all residues as we change stacks, and within each block the second coordinate runs through all residues. Columns work symmetrically.

At the chosen row $r$ in band $i$, the marks prescribe at most two values of $\pi_i$, namely $-r$ and $1-r$ at distinct stacks if both occur. These are distinct, so extend to a permutation arbitrarily. The second coordinates prescribe $\sigma_j$ independently in exactly the same way. This gives the required grid.
:::

So the two spans do agree for Sudoku. Even better, [@bridges] identifies the matroid as the **cographic matroid** $M^*(D)$. A set verifies the grid iff the unchecked edges form a forest. It is minimal iff they form a spanning tree. Hence the answer is
\[
 3n^2-(2n+1-1)=3n^2-2n.
\]
For $n=3$ this is $21$. The six checks we skipped at the beginning form a star centered at $o$.

# Sudoku on graphs

Now take a different graph $G$. Its vertices are the cells. In the usual Sudoku graph two cells are adjacent if they occur in a common check.

Why are the maximum cliques exactly the checks? If a clique meets two different blocks, cells in those blocks must agree in row or in column. Say we have two such cells in the same row. Their blocks are in different stacks, so any cell adjacent to both must be in that row. The other case is symmetric. A clique inside one block has size at most $n^2$ as well.

In fact the proof above gives more examples. Replace the complete bipartite graph between bands and stacks by **any simple $n$-regular bipartite graph**. Put an $n\times n$ block on each edge. At a band join together the corresponding rows of its incident blocks, and at a stack do the same for columns. Again the only maximum cliques are rows, columns and blocks. In the formula for $f$, simply use bijections from the neighbors of each vertex to $\Z_n$. The entire cycle argument goes through. For example, with $n=2$ we can arrange the blocks around any even cycle.

## Which graphs give a board?

Let $G$ be a finite simple graph with $k=\omega(G)\ge 2$. Let $S$ be the family of **maximum** cliques, all of size $k$. A filling is any map $V(G)\to[k]$. A clique passes if it is rainbow, i.e., all its colors are distinct.

We can ask these checks on any graph. I want every edge to occur in a check, and at least one filling to pass all checks. With the first requirement, passing all checks is exactly proper coloring, so the second says $\chi(G)=\omega(G)$. We may work one connected component at a time and ignore isolated vertices.

::: Proposition
The graphs satisfying both requirements are exactly those obtained by taking $k$ disjoint sets of vertices, choosing a nonempty family of transversals (one vertex from each set), and making each chosen transversal a clique. Add no other edges.
:::

::: Proof
Given a solution, take its color classes as the sets and all maximum cliques as the transversals. Edge coverage recovers $G$. Conversely the parts give a proper $k$-coloring and a chosen transversal gives a $k$-clique. Every edge belongs to one of these cliques.
:::

In hypergraph terminology these are the *2-sections* of $k$-partite $k$-uniform hypergraphs. A solution is a strong $k$-coloring [@agnarsson_strong_2005], also called a rainbow coloring [@guruswami_rainbow_2020]. There is a small trap here. Making the transversals into cliques can create extra maximum cliques. For example the triples $abx,acy,bcz$ create the triangle $abc$. This doesn't change solvability, but it changes our ground set of checks.

Recognizing solvable boards is already NP-complete for $k=3$, even with edge coverage promised. Here is a reduction from [3-colorability](https://www.students.cs.ubc.ca/~cs-320/2010W1/handouts/3color.html). Discard isolated input vertices and assume there is at least one edge. For each vertex $v$ take a private edge $p_vq_v$. For each input edge $e=uv$ make a triangle on three fresh vertices $u_e,v_e,w_e$. Join $u_e$ to both ends of the private edge of $u$, and similarly for $v_e$.

These triangles and the triangles $\{p_v,q_v,v_e\}$ are all the maximal cliques. All the copies $v_e$ must receive the third color missing on $p_vq_v$. Thus a solution gives a proper 3-coloring of the input, and any such coloring extends by filling in the private edges and the $w_e$'s. Checking a proposed coloring takes polynomial time.

## A detour through Cayley graphs

I first thought the fact that Sudoku graphs have integer adjacency eigenvalues [@Sander_2009] might help rule out odd cycles. In the coordinates $(i,r,j,c)$ above, two distinct cells are adjacent iff the coordinates in which they differ form a subset of one of
\[
 \{j,c\},\qquad \{i,r\},\qquad \{r,c\}.
\]
These correspond to rows, columns and blocks. The indicator vectors of the seven allowed nonempty subsets give the basis for the non-complete extended $p$-sum (NEPS) of four copies of $K_n$. Taking all differences with those supports gives the generators of the Cayley graph on $\Z_n^4$.

But even an integral Cayley graph can fail the coloring test. On $\Z_2^4$ take the four unit vectors and $(1,1,1,1)$ as generators. No two generators sum to a generator, so the graph is triangle-free. Using the five generators in order gives a 5-cycle. Thus $\omega=2<\chi$. And its eigenvalues are integers, since the characters $z\mapsto(-1)^{a\cdot z}$ form an eigenbasis and each eigenvalue is a sum of five signs.

# When is there a matroid?

From now on assume the board has a solution. There are two slightly different questions here. Huynh asks whether the minimal verifiers are the bases of some matroid, using all *maximal* cliques and $\chi(G)$ colors. I'll keep the maximum cliques and ask for the whole span function to be matroidal. Even when all maximal cliques have the same size, the distinction between bases and span matters.

## A graph test

For $T\subseteq S$ let $G_T$ have all the vertices of $G$ and just the edges covered by $T$. A filling passing $T$ is precisely a proper $k$-coloring of $G_T$.

For two vertices $u,v$, identify them in $G_T$, keeping a loop if they were adjacent. The resulting graph $G_T/uv$ is $k$-colorable iff we can pass $T$ with $u$ and $v$ the same color. With the convention that a loop gives chromatic number $\infty$, we get
\[
 s\in\span_\#(T)
 \quad\Longleftrightarrow\quad
 \chi(G_T/uv)>k \quad\text{for all distinct }u,v\in s.
\]

This also tells us what happens if we drop the edge coverage requirement. The checks have a solution iff $G_S$ is $k$-colorable. They certify proper coloring of $G$ iff $\chi(G_S/uv)>k$ for every uncovered edge $uv$.

Here is a forbidden subgraph characterization. It involves only unions of copies of $K_k$, vertex identifications and ordinary coloring. The size of the subgraphs we need to look for will be an issue.

::: {.Theorem #obstruction}
The span is matroidal iff $G$ contains no configuration of distinct $k$-cliques $s,t_1,\ldots,t_m$ with the following properties. Write $T=\{t_1,\ldots,t_m\}$.

1. In $G_T$, identifying any pair of vertices of $s$ makes the graph impossible to $k$-color.
2. For each $i$, in $G_{T\setminus\{t_i\}}$ some pair in $s$ can be identified while preserving $k$-colorability.
3. For some $i$, in $G_{(T\setminus\{t_i\})+s}$ some pair in $t_i$ can be identified while preserving $k$-colorability.
:::

::: Proof
The first two conditions say that $T$ is inclusion-minimal among the sets forcing $s$. Exchange with $T\setminus\{t_i\}$ would allow us to recover any $t_i$ by putting $s$ back. The third condition says this fails.

Conversely, if $U+t$ forces $s$, $U$ does not force $s$, and $U+s$ does not force $t$, take a minimal subset $T$ of $U+t$ forcing $s$. It has to contain $t$. Since even $U+s$ cannot recover $t$, we have the third condition for $t_i=t$.
:::

The subgraphs here needn't be induced. We can ignore every edge outside the chosen checks, since a witness only has to pass the checks we specify. In particular a failure of exchange survives adding more checks on the same alphabet.

## Why small obstructions won't suffice

Start with the four triangles $abc,abx,acy,bcz$ from above. The last three together cover the edges of $abc$. Omit any one of them and we can give the endpoints of the corresponding edge of $abc$ the same color, then complete the two remaining outer triangles. Each outer triangle has a private vertex, so none can be recovered from the others. This is already an obstruction in [@obstruction].

It also answers the question about bases. The unique minimal verifier consists of the three outer triangles, so it is the unique basis of a matroid in which $abc$ is a loop. But $\span_\#(\varnothing)$ is empty. That matroid gets the span wrong.

We can stretch the example indefinitely. Write $b=b_0$. Replace $abx$ by $ab_mx$, and for $i=1,\ldots,m$ add the two triangles
\[
 \{p_i,q_i,b_{i-1}\},\qquad \{p_i,q_i,b_i\}
\]
using fresh vertices $p_i,q_i,b_i$ at each step. Take only the edges in the listed triangles, including $abc,acy,bcz$. There are no further triangles. Each pair of new triangles forces $b_{i-1}$ and $b_i$ to have the same color. A solution is obtained by giving $a,b,c$ different colors, copying the color of $b$ along the chain and filling in the remaining vertices.

All the other triangles together force $abc$. In fact **this is the only nontrivial implication with the conclusion outside the premises**.

- No triangle with a private vertex is forced. To fail just one triangle in the chain, start with distinct colors on $a,b,c$ and switch from the color of $b$ to that of $c$ at the broken link. Color $p_i,q_i$ to satisfy the remaining triangle there. The end $b_m$ still differs from $a$.
- To make $abc$ fail when $acy$ or $bcz$ is missing, give the endpoints of the missing edge of $abc$ the same color. Give the third vertex a different color and copy the color of $b$ along the chain. If $ab_mx$ is missing, let $a,b$ agree and $c$ differ. If a chain triangle is missing, use the same assignment and switch to a color different from $a$ at the broken link.

Thus every proper subfamily gives a free matroid, meaning that no check is forced by the others. The whole family violates exchange. Already for $k=3$, there is no bound on the number of cliques needed to witness a failure.

## If we only care about bases

There is another test that makes it easy to see the difference between the two questions. Partition $V(G)$ into at most $k$ parts in all possible ways. For each partition take the set of cliques having two vertices in the same part. These are exactly the possible sets of failed checks. Let $\mathcal D$ consist of the inclusion-minimal **nonempty** such sets.

::: Proposition
The minimal verifiers form the bases of a matroid iff $\mathcal D$ satisfies elimination. That is, for distinct $D_1,D_2\in\mathcal D$ and $s\in D_1\cap D_2$ there is a $D_3\in\mathcal D$ with
\[
 D_3\subseteq (D_1\cup D_2)\setminus\{s\}.
\]
The span $\span_\#$ is matroidal iff elimination holds and every possible set of failed checks is a union of members of $\mathcal D$.
:::

::: Proof
A verifier meets every member of $\mathcal D$. Equivalently, its complement contains no member of $\mathcal D$. So the complements of minimal verifiers are the maximal sets avoiding these forbidden subsets. They form the bases of the dual matroid iff the minimal forbidden subsets are its circuits. The only circuit axiom left to check is elimination.

In that case $\mathcal D$ is the family of cocircuits of the original matroid. A check $s$ is outside the matroid span of $T$ iff some cocircuit through $s$ misses $T$ (take the complement of a hyperplane containing $T$ and missing $s$). For $\span_\#$ the same statement holds with *any possible set of failures* in place of a cocircuit.

Thus the union condition suffices. Conversely, given any possible failure set $F$, take $T=S\setminus F$. If the spans agree, each $s\in F$ lies in a cocircuit contained in $F$.
:::

For Sudoku the members of $\mathcal D$ are exactly the cycles of our multigraph. For the four triangles above they are the three singletons consisting of an outer triangle. No union of them contains $abc$.

# Some graph classes

The general tests can be expensive. Here are cases where we can read off much more from the graph.

## Bipartite and complete multipartite graphs

On a bipartite graph with an edge, $k=2$ and the checks are edges. A checked path forces the colors of its endpoints to agree or differ according to its parity. In different components we can flip the two colors independently. Thus an unchecked edge is forced iff its endpoints are connected by checked edges. This is the graphic matroid.

What happens if we add a third part?

::: Proposition
On a complete $k$-partite graph with nonempty parts, $\span_\#$ is a matroid span iff at most two parts have more than one vertex.
:::

::: Proof
Choose two parts $A,B$ so that all other parts are singletons, if possible. Each check is an edge of $K_{A,B}$ together with the same $k-2$ vertices. As soon as we check anything, these common vertices use $k-2$ different colors. On the checked edges we are left with the bipartite problem. Isolated vertices of the checked graph can be colored freely. The empty set forces nothing either, so we get $M(K_{A,B})$.

Otherwise choose two vertices from each of three parts and one from each remaining part. Set aside the $k-3$ common vertices and their colors. We have the octahedron $K_{2,2,2}$ from Huynh's post. Denote a triangle $a_i b_j c_\ell$ by $ij\ell$.

Check $T=\{010,001\}$. Adding $100$ forces $000$ since its three edges are now covered. Yet $T$ alone allows $b_0,c_0$ to have the same color. For instance, give $a_0$ color 1, $b_0,c_0$ color 2 and $b_1,c_1$ color 3. And $T+000$ cannot force $100$, since $a_1$ occurs in none of these three checks. Exchange fails.
:::

Even the minimal verifiers on the octahedron have different sizes. Compare
\[
 \{000,110,101\}
 \quad\text{and}\quad
 \{000,001,011,111\}.
\]
In the first set, $a_0,b_0,c_0$ have distinct colors and $a_1$ must avoid the colors of $c_0$ and $b_0$, so $a_1$ agrees with $a_0$. This determines $b_1,c_1$ as well. Each check has a private vertex within the set.

In the second set, consecutive triangles share an edge and force the two remaining vertices to agree in color. Dropping either end leaves a vertex unchecked. Dropping $001$ allows us to swap the colors of $b_1,c_1$ in a solution, and dropping $011$ allows a swap of $a_0,b_0$. Thus both verifiers are minimal.

## Chordal graphs

::: Proposition
On a chordal graph, $\span_\#$ is matroidal iff every maximum clique has a private edge, i.e., an edge in no other maximum clique. The matroid is then free.
:::

::: Proof
Take a [perfect elimination ordering](https://www.seas.ucla.edu/~vandenbe/publications/chordalsdp.pdf) of $G$. The later neighbors of each vertex form a clique, so there are at most $k-1$ of them. In particular greedy coloring in reverse order gives a solution.

Take any nonempty family of maximum cliques and its earliest vertex $v$. Only one member can contain $v$, since it must use all $k-1$ later neighbors. Recoloring $v$ can make just that member fail within the family. So the family cannot be a matroid circuit, in which each element is forced by the others. If we have a matroid it must be free. A clique without a private edge would be forced by the others.

Conversely, suppose $uv$ is private to $s$, with $u$ earlier than $v$. Color greedily in reverse order, except that at $u$ we copy the color of $v$. The already colored neighbors of $u$ form a clique and have distinct colors. Continue greedily. The only monochromatic edge is $uv$, so only $s$ fails. If we can do this for every $s$, no unchecked clique is ever forced.
:::

## Bipartite intersection graphs

I also tried taking the intersection graph $H$ of the maximum cliques of $G$. Two checks are adjacent in $H$ if they share a vertex. If $H$ is bipartite, no vertex belongs to three checks. Replace each edge by one edge per shared vertex and attach a leaf edge for each vertex belonging to just one check. A solution is now a proper $k$-edge-coloring of this bipartite multigraph, which exists by Kőnig's edge coloring theorem.

Can we get a matroid out of the same hypothesis? In fact we can go back to the linear map at the beginning.

Call a $0,1$ matrix *balanced* if it has no square submatrix of odd order with exactly two ones in each row and column. Let $A$ have rows $a_s$ indexed by checks and columns indexed by cells.

::: Theorem
If $A$ is balanced, a solution exists and $\span_\#$ agrees with linear span of the rows over $\mathbb Q$.
:::

::: Proof
I'll use the [balanced matrix theorem, Theorem 2.1 in this survey](https://eprints.whiterose.ac.uk/id/eprint/74351/2/surveyFINAL.pdf#page=4). For every submatrix $M$ of $A$, the polytope
\[
 \{z:0\le z\le 1,\ Mz=\mathbf 1\}
\]
has integral vertices.

Suppose each row of $M$ has $d>0$ ones. The constant vector $\mathbf 1/d$ is feasible, so there is a $0,1$ solution. Color the selected columns with the first color and delete them. Each row now has $d-1$ ones. Repeat until every row has all $d$ colors, coloring any unused columns arbitrarily. Taking $M=A$ proves solvability.

Now suppose $a_s$ lies outside the row span of $A_T$, the submatrix of checked rows. Take $h$ with $A_T h=0$ and $a_s h\ne 0$. For sufficiently small $\varepsilon>0$,
\[
 z=\mathbf 1/k+\varepsilon h
\]
is feasible for $M=A_T$ since $k\ge 2$, but $a_s z\ne 1$. Some vertex of the polytope must also have this property. Use that integral vertex to choose the first color. Finish coloring the checked rows as before. Check $s$ already has the wrong number of occurrences of the first color, so it fails.
:::

If $H$ is bipartite, $A$ is balanced. Indeed, in a submatrix with two ones per row and column, each selected column meets one row on each side of $H$. Counting ones on each side gives equally many rows.

For connected bipartite $H$ we can even name the matroid. In a linear dependence, the coefficients at adjacent checks must be negatives of one another. A cell belonging to just one check forces that check's coefficient to be zero, and hence all coefficients are zero. This gives the free matroid. Otherwise the alternating sum over the two sides is the only dependence up to scaling. We get the uniform matroid $U_{m-1,m}$ where $m=|S|$.

Does this give a second proof for Sudoku? Unfortunately the matrix is already unbalanced for $n=2$. Pick a block $b$, a row $r$ and column $c$ through it, and a row $r'$ and column $c'$ missing it. In the cyclic order
\[
 b,\ r,\ c',\ r',\ c,\ b
\]
pick a cell at each consecutive intersection, avoiding $c$ at the first one and $r$ at the last one. These five cells and five checks give the forbidden submatrix.

## One last example

Is agreement with rational span necessary for a Sudoku matroid? Take an 8-cycle, add the four edges joining opposite vertices and call the result $L$. Let $G$ be its line graph. Since $L$ is cubic and triangle-free, the maximum cliques of $G$ are the eight stars of $L$. Alternate colors 1 and 2 around the cycle and give the four chords color 3.

If seven stars pass, each color has occurred seven times at those stars. Its total count must be even since every edge has two ends. So the last star contains each color once. Conversely we can fail exactly any two stars by interchanging 1 and 2 along a cycle path between them. The matroid is $U_{7,8}$.

But in a rational dependence the coefficients still have to alternate along edges of $L$. A chord and half the cycle form an odd cycle, so every coefficient is zero.

This is what I missed when trying to prove the converse by linear algebra. On the Sudoku grid a cut gives the implication and a cycle gives an actual counterexample to every missing implication. On this last graph it is parity that gives the implication, and the same trick of swapping two digits along a path still tells us exactly what we can get away with skipping.
