# string_to_characters/2: the text for the GLP paper

A draft of the thread "Add GLP string to characters predicate" of Optimisation Grassroots, 2026-12-29, for Udi's approval at the merge of the branch `opt/string-characters`.  The paper is GLP-ICLP-2026, `sections/appendix-guards.tex` at main b040b92.  This file is deleted when the paper has the text.

Inserted text has a line under every character.  The rest of the paper is not shown.  Each table row and the paragraph is given again as LaTeX in the last section, for the thread that applies it.

## The reason

A GLP program can load a text by load_file/2, and join strings by string_concat/2, and has no predicate that takes a string apart.  So the programs that read the texts of the contracts, their pragmas and the logs of the simulations are in Python and Perl (docs/languages-2026-12-29.md of Grassroots-Project-Overview, Sections 2 and 4).

## The items

1. The table of body kernels, the group Text, a new row after '_string_to_term':

'̲_̲s̲t̲r̲i̲n̲g̲_̲t̲o̲_̲c̲h̲a̲r̲a̲c̲t̲e̲r̲s̲'̲(̲S̲t̲r̲i̲n̲g̲?̲,̲ ̲L̲i̲s̲t̲(̲S̲t̲r̲i̲n̲g̲)̲)̲ | T̲h̲e̲ ̲c̲h̲a̲r̲a̲c̲t̲e̲r̲s̲ ̲o̲f̲ ̲a̲ ̲s̲t̲r̲i̲n̲g̲

2. The table of kernel predicates, a new row after string_to_term:

p̲r̲o̲c̲e̲d̲u̲r̲e̲ ̲s̲t̲r̲i̲n̲g̲_̲t̲o̲_̲c̲h̲a̲r̲a̲c̲t̲e̲r̲s̲(̲S̲t̲r̲i̲n̲g̲?̲,̲ ̲L̲i̲s̲t̲(̲S̲t̲r̲i̲n̲g̲)̲)̲.̲ | T̲h̲e̲ ̲c̲h̲a̲r̲a̲c̲t̲e̲r̲s̲ ̲o̲f̲ ̲a̲ ̲s̲t̲r̲i̲n̲g̲

3. The heading of the paragraph Text:

Text (string_concat/2, term_to_string/2, s̲t̲r̲i̲n̲g̲_̲t̲o̲_̲t̲e̲r̲m̲/̲2̲,̲ ̲s̲t̲r̲i̲n̲g̲_̲t̲o̲_̲c̲h̲a̲r̲a̲c̲t̲e̲r̲s̲/̲2̲,̲ ̲hash/2)

The heading of today does not name string_to_term/2, which the paragraph defines.

4. The paragraph Text, new sentences after the sentence that ends "which aborts where S is not the text of one ground term.":

s̲t̲r̲i̲n̲g̲_̲t̲o̲_̲c̲h̲a̲r̲a̲c̲t̲e̲r̲s̲(̲S̲,̲ ̲C̲s̲)̲ ̲a̲s̲s̲i̲g̲n̲s̲ ̲C̲s̲ ̲t̲h̲e̲ ̲l̲i̲s̲t̲ ̲o̲f̲ ̲t̲h̲e̲ ̲c̲h̲a̲r̲a̲c̲t̲e̲r̲s̲ ̲o̲f̲ ̲t̲h̲e̲ ̲s̲t̲r̲i̲n̲g̲ ̲S̲ ̲i̲n̲ ̲t̲h̲e̲i̲r̲ ̲o̲r̲d̲e̲r̲,̲ ̲e̲a̲c̲h̲ ̲a̲ ̲s̲t̲r̲i̲n̲g̲ ̲o̲f̲ ̲o̲n̲e̲ ̲c̲h̲a̲r̲a̲c̲t̲e̲r̲,̲ ̲w̲h̲e̲r̲e̲ ̲a̲ ̲c̲h̲a̲r̲a̲c̲t̲e̲r̲ ̲i̲s̲ ̲a̲ ̲U̲n̲i̲c̲o̲d̲e̲ ̲c̲o̲d̲e̲ ̲p̲o̲i̲n̲t̲.̲ ̲S̲o̲ ̲s̲t̲r̲i̲n̲g̲_̲t̲o̲_̲c̲h̲a̲r̲a̲c̲t̲e̲r̲s̲(̲S̲,̲ ̲C̲s̲)̲,̲ ̲s̲t̲r̲i̲n̲g̲_̲c̲o̲n̲c̲a̲t̲(̲C̲s̲?̲,̲ ̲S̲1̲)̲ ̲g̲i̲v̲e̲s̲ ̲S̲1̲ ̲t̲h̲e̲ ̲c̲h̲a̲r̲a̲c̲t̲e̲r̲s̲ ̲o̲f̲ ̲S̲.̲ ̲T̲h̲e̲ ̲e̲m̲p̲t̲y̲ ̲s̲t̲r̲i̲n̲g̲ ̲h̲a̲s̲ ̲t̲h̲e̲ ̲e̲m̲p̲t̲y̲ ̲l̲i̲s̲t̲,̲ ̲a̲n̲d̲ ̲t̲h̲e̲ ̲e̲m̲p̲t̲y̲ ̲l̲i̲s̲t̲ ̲h̲a̲s̲ ̲t̲h̲e̲ ̲c̲h̲a̲r̲a̲c̲t̲e̲r̲s̲ ̲[̲ ̲a̲n̲d̲ ̲]̲.̲ ̲I̲t̲s̲ ̲c̲l̲a̲u̲s̲e̲ ̲i̲s̲ ̲g̲u̲a̲r̲d̲e̲d̲ ̲b̲y̲ ̲s̲t̲r̲i̲n̲g̲(̲S̲?̲)̲ ̲a̲n̲d̲ ̲i̲n̲v̲o̲k̲e̲s̲ ̲t̲h̲e̲ ̲'̲_̲s̲t̲r̲i̲n̲g̲_̲t̲o̲_̲c̲h̲a̲r̲a̲c̲t̲e̲r̲s̲'̲ ̲b̲o̲d̲y̲ ̲k̲e̲r̲n̲e̲l̲,̲ ̲w̲h̲i̲c̲h̲ ̲a̲b̲o̲r̲t̲s̲ ̲w̲h̲e̲r̲e̲ ̲S̲ ̲i̲s̲ ̲n̲o̲t̲ ̲a̲ ̲s̲t̲r̲i̲n̲g̲.̲

5. The paragraph that begins "The complete definitions of", in its list after string_to_term:

string_to_term, s̲t̲r̲i̲n̲g̲_̲t̲o̲_̲c̲h̲a̲r̲a̲c̲t̲e̲r̲s̲,̲ ̲hash

## Two choices, for Udi

1. A character is a Unicode code point, so that the emoji of a person's message is one character where it has one code.  The order @< compares strings by the same codes.
2. The predicate gives characters and not their codes.  A program compares two characters by @<, as `'@' @< C?, C? @< '['` for a capital letter, and needs no second predicate for codes.

## The LaTeX

Item 1:

```
 & \verb|'_string_to_characters'(String?, List(String))| & The characters of a string \\
```

Item 2:

```
\verb|procedure string_to_characters(String?, List(String)).| & The characters of a string \\
```

Item 3:

```
\mypara{Text (\texttt{string\_concat/2}, \texttt{term\_to\_string/2}, \texttt{string\_to\_term/2}, \texttt{string\_to\_characters/2}, \texttt{hash/2})}
```

Item 4:

```
\verb|string_to_characters(S, Cs)| assigns \verb|Cs| the list of the characters of the string \verb|S| in their order, each a string of one character, where a character is a Unicode code point. So \verb|string_to_characters(S, Cs), string_concat(Cs?, S1)| gives \verb|S1| the characters of \verb|S|. The empty string has the empty list, and the empty list has the characters \verb|[| and \verb|]|. Its clause is guarded by \verb|string(S?)| and invokes the \verb|'_string_to_characters'| body kernel, which aborts where \verb|S| is not a string.
```

Item 5:

```
\verb|string_to_term|, \verb|string_to_characters|, \verb|hash|
```
