<body>
  <p>
      <br>
  </p>
  <div align="center">
    <br>
  </div>
  <div align="center"><img moz-do-not-send="true" src="Scheme+io_fichiers/Scheme+.png" title="by Damien MATTEI"
        alt="Scheme+" width="290" height="65"></div>
    <h2 style="text-align: center;"><span style="color: #00cccc;"><i>Enhancing
          Scheme (and Lisp-like) language. </i></span></h2>
    <h2 style=" text-align: center;">Damien Mattei<br>
    </h2>
    <p style="text-align: center;"><i><br>
      </i></p>
    <p style="text-align: center;"><i>"Doubts are such tiny things. A mind with
        no room for doubts must have no room for thoughts either."</i> -<a href="https://www.ics.uci.edu/%7Epattis/"
        target="_blank">R. Patti</a></p>
    <p style="text-align: center;"><br>
    </p>
    <h1 style="text-align: center;"><b><span style="color: #000099;">Scheme+</span></b><b><span
          style="color: #999999;"> <font size="+2">version 23.0 for Guile Scheme<br>
          </font></span></b></h1>
    <p><br>
    </p>
    <p><b>Documentation:</b> the API of Scheme+ for Guile is almost identical to the one of Scheme+ for Racket , see the
    <a href="https://damien-mattei.github.io/Scheme-PLUS-for-Racket/Scheme-PLUS-for-Racket.html" target="_blank">documentation of Scheme+ for Racket</a>.
    The differences with the Racket version are listed in the changes of version 20.2 below (mainly : &lt;- and := only assign , a variable is
    defined with &lt;+ , and the programs are converted by a parser before Guile loads or compiles them).</p>
    <p><b>Other versions:</b> Scheme+ for <a href="https://github.com/damien-mattei/Scheme-PLUS-for-Racket" target="_blank">Racket</a> , for <a href="https://github.com/damien-mattei/Scheme-PLUS-for-Kawa" target="_blank">Kawa</a> , for <a href="https://github.com/damien-mattei/Scheme-PLUS-for-Chicken" target="_blank">CHICKEN</a> , for <a href="https://github.com/damien-mattei/Scheme-PLUS-for-Chez" target="_blank">Chez Scheme</a> , for <a href="https://github.com/damien-mattei/Scheme-PLUS-for-Gambit" target="_blank">Gambit</a> , for <a href="https://github.com/damien-mattei/Scheme-PLUS-for-MIT" target="_blank">MIT Scheme</a> , for <a href="https://github.com/damien-mattei/Scheme-PLUS-for-Loko" target="_blank">Loko Scheme</a> , for <a href="https://github.com/damien-mattei/Scheme-PLUS-for-Gauche" target="_blank">Gauche</a> , for <a href="https://github.com/damien-mattei/Scheme-PLUS-for-Larceny" target="_blank">Larceny</a> , for <a href="https://github.com/damien-mattei/Scheme-PLUS-for-s7" target="_blank">s7</a> , for <a href="https://github.com/damien-mattei/Scheme-PLUS-for-Gerbil" target="_blank">Gerbil</a> , for <a href="https://github.com/damien-mattei/Scheme-PLUS-for-Cyclone" target="_blank">Cyclone</a> , for <a href="https://github.com/damien-mattei/Scheme-PLUS-for-Sagittarius" target="_blank">Sagittarius</a> , for <a href="https://github.com/damien-mattei/Scheme-PLUS-for-Chibi" target="_blank">Chibi</a> , for <a href="https://github.com/damien-mattei/Scheme-PLUS-for-Skint" target="_blank">Skint</a> , for <a href="https://github.com/damien-mattei/Scheme-PLUS-for-Kaappi" target="_blank">Kaappi</a> , for <a href="https://github.com/damien-mattei/Scheme-PLUS-for-IronScheme" target="_blank">IronScheme</a> , for <a href="https://github.com/damien-mattei/Scheme-PLUS-for-Mosh" target="_blank">Mosh</a> , for <a href="https://github.com/damien-mattei/Scheme-PLUS-for-Ypsilon" target="_blank">Ypsilon</a> , for <a href="https://github.com/damien-mattei/Scheme-PLUS-for-TR7" target="_blank">TR7</a> , for <a href="https://github.com/damien-mattei/Scheme-PLUS-for-Scheme48" target="_blank">Scheme48</a> , for <a href="https://github.com/damien-mattei/Scheme-PLUS-for-Foment" target="_blank">Foment</a> and for <a href="https://github.com/damien-mattei/Scheme-PLUS-for-Picrin" target="_blank">Picrin</a>.</p>
    <h2><u>Changes of version 23.0:</u></h2>
<p>The loops for , while and do ... while of Scheme+ are faster with the type annotation : in a region ANNOTATION-ON
the parser translates them into loops whose variables are arguments , as the do of R7RS , instead of variables modified
by an assignment at each turn. The program does not change. The new pragmas <b>LOOPS-OFF</b> and <b>LOOPS-ON</b> stop and
start this translation by region. The conditions and the limits are in <a href="https://damien-mattei.github.io/Scheme-PLUS-for-Racket/Scheme-PLUS-for-Racket.html#%28part._loops-annotation%29" target="_blank">the manual</a>. The same translation
is in Scheme+ for Racket version 23.0.</p>
<p>With the annotation , {a ≠ b} of two numbers of known types is written (not (= a b)) , compiled inline by Guile. The
benchmarks of Scheme+ are in examples/benchmarks.</p>
    <h2><u>Changes of version 22.0:</u></h2>
<p>The new declaration <code>(declare-literal op ...)</code> tells the parser of Scheme+ to leave <code>op</code> as it
is written in the rest of the file : <code>op</code> is no more an infix operator for it , because it belongs to the
syntax of an other macro (in Scheme+ for Racket , the <code>-&gt;</code> of <code>_fun</code> in its FFI). For example a
macro of the program whose syntax has the literal <code>-&gt;</code> : with <code>(declare-literal -&gt;)</code> ,
<code>(arrow -&gt; 5)</code> and <code>{r &lt;+ (arrow -&gt; 5)}</code> are kept as written , instead of being read
<code>(-&gt; arrow 5)</code>. The declaration concerns the guess of the infix expressions in <code>( )</code> and the
two parsers (Pratt and the old one) , also when the first element of the form is a procedure or a macro of the file ;
<code>{a -&gt; b}</code> stays <code>(-&gt; a b)</code> (the simple rule of SRFI 105) ; it holds only in the file where
it is written. The test <code>tests/test-declare-literal+.scm</code> (33 checks). The version 22.0 is the one of the five versions of
Scheme+ (Racket , Guile , Kawa , CHICKEN , Chez Scheme) , at the same level for <code>declare-literal</code>.</p>
    <h2><u>Changes of version 21.0.1:</u></h2>
<p>The readers of SRFI 105 and SRFI 110 read the characters of a port in a fixed order (let* in process-char , the
character read before the rest in read-until-delim of SRFI 105 , and in read-digits , read-symbol-elements and
accumulate-ichar of SRFI 110) : the order of evaluation of the arguments of a call and of the inits of a let is not
specified in Scheme ; the results are the same with Guile. The example of back propagation version 3
(examples/exo_retropropagationNhidden_layers_matrix_v3_by_vectors4guile+.scm , with the module (matrix-by-vectors+)) ,
translated from the version 3 of Scheme+ for Racket : no GOOPS , the overloading of Scheme+ only , a record built with
keywords , a fixed seed. The links to the other versions of Scheme+ (Racket , Kawa , CHICKEN , Chez Scheme).</p>
    <h2><u>Changes of version 21.0:</u></h2>
<p>The version number is now the one of Scheme+ for Racket : the code is at the same level (the support of RacketScript , in Racket 21.0 , concerns only Racket). In the back propagation examples the values have the declared types (the reals are written 1.0 , 0.0 , 10.0) and the headers give the ways to run them.</p>
    <h2><u>Changes of version 20.6:</u></h2>
<p>The module (Scheme+ for_next_step) is renamed (Scheme+ for-next-step) , as in Scheme+ for Racket version 20.3 , the usual naming of the files. make-array-2d and display-array-2d (Scheme+ array) use the for of Scheme+ instead of the deprecated for-basic.</p>
    <h2><u>Changes of version 20.5:</u></h2>
<p>Datum comments in a list : #;#; now comments two datums and #;#;#; three , as in Racket : (list 1 #;#;2 3 4) is (1 4) , it was (1 3 4) (the readers of SRFI 105 and SRFI 110 , as in SRFI 105 for Racket version 17.3 and SRFI 110 for Racket version 3.4). A #; at the top level of the file was already dropped by the parser. Tests : section 48 of tests/test-curly-infix+.scm.</p>
    <h2><u>Changes of version 20.4:</u></h2>
<p>The back propagation neural network example (examples/exo_retropropagationNhidden_layers_matrix_v2_by_vectors4guile+.scm) : the index of the weights update is written with parenthesis in the square brackets , M_i_o[j (i + 1)] (the parser gives the same code as with M_i_o[j {i + 1}]).</p>
    <h2><u>Changes of version 20.3:</u></h2>
<p>The type annotation of the parser is written in Scheme+ (curly infix) , as in Scheme+ for Racket : its source SRFI-105/bootstrapping/annot+.scm (translated from the one of SRFI 105 for Racket) is converted by the parser of Guile into SRFI-105/annot+.scm (bootstrapping : make , then make install in SRFI-105/bootstrapping/ ; the module generated is the same as the one of version 20.2).</p>
<p>The documentation of this page is updated to version 20.2 and refers to the documentation of Scheme+ for Racket (the API is almost identical) ; the references to the old HTML pages are removed.</p>
    <h2><u>Changes of version 20.2:</u></h2>
<p>Scheme+ for Guile is updated to the level of <a href="https://github.com/damien-mattei/Scheme-PLUS-for-Racket" target="_blank">Scheme+ for Racket</a> version 20.2 (the version number is now the one of Racket) : the modules of Scheme+ are translated from the Racket version , with the same features : infix with operator precedence (Pratt parser) , chained comparisons that evaluate a middle operand once ({0 &lt; f(x) &lt;= 3}) , superscripts , postfix , square brackets and slices , def with return , overloading , type annotation and inference (ANNOTATION-ON) , pragmas CARE-OF-QUOTES-ON / CARE-OF-QUOTES-OFF.</p>
<p><b>The programs are converted by the parser curly-infix2prefix4guile.scm</b> , then loaded or compiled by Guile (Guile has no reader that a module can replace , as #lang reader SRFI-105 in Racket) :</p>
<pre>
guile -L &lt;directory of Scheme+ for Guile&gt; -e main -s curly-infix2prefix4guile.scm program+.scm &gt; program.scm
guile -L &lt;directory of Scheme+ for Guile&gt; program.scm
</pre>
<p>The parser gives the same code as the parser of Racket (curly-infix2prefix4racket.rkt) , checked on 44 programs of Scheme+ , with the differences of Guile below.</p>
<p><b>Differences with Scheme+ for Racket:</b></p>
<ul>
<li><b>&lt;- and := only assign</b> (set!) , they never define a variable : a variable is defined with <b>&lt;+</b> (or define , declare). In Racket := and &lt;- define a name not yet bound. The parser writes a warning on stderr for an assignment to a name defined nowhere in the program.</li>
<li><b>The type annotation</b> infers the types , resolves the overloads , the square brackets and the assignments of vectors at conversion time (2 to 5 times faster on the benchmarks) , but writes the generic operations of Guile (+ , * , &lt; ...) instead of fl+ , fx* ... : in Guile the operations of (rnrs arithmetic flonums) and (rnrs arithmetic fixnums) check their arguments and are not compiled inline , the annotated code was 5 to 11 times slower with them.</li>
<li>In a region ANNOTATION-ON the parser translates also the loops for , while and do ... while of Scheme+ into loops with arguments , as the do of R7RS , as in Racket ; the pragma <b>LOOPS-OFF</b> stops it , by region as ANNOTATION-OFF , <b>LOOPS-ON</b> starts it again : see <a href="https://damien-mattei.github.io/Scheme-PLUS-for-Racket/Scheme-PLUS-for-Racket.html#%28part._loops-annotation%29" target="_blank">the manual</a>.</li>
<li>The procedures known by the infix parser (a procedure is not an operand) are those of the module (guile) , not those of racket/base : for example string-split is a procedure in Guile.</li>
<li>The overloaded operator gets its original from the current binding of its name , or from a Guile module given by its name : (overload-procedure first (srfi srfi-1) vector-first (vector?)).</li>
<li>No source locations (the converted file is a new file) , no exact complex numbers in Guile (0+2i is read 0.0+2.0i).</li>
<li>A datum comment #;(...) at the top level of a file is removed by the parser.</li>
</ul>
<p><b>The overloading</b> keeps the mechanism of the previous versions for Guile (the overloaded operator is a closure that keeps the original one) with the interface of Racket : overload-operator (1 predicate : n-ary , 2 predicates : binary) , overload-unary-operator , overload-procedure , overload-square-brackets , with the optional list of the return types. The names of the previous versions are kept.</p>
<p><b>Sweet-expressions (SRFI 110):</b> a program can be written with the indentation instead of the parenthesis , as with <a href="https://github.com/damien-mattei/Scheme-PLUS-for-Racket/tree/main/SRFI-110" target="_blank">SRFI 110 for Racket</a> (its reader is translated for Guile : SRFI-110/kernel.scm) , with the curly infix and all of Scheme+. It is converted by the parser sweet-infix2prefix4guile.scm :</p>
<pre>
guile -L &lt;directory of Scheme+ for Guile&gt; -e main -s sweet-infix2prefix4guile.scm program-sweet+.scm &gt; program.scm
</pre>
<p>Example (examples/example-sweet+.scm) :</p>
<pre>
use-modules (Scheme+)

define (fib n)
  if {n &lt; 2}
    n
    {fib{n - 1} + fib{n - 2}}

display fib(25)
</pre>
<p>is <code>(use-modules (Scheme+)) (define (fib n) (if (&lt; n 2) n (+ (fib (- n 1)) (fib (- n 2))))) (display (fib 25))</code>. An empty line ends an expression. As specified by SRFI 110 , a directive written alone at the beginning of a line changes the reading from the next datum : <code>#!curly-infix</code> reads the rest of the file with the rules of SRFI 105 , <code>#!sweet</code> goes back to the sweet-expressions , <code>#!no-sweet</code> reads with the read of Guile. A file written with parenthesis gives the same forms as with curly-infix2prefix4guile.scm , except two forms glued without a space : in sweet-expressions <code>(display x)(newline)</code> is the call <code>((display x) newline)</code>. The parser gives the same code as the one of SRFI 110 for Racket , checked on 9 programs. The Makefile of examples/ converts the files named *-sweet+.scm with this parser , the other ones with curly-infix2prefix4guile.scm.</p>
<p><b>After an update of Scheme+ , remove the compiled files of Guile</b> (rm -rf ~/.cache/guile) : Guile does not recompile a module when a module it imports has changed.</p>
<p><b>Tests:</b> tests/run-tests.sh (759 checks , the tests of Scheme+ for Racket and of SRFI 110 for Racket written with SRFI 64 , and the test suite of the sweet-expression reader of the <a href="https://sourceforge.net/p/readable/code" target="_blank">Readable project</a> : the 456 tests pass in the strict SRFI 105 mode).</p>
<br>
    <h2><u>1. Scheme+ at a glance:&nbsp;</u></h2>
    <p><b>Scheme+ is an extension of the syntax of the <a href="https://en.wikipedia.org/wiki/Scheme_%28programming_language%29"
          target="_blank">Scheme</a> language.</b><br>
    </p>
	<p><b>Scheme+ is to Scheme what a concept-car is to
	automobile.Scheme+ is a concept-language.It is ideally what
	should be a modern Scheme.</b>
	</p>
    <p><b>Scheme+ makes it easy the assignment of Scheme objects </b><b>in
        infix </b><b>(works also in prefix) </b><b>notation </b><b>with a few
        new operators&nbsp;</b><b> </b><b><b><b>← (or&nbsp;</b></b>
  &lt;-), [ ],</b><b><font
          size="+2">⥆ </font>(or &lt;+) . </b><br>
    </p>
	<p><b>The idea of Scheme+ first come to my mind when comparing the
  assignation syntax used in Clojure with Scheme and Lisp, and later
  the easyness of creating and assigning variables in Python
  completely convince me that the Scheme system have to be enhanced.</b><br>
    </p>
    <p>The <b>idea</b> of <b>Scheme+</b> is also came from this : <b>
	<i>"Why is it
          so boring to define variables in Scheme with the traditionnal set of
          LET,LET*,LETREC,LET-VALUES special forms?"</i></b> and <b><i>"Is it
          possible to use a single mechanism for assignment in Scheme?"</i></b></p>
    <p>It comes also from the ascertainment that <i><b>"A computer language is
          created by ONE man, later, a community only bring a library to the
          language without self-questioning any more on the fundations of
          language itself."</b></i></p>
    <p><i><b><br>
        </b></i></p>
    <p><i>Scheme+</i> brings syntax to classic <i>Scheme</i> language like
      those:</p>
    <p><br>
    </p>
    <p style="margin-left: 40px;"><b>{x &lt;- y} </b>infix assignment of the
      value of y to the variable x.</p>
    <div style="margin-left: 40px;"> </div>
    <p style="margin-left: 40px;">The same thing with a new symbol
      ←&nbsp; :&nbsp; (unicode 2190 in hexadecimal that can be enter under Linux
      with Ctrl-Shift u 2190 Enter or Space bar)</p>
    <p style="margin-left: 40px;"><b>{x ← y}</b></p>
	<p style="margin-left: 40px;"><b>With operator precedence: {xp <-
  {x - v * t} / (sqrt {1 - v ** 2 / c ** 2})}</b></p>
  <p style="margin-left: 40px;"><b> {M_i_o[j {i + 1}]  <-  M_i_o[j
  {i + 1}] + η * z_input[i] * მzⳆმz̃(z_output[j] z̃_output[j]) * ᐁ_i_o[j]}</b></p>
   <div style="margin-left: 40px;"> </div>
   <div style="margin-left: 40px;"> </div>
	<div style="margin-left: 40px;"> This documentation is sometimes outdated as Scheme+ is updated
	  , the last versions of Scheme+ allow infix operator precedence using the classic parenthesis ( ) .</div>
	<div style="margin-left: 40px;"> example: {3 * (3 + 2) + 2} gives the result 17 but beware that now we can no longer write {x <- (cons + arg-list)} but instead (define op+ +) , {x <- (cons op+ arg-list)} , this makes Scheme+ a bit less compatible with Scheme than the previous versions were.</div>
	
<p style="margin-left: 40px;">Assignment from right to left : <b>{y ← 7}</b></p>
<p style="margin-left: 40px;">Assignment from left to right :
  <b>{7 → y}</b></p>
<p><font size="+3">⥆</font>&nbsp; or &lt;+ : Define and assign a
new variable in the current environment ,example : <font
size="+2">{v ⥆ 7}</font></p>
<p style="margin-left: 40px;">
<meta http-equiv="content-type" content="text/html; charset=UTF-8">
</p>
<p style="margin-left: 40px;">(unicode 2946 , on <a
href="https://apple.stackexchange.com/questions/183045/how-can-i-type-unicode-characters-without-using-the-mouse"
moz-do-not-send="true">Mac OS use </a>
<meta http-equiv="content-type" content="text/html; charset=UTF-8">
<a
href="https://apple.stackexchange.com/questions/183045/how-can-i-type-unicode-characters-without-using-the-mouse"
moz-do-not-send="true">CTRL+CMD+space to bring up the characters
popover, </a>
<meta http-equiv="content-type" content="text/html; charset=UTF-8">
<a
href="https://apple.stackexchange.com/questions/183045/how-can-i-type-unicode-characters-without-using-the-mouse"
moz-do-not-send="true">then type in u+unicode  (ex: u+2946) and hit Enter to
get it</a>)<br>
<br>
</p>
<p style="margin-left: 40px;"><b>{T[k]} </b>return value of vector or array
      T indexed by k.</p>
    <div style="margin-left: 40px;"> </div>
    <p style="margin-left: 40px;"><b>{T</b><b>[k] &lt;- x} </b>infix assignment
      of <b>T</b><b>[k] </b>with x.</p>
    <div style="margin-left: 40px;"> </div>
    <p style="margin-left: 40px;"><b>{T</b><b>[k] &lt;- </b><b><b>T</b><b>[{k +
          1}]</b>} </b>in infix or the same with a little part of classic
      prefix Scheme:&nbsp; <b>{T</b><b>[k] &lt;- </b><b><b>T</b><b>[(+ k 1)]</b>}
        <br>
      </b></p>
    <div style="margin-left: 40px;"> </div>
    <p style="margin-left: 40px;">the same with multi dimensional arrays or
      matrix: <br>
      <b><b>{</b>T</b><b>[m n]} </b>return the value of the multi dimension
      array T indexed by m and n</p>
    <div style="margin-left: 40px;"> </div>
    <p style="margin-left: 40px;"><b><b>{</b>T</b><b>[m n] &lt;- </b><b><b>T</b><b>[m {n + 1}]</b>}</b></p>
    <p style="margin-left: 40px;"><br>
      <b><b>{</b>T</b><b>[m n] ← </b><b><b>T</b><b>[m {n +
  1}]</b>}</b></p>
  <p style="margin-left: 40px;"><b>compatible with strings:</b></p>
    <p style="margin-left: 40px;"><b>{str &lt;+ (string-copy "hello")}<br>
      </b></p>
    <p style="margin-left: 40px;"><b>"hello"<br>
      </b></p>
    <p style="margin-left: 40px;"><b>{str[4]}<br>
      </b></p>
    <p style="margin-left: 40px;"><b>#\o<br>
      </b></p>
    <p style="margin-left: 40px;"><b>{str[4] &lt;- #\a}<br>
      </b></p>
    <p style="margin-left: 40px;"><b>#\a<br>
      </b></p>
    <p style="margin-left: 40px;"><b>str<br>
      </b></p>
    <p style="margin-left: 40px;"><b>"hella"</b></p>
	<p style="margin-left: 40px;"><b><br>
	<p style="margin-left: 40px;"><b>Slicing for vectors and strings as in Python: </b></p>
	<p style="margin-left: 40px;"><b>{s[2 * 3 - 4 : 2 * 3 + 1 : 2 * 4 - 6] <- "0000"}</b></p>
 <p style="margin-left: 40px;"><b>"ab0d0f0h"</b></p>
    <p style="margin-left: 40px;"><b><br>
      </b></p>
    <p style="margin-left: 40px;"><b>with function definition:<br>
      </b></p>
  <p style="margin-left: 40px;"><b>(declare fact)<br>
{fact &lt;- (lambda (n) (if {n &lt;&gt; 0} {n * (fact {n - 1})}
1))}<br>
</b></p>
<p style="margin-left: 40px;"><b>or just:<br>
</b></p>
<p style="margin-left: 40px;"><font size="+1"><b>{fact ⥆ (λ (n) (if
{n &lt;&gt; 0} {n * (fact {n - 1})} 1))}</b></font></p>
<p style="margin-left: 40px;"><b>{fact(8)}<br>
40320<br>
</b></p>
    <div style="margin-left: 40px;"> </div>
    <p style="margin-left: 40px;"> no more need of <strike>LET,LET*,LETREC,LET-VALUES</strike>,...
      </p>
    <div style="margin-left: 40px;"> </div>
    <p style="margin-left: 40px;"><b>←</b><b> is an n-arity operator,
        example :</b></p>
    <p style="margin-left: 40px;">(declare x y z t)<br>
      {x ← y ← z ← t ← 7}<br>
      &nbsp;7<br>
      &nbsp;(list x y z t)<br>
      &nbsp;(7 7 7 7)</p>
    <p style="margin-left: 40px;">Another example which build an
      identity matrix:</p>
    <p style="margin-left: 40px;">&nbsp;(declare I)<br>
      &nbsp;{I ← (make-array 0 4 4)}<br>
      &nbsp; #2((0 0 0 0)<br>
      &nbsp;&nbsp; &nbsp; &nbsp;&nbsp; (0 0 0 0)<br>
      &nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp; (0 0 0 0)<br>
      &nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp; (0 0 0 0))<br>
      &nbsp;&nbsp;&nbsp; <br>
      &nbsp; {I[0 0] ← I[1 1] ← I[2 2] ← I[3 3] ← 1}<br>
      &nbsp; 1<br>
      &nbsp;&nbsp;&nbsp; <br>
      &nbsp;&nbsp; I<br>
      &nbsp;&nbsp; #2((1 0 0 0)<br>
      &nbsp;&nbsp;&nbsp; &nbsp; &nbsp;&nbsp; (0 1 0 0)<br>
      &nbsp;&nbsp;&nbsp; &nbsp; &nbsp;&nbsp; (0 0 1 0)<br>
      &nbsp;&nbsp;&nbsp; &nbsp; &nbsp;&nbsp; (0 0 0 1))<br>
      <br>
      </p>
    <p style="margin-left: 40px;"><br>
      defining new functions with <b>def </b>instead of the classic define we
      can now use <b>return</b> to escape immediately from the current level of recursive call and <b>return-rec</b> to escape from the full stack of recursive calls:<br>
    </p>
    <div style="margin-left: 40px;"> </div>
    <p style="margin-left: 40px;"><b>(return)</b><br>
    </p>
    <div style="margin-left: 40px;"> </div>
    <p style="margin-left: 40px;">or returning the value v: </p>
    <div style="margin-left: 40px;"> <b>(return </b>v<b>)</b></div>
    <p style="text-align: left;"><b> <br>
      </b></p>
      <p style="margin-left: 40px;">The &lt;+ operator works also for
      defining multiple values :<br>
    </p>
    <p style="margin-left: 40px;">{(a b c) &lt;+ (values 7 8 9)}<br>
      7<br>
      8<br>
      9<br>
      (list a b c)<br>
      '(7 8 9)<br>
    </p>
    <p style="margin-left: 40px;">{(x y z) &lt;+ (u v w) &lt;+ (a b
      c)&nbsp; &lt;+ (values 2 4 5)}<br>
      2<br>
      4<br>
      5<br>
      (list x y z u v w a b c)<br>
      '(2 4 5 2 4 5 2 4 5)<br>
    </p>
    <p style="margin-left: 40px;">We can also assign multiple values on
      the fly:<br>
    </p>
    <p style="margin-left: 40px;">(declare x y z)<br>
      {(x y z) &lt;v (values 2 4 5)}<br>
      2<br>
      4<br>
      5<br>
      (list x y z)<br>
      '(2 4 5)<br>
      (declare u v w)<br>
      {(x y z) &lt;v (u v w) &lt;v (values 2 4 5)}<br>
      2<br>
      4<br>
      5<br>
      (list x y z u v w)<br>
      '(2 4 5 2 4 5)<br>
    </p>
    <p>Here is an example of the previous features:  </p>

{% highlight scheme %}
```scheme

(use-modules (Scheme+))

(declare L-init t-init ls dyna cpt)

{L-init <- '(1 3 4 16 17 24 45 64 197 256 275 323 540 723 889 915 1040 1041 1093 1099 1111 1284 1344 1520 2027 2500 2734 3000 3267 3610 4285 5027)}
{t-init <- 35267}
{ls <- (length L-init)}
{dyna <- (make-array 0 {ls + 1} {t-init + 1})}

(define (one-two b)
  (if b 1 2))

{cpt <- 0}


(def (subset-sum-dynamic L t)

  (declare ls dyn c R s) ;; declare multiple variables

  {ls <- (length L)}
  {dyn <- dyna[ls t]} ;; dyna is a toplevel defined array

  ;; dyna[ls t] means : 0: unknown solution, 1: solution found, 2: no solution

  (if {dyn <> 0} ;; IF or WHEN : it is the same thing here (only one statement)
      (return (one? dyn)))

  (when (null? L)
    {dyna[ls t] <- 2}
    (return #f))

  {c <- (first L)}

  (when {c = t}  ;; c is the solution
    {dyna[ls t] <- 1}
    (return #t))

  {R <- (rest L)} ;; continue searching a solution in the rest

  (if {c > t}  ;; c is to big to be a solution
    {s <- (subset-sum-dynamic R t)}
    ;; c is part of the solution or c is not part of solution
    {s <- (subset-sum-dynamic R {t - c}) or (subset-sum-dynamic R t)})

  {dyna[ls t] <- (one-two s)}
  s) ;; return boolean value


```
{% endhighlight %}

<pre>
(subset-sum-dynamic  L-init t-init)
#t
<br>
</pre>
<p style="margin-left: 40px;">Operator and function overloading:<br>
A possibility of defining overloaded functions or operators (just add
'operator) is given with this syntax:<br>
</p>
<pre>

<br>

<br>
(define-overload-existing-n-arity-operator +)<br>
(define (add-n-lists . vn-lst) (implementation-add-n-lists
vn-lst))<br>

(define (implementation-add-n-lists vn-lst)
  {map-args <+ (cons + vn-lst)}
  (apply map map-args))
  
  
(overload-existing-n-arity-operator + add-n-lists (list? list?))

{'(1 2 3) + '(4 5 6) + '(7 8 9)}<br>
(12 15 18)<br>
<br>
(define-overload-existing-operator *)<br>
(define (mult-num-list k v) (map (λ (x) (* k x)) v))<br>
(overload-existing-operator * mult-num-list (number? list?))<br>

{3 * '(1 2 3) + '(4 5 6) + '(7 8 9)}<br>
(14 19 24)<br>

</pre>


<br>
Note that when a function that overload an operator has more than 2 args (f a1 a2 a3 ...) and only (f a1 a2) is defined
we do: (f a1 (f a2 a3 ...)) for operators.<br>
A complete set of new procedures and macros: 
<pre>
define-overload-procedure
overload-procedure

 define-overload-existing-procedure
overload-existing-procedure
	 
 define-overload-operator
overload-operator
	 
 define-overload-existing-operator
 overload-existing-operator
	 
 define-overload-n-arity-operator
 overload-n-arity-operator
	 
 define-overload-existing-n-arity-operator
 overload-existing-n-arity-operator
	 
 overload-square-brackets
</pre> allow overloading of both
functions and operators. Those macros call procedures written
recursively  or imperatively with hast tables depending of scheme
implementation because all predicate must be test to find the matching
procedure as Scheme is not a typed language.<br> 
<br>
<br>
<p>
  Warnings about code highlighting tag due to bugs in Github Markdown
  system:<br>
  <br>
  -if you read this page on github.com the code examples display
  encapsuled between tags 'highlight scheme' and 'endhighlight'
  composed also with {} and % characters.<br>
  <br>
  Those weirds Markdown and tags should not be displayed and are not part of Scheme+ examples.<br>
    </p>

<br>
<br>

  <p>Another example with Guile Scheme in the REPL (Read Eval Print Loop):</p>
    <p> </p>
    <p style="margin: 0.0px 0.0px 0.0px 0.0px; background-color:
      #990033"><font style="font: 18.0px Menlo; font-variant-ligatures:
        no-common-ligatures" size="5" face="Menlo">mattei@MBP-Touch-Bar ~ % cd
        Dropbox/git/Scheme-PLUS-for-Guile</font></p>
    <p style="margin: 0.0px 0.0px 0.0px 0.0px; background-color:
      #990033"><font style="font: 18.0px Menlo; font-variant-ligatures:
        no-common-ligatures" size="5" face="Menlo">mattei@MBP-Touch-Bar
        Scheme-PLUS-for-Guile % guile</font></p>
    <p style="margin: 0.0px 0.0px 0.0px 0.0px; background-color:
      #990033"><font style="font: 18.0px Menlo; font-variant-ligatures:
        no-common-ligatures" size="5" face="Menlo">GNU Guile 3.0.7</font></p>
    <p style="margin: 0.0px 0.0px 0.0px 0.0px; background-color:
      #990033"><font style="font: 18.0px Menlo; font-variant-ligatures:
        no-common-ligatures" size="5" face="Menlo">Copyright (C) 1995-2021 Free
        Software Foundation, Inc.</font></p>
    <p style="margin: 0.0px 0.0px 0.0px 0.0px; background-color:
      #990033"><font style="font: 18.0px Menlo; font-variant-ligatures:
        no-common-ligatures" size="5" face="Menlo">scheme@(guile-user)&gt;
        </font></p>
    <p style="margin: 0.0px 0.0px 0.0px 0.0px; background-color:
      #990033"><font style="font: 18.0px Menlo; font-variant-ligatures:
        no-common-ligatures" size="5" face="Menlo">;;; note: source file
        ./Scheme+.scm</font></p>
    <p style="margin: 0.0px 0.0px 0.0px 0.0px; background-color:
      #990033"><font style="font: 18.0px Menlo; font-variant-ligatures:
        no-common-ligatures" size="5" face="Menlo">;;; <span class="Apple-converted-space">&nbsp;
          &nbsp; &nbsp; </span>newer than compiled<span class="Apple-converted-space">
          <br>
        </span></font></p>
    <p style="margin: 0.0px 0.0px 0.0px 0.0px; background-color:
      #990033"><font style="font: 18.0px Menlo; font-variant-ligatures:
        no-common-ligatures" size="5" face="Menlo">;;; compiling ./Scheme+.scm</font></p>
    <p style="margin: 0.0px 0.0px 0.0px 0.0px; background-color:
      #990033"><font style="font: 18.0px Menlo; font-variant-ligatures:
        no-common-ligatures" size="5" face="Menlo">;;; compiled<span class="Apple-converted-space">&nbsp;</span></font></p>
    <p style="margin: 0.0px 0.0px 0.0px 0.0px; background-color:
      #990033"><font style="font: 18.0px Menlo; font-variant-ligatures:
        no-common-ligatures" size="5" face="Menlo">scheme@(guile-user)&gt;
        (declare L)</font></p>
    <p style="margin: 0.0px 0.0px 0.0px 0.0px; background-color:
      #990033"><font style="font: 18.0px Menlo; font-variant-ligatures:
        no-common-ligatures" size="5" face="Menlo">scheme@(guile-user)&gt; {L
        &lt;- '(1 2 3 4)}</font></p>
    <p style="margin: 0.0px 0.0px 0.0px 0.0px; background-color:
      #990033"><font style="font: 18.0px Menlo; font-variant-ligatures:
        no-common-ligatures" size="5" face="Menlo">$1 = (1 2 3 4)</font></p>
    <p style="margin: 0.0px 0.0px 0.0px 0.0px; background-color:
      #990033"><font style="font: 18.0px Menlo; font-variant-ligatures:
        no-common-ligatures" size="5" face="Menlo">scheme@(guile-user)&gt; L</font></p>
    <p style="margin: 0.0px 0.0px 0.0px 0.0px; background-color:
      #990033"><font style="font: 18.0px Menlo; font-variant-ligatures:
        no-common-ligatures" size="5" face="Menlo">$2 = (1 2 3 4)</font></p>
    <p style="margin: 0.0px 0.0px 0.0px 0.0px; background-color:
      #990033"><font style="font: 18.0px Menlo; font-variant-ligatures:
        no-common-ligatures" size="5" face="Menlo">scheme@(guile-user)&gt; {L
        &lt;- (list 1 2 3 4 5)}</font></p>
    <p style="margin: 0.0px 0.0px 0.0px 0.0px; background-color:
      #990033"><font style="font: 18.0px Menlo; font-variant-ligatures:
        no-common-ligatures" size="5" face="Menlo">$3 = (1 2 3 4 5)</font></p>
    <br>
<p>Hash Tables support :</p>
    <pre>
(use-modules (srfi srfi-69))  ;; support for SRFI 69 <meta http-equiv="content-type"
content="text/html; charset=utf-8">Basic hash tables

{my-hash-tbl &lt;+ (make-hash-table)} ;; add an object in the current environment, here a hash table
(hash-table? my-hash-tbl)
#t
<br>{my-hash-tbl["three"] &lt;- 3}
3<br><br>{my-hash-tbl["three"]}
3

</pre>
<br>
<br>
Programs are parsed by curly-infix2prefix4guile.scm (infix with operator precedence , square brackets , type annotation ...) :
<br>
<pre>

guile -L &lt;directory of Scheme+ for Guile&gt; -e main -s curly-infix2prefix4guile.scm your_scheme_file_in_scheme+.scm &gt; your_scheme_file_in_scheme.scm

</pre>
Short infix expressions also work at the REPL with the curly infix reader of Guile (#!curly-infix , or (read-enable 'curly-infix) in your guile init file) and the macros of Scheme+ , without the type annotation.
<br>

![Scheme+ schema](schema-scheme+.jpg "Scheme+ schema")

<p>for the rest read the documentation below and the online examples.</p>
    <br>
    <h2>2.<u>Download Scheme+:</u></h2>
    <p>The source code of the <b>Scheme+</b>,  for <a href="https://www.gnu.org/software/guile/"
        target="_blank">Guile implementation of Scheme</a> can be retrieved
      here: </p>
    <p><br>
    </p>
<h3 style="    text-align: center;">&gt;&gt;&gt;&nbsp;&nbsp; <a href="https://github.com/damien-mattei/Scheme-PLUS-for-Guile/zipball/main"
        target="_blank">Download Scheme+ as .zip</a>&nbsp;&nbsp; &lt;&lt;&lt;<br>
			</h3>
<p><br>
<h3 style="    text-align: center;">&gt;&gt;&gt;&nbsp;&nbsp; <a href="https://github.com/damien-mattei/Scheme-PLUS-for-Guile/tarball/main"
        target="_blank">Download Scheme+ as .tar.gz</a>&nbsp;&nbsp; &lt;&lt;&lt;<br>
		</h3>
<p><br>
    </p>
    <h3 style="    text-align: center;">&gt;&gt;&gt;&nbsp;&nbsp; <a href="https://github.com/damien-mattei/Scheme-PLUS-for-Guile"
        target="_blank">https://github.com/damien-mattei/Scheme-PLUS-for-Guile
        --&gt; Code --&gt; Download ZIP</a>&nbsp;&nbsp; &lt;&lt;&lt;<br>
    </h3>
    <p><br>
    </p>
    <p>Including : (but not mandatory to use Scheme+)</p>
    <p style="margin-left: 40px;">The growable vector module class in the file
      Scheme+/growable-vector.scm.</p>
    <div style="margin-left: 40px;"> </div>
    <p style="margin-left: 40px;">The enhanced set of LET special forms in the
      file deprecated/let.scm.</p>
    <div style="margin-left: 40px;"> </div>
    <p style="margin-left: 40px;">Many of the examples of this web page are in
      the source file examples/SssDyna+.scm. </p>
    <p style="margin-left: 40px;">The .guile configuration file i use with Scheme+.</p>
    <h2><br>
    </h2>
    <h2>3<u>.Requirements:</u><br>
    </h2>
    <p><br>
    </p>
    <p>Scheme+ needs a Scheme interpreter and will be adapted and released for
      many Scheme (Guile,Racket,...), download Scheme Guile:<br>
    </p>
    <a href="https://www.gnu.org/software/guile/"  target="_blank"><img moz-do-not-send="true" src="Scheme+io_fichiers/guile-logo.png"
        title="Guile Scheme" alt="Guile Scheme web site" width="156" height="76"
        border="0"></a><br>
    <br>
    <p>This version needs Guile Scheme version 3. Version 23.0 has been developed and tested with Guile 3.0.9 under <b>Linux</b>
      (the previous versions with Guile 3.0.7 on <b>Mac</b><font color="#9999ff"><b> </b><b>OS</b></font>
      and Guile 3.0.1 under <b>Linux</b>).<br>
      <br>
      <br>
    </p>
    <p>The programs of Scheme+ are converted by the parser (see the changes of version 20.2). For the REPL Guile offers infix notation that can be activated this way: for curly
      infix notation put in your <b>.guile </b>file :<b> (read-enable
        'curly-infix)</b><br>
    </p>
    Only the growable vector module and the programs that use it need the <b>OOP option (Object Oriented
      Programming)</b> of Guile<br>
    <br>
    Also Guile can be more easy to use with history on command line, completion,
    as example here is my <b>.guile </b>init file:<br>
    <br>
    <!-- HTML generated using hilite.me -->
    <div style="background: #111111;
      overflow:auto;width:auto;border:solid gray;border-width:.1em .1em      .1em .8em;padding:.2em .6em;">
      <pre style="margin: 0; line-height: 125%"><span style="color: #008800; font-style: italic; background-color: #0f140f">;; Guile config file</span>

<span style="color: #008800; font-style: italic; background-color: #0f140f">;; history</span>
<span style="color: #ffffff">(</span><span style="color: #ff0086; font-weight: bold">use-modules</span> <span
style="color: #ffffff">(</span><span style="color: #ff0086; font-weight: bold">ice-9</span> <span
style="color: #fb660a">readline</span><span style="color: #ffffff">)</span>
         <span style="color: #ffffff">(</span><span style="color: #ff0086; font-weight: bold">ice-9</span> <span
style="color: #fb660a">history</span><span style="color: #ffffff">)</span>
         <span style="color: #ffffff">(</span><span style="color: #ff0086; font-weight: bold">srfi</span> <span
style="color: #fb660a">srfi-43</span><span style="color: #ffffff">)</span> <span
style="color: #008800; font-style: italic; background-color: #0f140f">;; vector</span>
         <span style="color: #008800; font-style: italic; background-color: #0f140f">;; guile object oriented programming system</span>
         <span style="color: #ffffff">(</span><span style="color: #ff0086; font-weight: bold">oop</span> <span
style="color: #fb660a">goops</span><span style="color: #ffffff">)</span>
         <span style="color: #ffffff">(</span><span style="color: #ff0086; font-weight: bold">oop</span> <span
style="color: #fb660a">goops</span> <span style="color: #fb660a">describe</span><span
style="color: #ffffff">))</span>
        
<span style="color: #ffffff">(</span><span style="color: #ff0086; font-weight: bold">activate-readline</span><span
style="color: #ffffff">)</span>
<span style="color: #008800; font-style: italic; background-color: #0f140f">;;(disable-value-history!)</span>

<span style="color: #008800; font-style: italic; background-color: #0f140f">;; curly infix as in srfi-105</span>
<span style="color: #ffffff">(</span><span style="color: #ff0086; font-weight: bold">read-enable</span> <span
style="color: #0086d2">'curly-infix</span><span style="color: #ffffff">)</span>

<span style="color: #008800; font-style: italic; background-color: #0f140f">;; set current path in load path</span>
<span style="color: #ffffff">(</span><span style="color: #fb660a; font-weight: bold">set! </span><span
style="color: #fb660a">%load-path</span> <span style="color: #ffffff">(reverse (cons </span><span
style="color: #0086d2">"."</span> <span style="color: #ffffff">(reverse </span><span
style="color: #fb660a">%load-path</span><span style="color: #ffffff">))))</span>
<span style="color: #008800; font-style: italic; background-color: #0f140f">;; other solution is to put this in shell:</span>
<span style="color: #008800; font-style: italic; background-color: #0f140f">;; export GUILE_LOAD_PATH="...:."</span>
</pre> </div>
    <p> </p>
    <br>
    <p>This .guile file is included in the Scheme+ repository.</p>
    <p><br>
    </p>
    <h2><br>
    </h2>
    <h2>4.<u>Author and license:</u></h2>
    <p><b>Damien Mattei </b>; <b>Scheme+</b> : Copyright 2021 <b>Damien
        Mattei </b>under <a href="https://www.gnu.org/licenses/gpl-3.0.txt" target="_blank">GNU GENERAL PUBLIC LICENSE Version 3</a></p>
    <p>Nice - France (commune de Carros) </p>
    <p> contact : <a href="https://annuaire.univ-cotedazur.fr/" target="_blank">directory
        e-mail<br>
      </a></p>
    <p>Guagno - Island of Corsica
    </p>
    <br>
    <p>To subit an issue, a bug or something else related with the Scheme+ code
      use the <a href="https://github.com/damien-mattei/Scheme-PLUS-for-Guile/issues"
        target="_blank">Github issues system</a>.<br>
    </p>
    <p><br>
    </p>
    <h2>5.<u>Installation:</u></h2>
    <p>Scheme+ for Guile is the file Scheme+.scm and the directories Scheme+/ , SRFI-105/ (the reader and the type annotation used by the parser ; the type annotation SRFI-105/annot+.scm is generated from its source written in Scheme+ , SRFI-105/bootstrapping/annot+.scm : make , then make install in SRFI-105/bootstrapping/) and SRFI-110/ (the reader of the sweet-expressions). Either give their directory to Guile :</p>
<pre>
guile -L &lt;directory of Scheme+ for Guile&gt; ...
export GUILE_LOAD_PATH=&lt;directory of Scheme+ for Guile&gt;:$GUILE_LOAD_PATH
</pre>
<p>or copy them in the site directory of Guile , as documented here: <a href="https://www.gnu.org/software/guile/manual/html_node/Installing-Site-Packages.html"
target="_blank">https://www.gnu.org/software/guile/manual/html_node/Installing-Site-Packages.html</a></p>
<p>After an update of Scheme+ remove the compiled files of Guile : rm -rf ~/.cache/guile</p>
<p>Run the tests : tests/run-tests.sh</p>
<br>
<h2><u>6. Idea and rationale:</u></h2>
    <p>The core language of <a href="https://en.wikipedia.org/wiki/Scheme_%28programming_language%29"
        target="_blank">Scheme</a> and <a href="https://en.wikipedia.org/wiki/Lisp_%28programming_language%29"
        target="_blank">Lisp</a> are based on syntaxic form that date back from
      '50 for Lisp and '70 for Scheme. Syntactic forms such as the set of
      LET,LET*,LETREC,... have since long ago been replaced in many other
      languages (C/C++,Java,Fortran,Pascal,Javascript,BASIC (the LET keyword can
      be ommited in Applesoft Basic),by simple assignment operator that frees
      the syntax and allow saving indentation space, number of parenthesis,
      readability of code.</p>
    <p>The main idea of this project is to improve Scheme and Lisp like
      languages with syntaxic features,such as easy assignment for many object
      types (numbers,strings,vectors,arrays,etc),and also allowing an immediate
      'return' mechanism to escape from procedure when result is known and
      others features that exist in others languages
      (Python,Java,C/C++,Pascal,BASIC,Javascript). Some new features can be and
      are better used with infix notations (<a href="https://srfi.schemers.org/srfi-105/srfi-105.html"
        target="_blank">SRFI 105</a> known as "Curly Infix"),so for some
      syntactic expressions infix will be promoted (but not mandatory). </p>
    <p>A few new feature (see below) allow a great change in syntax and
      readability of Scheme programs. Less parenthesis are used,less indentation
      and it allows an enhanced programming style that modernize Scheme but also
      keep it 100% compatible with the original language.</p>
    <p>Also vectors and arrays in Scheme are painfully accessed and modified by
      vector-ref and vector-set! , Scheme+ use a simplier syntax again with the
      &lt;- operator and the [] syntax.</p>
    <p>This intuitive notation works also with Hash Tables.</p>
    <p>Scheme+ will remove the need for the classic LET set of special form, no
      more need of <strike>LET,LET*,LETREC,LET-VALUES</strike>,... and will use
      an unique infix (or not) assignment operator : &lt;-. (also LET are
      enhanced - the project starts historically by improving and simplifying LET, i
      simplified it so much that i remove it now! - in other versions such as
      let&lt;-arrow requiring less brackets, even if their use is useless and no
      more promoted, see extra features part)</p>
    <p><br>
    </p>
    <p><br>
    </p>
    <h2><u>7. Features:</u></h2>
    <p>The list of new features is subject to change and will grow by time, this
      version allows:</p>
    <ul>
      <li>use of infix SRFI 105 "Curly Infix" for some syntax forms</li>
      <li>Assignment operator : <b>&lt;-</b> (can be used in infix syntax and
        from left to right and right to left)</li>
      <li>Square Bracket operator<b> []</b> working with Scheme <b>Vectors,
          Arrays,Multidimentional Arrays</b>,<b>Hash Tables,Strings</b>...</li>
      <li>combination of Assignment operator &lt;- with [] operator for
        Vectors,Arrays,....</li>
      <li>RETURN : <b>return</b> keyword used in any procedure to return from
        procedure and return a value.</li>
      <li>declaration of variables</li>
      <li>declaration and assignment of variables with an infix operator.</li>
      <li>conditionals and execution of code in a new form : condx</li>
      <li>extra feature: new set of LET special forms,even if their use is
        completely discouraged in favor of assignment operator combined with
        declarative form (see declare).</li>
    </ul>
    <h2><br>
    </h2>
    <p><br>
    </p>
    <h2><u>8. First Examples:</u></h2>
    <h3 style=" margin-left: 40px;">The <a href="https://en.wikipedia.org/wiki/Fibonacci_number"
        target="_blank">Fibonacci sequence</a>:</h3>
    <p style="margin-left: 40px;">This example is written in Scheme with and
      without infix notation just to allow the reader to be familiar with "curly
      infix" notation which is not part of Scheme+ but used by it:</p>
    <p style="margin-left: 40px;">Here is the definition in classic prefix
      Scheme:</p>

{% highlight scheme %}
```scheme


(define (fibonacci n)
  (if (< n 2)
    n
    (+ (fibonacci (- n 1)) (fibonacci (- n 2)))))


```
{% endhighlight %}

<p style="margin-left: 40px;">And here is a definition using "Curly Infix"
      SRFI 105:</p>

{% highlight scheme %}
```scheme


(define (fib n)
  (if {n < 2}
      n
      {(fib {n - 1}) + (fib {n - 2})} ))


```
{% endhighlight %}

<p> </p>
    <br>
    <p>note that the last expression of fib: <b>{(fib {n - 1}) + (fib {n - 2})}
      </b>could also be expressed in curly infix Scheme like that :<b> {fib({n -
        1}) + fib({n - 2})}</b> or even like that: <b>{fib{n - 1} + fib{n - 2}}
      </b>but i will not use them, preferring to use infix only where
      mathematical calculus are coded and for comparaison tests in conditionals.</p>
    <p>Fibonacci is time consuming,even fib(47) can takes minutes to compute. We
      will write a faster dynamic version that memorize the results computed
      more than one time.</p>
    <p>Here is a solution in classic Scheme:</p>



{% highlight scheme %}
```scheme


(define size0 10000)
(define memo0 (make-vector size0 0))return

(define (fibdyna0 n)
  (cond ((< n 2) n)
	((not (zero? (vector-ref memo0 n))) (vector-ref memo0 n))
	(else (let ((fibn (+ (fibdyna0 (- n 1)) (fibdyna0 (- n 2)))))
		(vector-set! memo0 n fibn)
		fibn))))


```
{% endhighlight %}


<p> </p>
    <br>
    <p>In the example above we can notice that the array access and modification
      is not easy to read and in the <b>else</b> block i have to use a <b>let</b>
      special form to create a local variable to return the value computed and
      already stored in array,even if i have not used a local variable i then
      must have to access the result in array to return it...</p>
    <p>Scheme+ allow to write code more readable and simpler than normal Scheme.</p>
    <p>Prior to use <b>Scheme+</b> for the implementation of Scheme named
      Guile, the <b>code</b>must be loaded,this is done by inserting the
      statement <b>
	  <pre>
	  (use-modules (Scheme+))
</pre></b> at the beginning of the Scheme
      source file.</p>
      <p>Below is the version of the above code written in Scheme+ :</p>
<p>

{% highlight scheme %}
```scheme

(use-modules (Scheme+))

{size <+ 10000}
{memo <+ (make-vector size 0)} 

(define (fibdyna n)
   (cond ({n < 2} n)
         ({memo[n] <> 0} {memo[n]})
         (else {memo[n] <- {(fibdyna {n - 1}) + (fibdyna {n - 2})}}) ))


```
{% endhighlight %}

</p>
    <p> </p>
    <br>
    <p>The reader can notice the introduction of one new assignment operator <b>&lt;-</b>
      and also <b>&lt;+</b>, the latter being simply an infix <b>define</b> of
      Scheme. The important point of the new assignment operator <b>&lt;-</b>
      of <b>Scheme+</b> is that it will work like the classic <b>set! </b>of
      Scheme on variables but also will work on more <b>complex object such as
        element of vectors,multidimensional arrays (as defined in
        SRFIs),... and much more in the next
        versions of Scheme+</b>. (we will see another more complex example with
      multidimentional array later)</p>
    <p>So <b>{x &lt;- 7} </b>simply assign 7 to the variable x but <b>{m[3]
        &lt;- 7}</b> will store 7 in the array <b>m </b>at the position
      indexed by 3. Access an element of array is also simpler in Scheme+ than
      in Scheme: <b>{m[3]}</b>. And this syntax is 100% compatible with Scheme,
      you can mix both the syntaxes if you want. This syntax is also more
      natural and readable and much like the mathematical notation, it is also a
      syntax used for arrays in other languages such as
      C/C++,Python,Java,Pascal,Javascript...</p>
    <p>Also you will notice&nbsp; that the main computation in the <b>else</b>
      block is now shorter and it is partly due to the fact that the assignment
      operator <b>&lt;- </b>return not NIL but the affected <b>value</b>
      making it available for other calculus or as a final result value.</p>
    <p>Here is now the same solution in a declarative form, in the part&nbsp;
      called "History of project" i explain why there exist two solutions. </p>
    <p>Instead of declare and assign the variables with the <b>define</b>
      nested in the <b>macro &lt;+ </b>we also can <b>declare</b> them and
      assign the variables later with the universal <b>&lt;-</b> operator:</p>
    <h2><br>
    </h2>


{% highlight scheme %}
```scheme




(declare size1 memo1)

{size1 <- 10000}
{memo1 <- (make-vector size 0)} 
  
(define (fibdyna1 n)
  (cond ({n < 2} n)
	({memo1[n] <> 0} {memo1[n]})
	(else {memo1[n] <- {(fibdyna1 {n - 1}) + (fibdyna1 {n - 2})}}) ))


```
{% endhighlight %}

<h2><br>
    </h2>
    <h2><u>9.Short documentation</u></h2>
    <p>Square bracket operator <b>[] </b>is used for vectors,arrays,
      hash tables,etc.</p>
    <p>example: <b>{T[k]} </b>return value of vector or array T indexed by k.</p>
    <p><br>
    </p>
    <p>Assignment operator <b>&lt;- </b>can be used only on existing single
      variables or vector,arrays,etc . Note that vector and arrays must be
      defined the usual way they are in Scheme. The operator &lt;- works also
      with multidimensional arrays.</p>
    <p>examples : </p>
    <ol>
      <li><b>{x &lt;- 7} </b></li>
      <li><b>{x &lt;- y} </b></li>
      <li><b>{m[3] &lt;- 7}</b></li>
      <li><b>{T</b><b>[k] &lt;- x}</b></li>
      <li><b>{T</b><b>[k] &lt;- </b><b><b>T</b><b>[{k + 1}]</b>}</b></li>
      <li><b><b>{</b>T</b><b>[m n] &lt;- </b><b><b>T</b><b>[m {n +
    1}]</b>}</b></li>
	<li><b>{my-hash-tbl["three"] &lt;- 3}</b></li>
    </ol>
    <p><br>
    </p>
    <p>Definition and assignment of variables is made with the <b>&lt;+</b>
      operator but can also be done with the classic Scheme <b>define</b>.</p>
    <p>example: {size &lt;+ 1000}</p>
    <p><br>
    </p>
    <p>Declaration of variable can also be used to <b>declare</b> one or many
      variables. (for explanation why there exist still <b>&lt;+</b> and <b>declare</b>
      and not only <b>&lt;-</b> read the part history of project)</p>
    <p>example: <b>(declare x y z t)</b></p>
    <p> </p>
    <br>
    <p><br>
    </p>
    <br>
    <p><u>How to load a Scheme+ program:</u></p>
    <p>Scheme+ programs are first converted by the parser (curly-infix2prefix4guile.scm , or sweet-infix2prefix4guile.scm for the sweet-expressions) , then the converted file is loaded the usual way,example:</p>
    <pre>(load "start-λογικι-guile.scm")<br><br>(infix-symb-min-dnf '{ {(not a) and (not b) and (not c) and (not d)} or {(not a) and (not b) and (not c) and d} or {(not a) and (not b) and c and (not d)} or {(not a) and b and (not c) and d} or {(not a) and b and c and (not d)} or {(not a) and b and c and d} or {a and (not b) and (not c) and (not d)} or {a and (not b) and (not c) and d} or {a and (not b) and c and (not d)} or {c and (not d)} } )
disj-norm-form = (or (and c (not d)) (and (not a) (not b) (not c) (not d)) (and (not a) (not b) (not c) d) (and (not a) b (not c) d) (and (not a) b c d) (and a (not b) (not c) (not d)) (and a (not b) (not c) d))
<br>((!b ^ !c) v (c ^ !d) v (!a ^ b ^ d))</pre>
    <p>We can use a convention to name the Scheme+ programs and function with a
      + at end, keeping the .scm extension unchanged for compatibility.<br>
    </p>
    <p><br>
    </p>
    <h2>10<u>.Advanced examples:</u><br>
    </h2>
    <p>Here is another example, from the <a href="https://en.wikipedia.org/wiki/Subset_sum_problem#Pseudo-polynomial_time_dynamic_programming_solution"
        target="_blank">Subset Sum Problem</a> that show the use of <b>&lt;+</b>
      and <b>&lt;-</b> (due to the impossibility to have easily a single
      operator :-( ) :</p>

{% highlight scheme %}
```scheme

(use-modules (Scheme+))

{L-init <+ '(1 3 4 16 17 24 45 64 197 256 275 323 540 723 889 915 1040 1041 1093 1099 1111 1284 1344 1520 2027 2500 2734 3000 3267 3610 4285 5027)}
{t-init <+ 35267}
{ls <+ (length L-init)}
{dyna <+ (make-array 0 {ls + 1} {t-init + 1})}

{cpt <+ 0} ;; define cpt to 0

(define (subset-sum-guile L t)

  {ls <+ (length L)}
  {dyn <+ dyna[ls t]}

  {cpt <- {cpt + 1}} ;; cpt has been already defined at toplevel
  
  ;; dyna[ls t] means 0: unknown solution, 1: solution found, 2: no solution
  
  (condx [{dyn <> 0} (one? dyn)]
	 [(null? L) {dyna[ls t] <- 2}  #f] ;; return #f
	 
	 [exec {c <+ (first L)}]	 
	 ;; c is the solution
	 [{c = t} {dyna[ls t] <- 1}  #t]  ;; return #t
	 
	 [exec {R <+ (rest L)}]	 
	 ;; continue searching a solution in the rest
	 [{c > t} {s <+ (subset-sum-guile R t)}
	          {dyna[ls t] <- (one-two s)}
		  s] ;; return boolean value
			
	 ;; else : c < t at this point
	 ;; c is part of a solution OR not part of a solution
	 [else {s <+ (subset-sum-guile R {t - c}) or (subset-sum-guile R t)}
	       {dyna[ls t] <- (one-two s)}
	       s])) ;; return boolean value


```
{% endhighlight %}

<p> </p>
    <br>
    <p><b>scheme@(guile-user)&gt; (subset-sum-guile&nbsp; L-init t-init)</b></p>
    <p><b>#t</b><br>
      <br>
    </p>
    <p style="text-align: center;">note: in the example above condx is a macro
      that allow execution of arbitrary code between conditionals
      clauses,general syntax is:</p>


{% highlight scheme %}
```scheme


(condx [condition statements ...]

            [exec statements ... ]

            ...

            [else statements ...])


```
{% endhighlight %}

<div style="margin-left: 40px;"> </div>
    <p style="text-align: center;"><br>
    </p>
    <p style="text-align: left;">In classic Scheme the code would be like that
      which is longer than in Scheme+:</p>
	  
{% highlight scheme %}
```scheme


(define cpt 0)

(define (ssigma-proto L t)

  (set! cpt {cpt + 1})
 
  (define ls (length L))
  (define dyn (array-ref dyna ls t))
    
  ;; dyna[ls][t] means 0: unknown solution, 1: solution found, 2: no solution

  (cond [(not (zero? dyn)) (one? dyn)]
	[(null? L) (array-set! dyna 2 ls t) #f] ;; return #f
	
	[else (let [(c (first L))]
		
		(if {c = t} ;; c is the solution
		      
		    (begin
		      (array-set! dyna 1 ls t)
		      #t)  ;; return #t

		    ;; else
		    (let [(R (rest L))]
		      
		      (if {c > t}   ;; continue searching a solution in the rest
			    
			  (let [(s (ssigma-proto R t))]
			    (array-set! dyna
					(one-two s)
					ls t)
			      
			    s) ;; return s
			
			  ;; else
			  ;; c < t at this point
			  ;; c is part of the solution or his approximation
			  ;; or c is not part of solution
			  (let [(s {(ssigma-proto R {t - c}) or (ssigma-proto R t)})]
			    (array-set! dyna (one-two s)
					ls t)
			    s)))))
	      ] ))


```
{% endhighlight %}



<p style="text-align: left;"> <br>
    </p>
    <p style="text-align: left;"><br>
    </p>
    <p style="text-align: left;">If you want to use a single assignment operator
      <b>&lt;-</b> it is possible using a declarative programming style with the
      <b>declare </b>macro:</p>
    <p> </p>
	
{% highlight scheme %}
```scheme

(use-modules (Scheme+))

(declare L-init t-init ls dyna cpt)

{L-init <- '(1 3 4 16 17 24 45 64 197 256 275 323 540 723 889 915 1040 1041 1093 1099 1111 1284 1344 1520 2027 2500 2734 3000 3267 3610 4285 5027)}
{t-init <- 35267}
{ls <- (length L-init)}
{dyna <- (make-array 0 {ls + 1} {t-init + 1})}

(define (one-two b)
  (if b 1 2))

{cpt <- 0}

(define (subset-sum-guile-dec L t)

  (declare ls dyn c R s)
  
  {ls <- (length L)}
  {dyn <- dyna[ls t]}

  {cpt <- {cpt + 1}} ;; cpt has been already defined at toplevel
  
  ;; dyna[ls t] means 0: unknown solution, 1: solution found, 2: no solution
  
  (condx [{dyn <> 0} (one? dyn)]
	 [(null? L) {dyna[ls t] <- 2}  #f] ;; return #f
	 
	 [exec {c <- (first L)}]	 
	 ;; c is the solution
	 [{c = t} {dyna[ls t] <- 1}  #t]  ;; return #t
	 
	 [exec {R <- (rest L)}]	 
	 ;; continue searching a solution in the rest
	 [{c > t} {s <- (subset-sum-guile-dec R t)}
	          {dyna[ls t] <- (one-two s)}
		  s] ;; return boolean value
			
	 ;; else : c < t at this point
	 ;; c is part of a solution OR not part of a solution
	 [else {s <- (subset-sum-guile-dec R {t - c}) or (subset-sum-guile-dec R t)}
	       {dyna[ls t] <- (one-two s)}
	       s])) ;; return boolean value


```
{% endhighlight %}


<p style="text-align: left;">It is also possible to use <b>return</b>
      keyword in function definition by <b>def </b>macro and have again
      another programming style with <b>if then else</b> that looks like
      traditionals language such as Python,Javascript,C/C++,etc... :</p>
    <p style="text-align: left;">This example mix many Scheme+ Style and
      illustrate the use of <b>return </b>in a Python/C++ style:</p>
    <p style="text-align: left;"><br>
    </p>
	

{% highlight scheme %}
```scheme

(use-modules (Scheme+))

(def (subset-sum-dyna L t)

  (declare ls dyn) ;; declare multiple variables

  {ls <- (length L)}
  {dyn <- dyna[ls t]}

  ;; dyna[ls t] means : 0: unknown solution, 1: solution found, 2: no solution

  (if {dyn <> 0} ;; IF or WHEN : it is the same thing here (only one statement)
      (return (one? dyn)))

  (when (null? L)
    {dyna[ls t] <- 2}
    (return #f))

  {c <+ (first L)}

  (when {c = t}  ;; c is the solution
    {dyna[ls t] <- 1}
    (return #t))

  {R <+ (rest L)} ;; continue searching a solution in the rest

  (declare s)
  (if {c > t}  ;; c is to big to be a solution
    {s <- (subset-sum-dyna R t)}
    ;; c is part of the solution or c is not part of solution
    {s <- (subset-sum-dyna R {t - c}) or (subset-sum-dyna R t)})

  {dyna[ls t] <- (one-two s)}
  s) ;; return boolean value


```
{% endhighlight %}


Here is another overloading example:

{% highlight scheme %}
```scheme

(use-modules (Scheme+))

; first stage overloading
(define-overload-existing-operator +)
(define-overload-existing-operator *)
(define-overload-procedure uniform)



; second stage overloading
(overload-existing-operator + vector-append (vector? vector?))

(overload-existing-operator * multiply-flomat-vector (flomat?
vector?))


;; return a number in ]-1,1[
;; the dummy parameter is needed by a flomat procedure
(define (uniform-dummy dummy) {(random) * (if {(random 2) = 0}  1 -1)}); we randomly choose the sign of the random number
		         	

; return a random number between [inf, sup]
(define (uniform-interval inf sup)
  {gap <+ {sup - inf}}
  {inf + gap * (random)})

(overload-procedure uniform uniform-dummy (number?))

(overload-procedure uniform uniform-interval (number? number?))



```
{% endhighlight %}

<p>The neural network with N hidden layers and its back propagation , in examples/ (converted by <b>make</b> in
examples/ , run as written in the header of each program) , in three versions :</p>
<ul>
<li><a href="examples/exo_retropropagationNhidden_layers_matrix_v3_by_vectors4guile%2B.scm">exo_retropropagationNhidden_layers_matrix_v3_by_vectors4guile+.scm</a>
, translated from the version 3 of Scheme+ for Racket , with the module
<a href="examples/matrix-by-vectors%2B.scm">(matrix-by-vectors+)</a> : <b>no GOOPS</b> , all the overloading is the one
of Scheme+ (* and · overloaded for the matrices , the square brackets of the matrices overloaded in the module and used
by the program , + of two vectors , uniform) ; the network is a record (define-record-type) built by a procedure with
keywords (<code>(make-ReseauRetroPropagation #:nc #(1 2 1) #:nbiter 5000 ...)</code>) , its methods are procedures , the
seed of random is fixed : the results are the same at each run ;</li>
<li><a href="examples/exo_retropropagationNhidden_layers_matrix_v2_by_vectors4guile%2B.scm">exo_retropropagationNhidden_layers_matrix_v2_by_vectors4guile+.scm</a>
, the version 2 , with the module <a href="examples/matrix%2B.scm">(matrix+)</a> : the overloading of Scheme+ , the
network and the matrix are classes of GOOPS ;</li>
<li><a href="examples/exo_retropropagationNhidden_layers_matrix_v2_by_vectors4guile-goops%2B.scm">exo_retropropagationNhidden_layers_matrix_v2_by_vectors4guile-goops+.scm</a>
, the version 2 with the overloading of GOOPS (define-method) , kept for comparison.</li>
</ul>
<p>The three use the type annotation (ANNOTATION-ON) : the parser resolves the square brackets of the vectors and of the
matrices and the overloads when it converts the programs.</p>
<p>The benchmarks of Scheme+ (floats , product of matrices , integers , trapezoids) are in
<a href="examples/benchmarks">examples/benchmarks/</a> : <b>./run-benchmarks.sh</b>.</p>
<p><b>Speed : the garbage collector of Guile.</b> Guile starts with a small heap , and a program that allocates many floats
, vectors or closures can spend a large part of its time in the garbage collector. A larger heap at the start , with the
environment variable GC_INITIAL_HEAP_SIZE (in bytes , here 400 MB) , can make it faster without any change in the program
:</p>
<pre>
GC_INITIAL_HEAP_SIZE=400000000 guile -L &lt;directory of Scheme+ for Guile&gt; program.scm
</pre>
<p>The back propagation (version 3 , its network SINE with 5000 iterations) takes 5.7 s instead of 8.5 s , with 18
collections instead of about 2400. A program that allocates little does not gain (the integers of the benchmarks for
example).</p>

    
<h2><br>
    </h2>
    <h2><br>
    </h2>
    <h2>11<u>. History of project:</u></h2>
    <p>First i developped a new set of LET special forms with less bracket use
      and after i decided to use another assignment scheme based on infix
      operator for a little part,at some point the new assignment scheme was
      became so perfect that we no more need the set of LET special forms.But i
      also released the new set of LET special forms even if i consider those
      useless.Unfornunately Scheme do not allow to use only a single assignment
      operator because&nbsp; of declaration (define) of variables and set! are
      different and it does not exist a define-or-set! function. So i only had
      the choice to use 2 assignment operators, one acting as <b>define</b> (<b>&lt;+</b>)
      and the other as <b>set!</b> (<b>&lt;-</b>) or a single assignment
      operator <b>&lt;- </b>and a declarative macro called <b>declare</b>
      which should be interesting for typed Scheme implementations too.</p>
    <p><br>
    </p>
    <p><br>
    </p>
    <p><br>
    </p>
    <h2>12.<u>Additional documentation:</u></h2>
    <p><b>condx</b> is a macro that allow execution of arbitrary code between
      conditionals clauses,syntax is :</p>

{% highlight scheme %}
```scheme


(condx [condition statements ...]

            [exec statements ... ]

            ...

            [else statements ...])


```
{% endhighlight %}

<p style="text-align: left;"><b>condx</b> is not a major feature of <b>Scheme+</b>
      but it can replace a lot of 'if then <b>elif'</b>, i dislike and still
      misunderstand sometimes, '<b>else if</b>' since BASIC !<br>
    </p>
    <p style="text-align: left;">&nbsp;<br>
    </p>
    <p style="text-align: left;">defining new functions with <b>def
      </b>instead of the classic define we can now use <b>return</b> to escape immediately
      returning the value v:</p>
    <p style="text-align: left;"><b>(return </b>v<b>) </b><b> </b></p>
    <p style="text-align: left;"><br>
    </p>
    <p style="text-align: left;"><b>$ </b>is a macro, it is a shortcut for <b>begin.<br>
      </b></p>
    <p style="text-align: left;">But <b>begin</b> is dual in Scheme, it expands
      differently in <i>expression </i>context and <i>definition </i>context.
      See this for more information:</p>
    <p style="text-align: left;"><a href="https://www.gnu.org/software/guile/manual/html_node/begin.html"
        moz-do-not-send="true">https://www.gnu.org/software/guile/manual/html_node/begin.html</a><br>
    </p>
    <p style="text-align: left;">For this reason it is sometimes necessary to
      use a classic <b>let </b>to create a block,for example when defining a <i>clozure.<br>
      </i></p>
    <p style="text-align: left;">As example consider those two definitions where
      the first - foo - is erroneous:<br>
    </p>

{% highlight scheme %}
```scheme


(define foo (begin (define x 1)
                   (define y 2)
                   (lambda (t) (+ x y t))))

(define bar (let ()
              (define x 1)
              (define y 2)
              (lambda (t) (+ x y t))))


```
{% endhighlight %}

<p style="text-align: left;">error: define: not allowed in an expression
      context in: (define x 1)<br>
    </p>
    <p style="text-align: left;">for this reason i provide a <b>$+> </b>macro
      that is defined with a <b>let </b>as this:<br>
    </p>
    <p style="text-align: left;"> </p>

{% highlight scheme %}
```scheme


(define-syntax $+>
  (syntax-rules ()
    ((_ ev)  ev)
    ((_ ev ...) (let () ev ...))))


```
{% endhighlight %}

 
<p>We can now define the previous bar function in Scheme+ like this:<br>
    </p>
    <p> </p>


{% highlight scheme %}
```scheme


(def bar ($+> (declare x y)
            {x <- 1} 
            {y <- 2}
            (lambda (t) (+ x y t))))

(bar 7)
10


```
{% endhighlight %}


<p style="text-align: left;"> </p>
    <h2 style=" text-align: left;">13.<u>Caveats:</u></h2>
    <p>Inherent to Scheme language it as not been possible to simplify more
      assignment operator in a single one case. This is due to the fact that it
      can not be written a macro that do define-or-set! and that define can not
      be placed any where. See discussion in <a href="https://lists.gnu.org/archive/html/guile-devel/2021-09/msg00031.html"
        target="_blank">Guile devel mailing list archive in September 2021</a>
      For the place of define, by chance,some Scheme implementation allow define
      to be placed almost anywhere.</p>
    <p><br>
    </p>
    <p><br>
    </p>
    <h2>14.<u>Implementation:</u></h2>
    <p>With <b>Scheme macros</b> which are not recursive (except in some
      obsolete features),so expansion is fast and code also , and with a parser (curly infix , infix with operator
      precedence , square brackets , type annotation) that converts the program before Guile loads it.</p>
    <p><br>
    </p>
    <p><br>
    </p>
    <h2>15.<u>Future:</u></h2>
    <p>Scheme+ is also implemented for Racket (former DrScheme) , see its documentation , and will be
      implemented for other Scheme.</p>
    <p><br>
    </p>
    <p><br>
    </p>
    <h2><u>16.Extra features:</u> </h2>
    <p>The <b>growable vector class</b> which is not specific to Scheme+ is
      included in Scheme+ , as a separate module (it is not used by the <b>&lt;-</b> operator and
      the <b>[]</b> operator of Scheme+ 20.2).</p>
    <p>"Growable vectors" are vectors with size growing dynamically when
      necessary. The documentation and examples are in the source code header.</p>
    <p>Usage: <b>(use-modules (Scheme+ growable-vector))</b></p>
    <p>Other features include a part of my personal functional library when
      functions are not existing already in some <a href="https://srfi.schemers.org/"
        target="_blank">SRFI (Scheme Request For Implementations)</a>.</p>
    <p><br>
    </p>
    <p><br>
    </p>
    <h2>17.<u>Obsolete features:</u></h2>
    <p>As mentioned early the project idea was initially to enhance the set of
      LET special form. The use of the LET set is no more need with the new
      assignment operator but i release anyway those set of enhanced and
      simplified LETs, i just give some examples as names are self-explanatory.</p>
    <p>The way to be able to use the new set of LET special form is to load the
      file let.scm which is available in the deprecated directory:</p>
    <p><b>(load "deprecated/let.scm")</b></p>
    <p>Examples:</p>
    <p><!-- HTML generated using hilite.me --></p>

{% highlight scheme %}
```scheme


(let<-rec* [x <- 1
            y <- (+ x 1)
            z <- (+ 2 y)]
         z)
4


```
{% endhighlight %}

<p> </p>
    <p>and here is the source code of this <b>recursive macro</b> defined with
      an <b>accumulator</b>:</p>
    <p><!-- HTML generated using hilite.me --></p>


{% highlight scheme %}
```scheme


(define-syntax let<-rec*

  (syntax-rules (<-)

    ((_ () expr ...) (begin expr ...)) ;;  case empty let
    ((_ (var1 <- val1) expr  ...) (letrec* ((var1 val1)) expr ...)) ;; case single binding
    ((_ (var1 <- val1 ;; multiple binding
	 var2 <- val2 ...)
	expr ...)
     (%parse-letrec-bindings-and-evaluate-expressions ((var1 val1))  (var2 <- val2 ...) expr ...))))

;; recursive macro with accumulator
(define-syntax %parse-letrec-bindings-and-evaluate-expressions

  (syntax-rules (<-)

    ((_ (bindings ...) (var1 <- val1) expr ...)  (letrec* (bindings ... (var1 val1)) ;; last binding
							  expr ...)) ;; we evaluate expressions
    ((_ (bindings ...) (var1 <- val1 ;; multiple binding
			var2 <- val2 ...) expr ...)
     ;; store (var1 val1) binding in accumulator and continue parsing
       (%parse-letrec-bindings-and-evaluate-expressions (bindings ... (var1 val1)) (var2 <- val2 ...) expr ...))))


```
{% endhighlight %}

<p> </p>
    <br>
    <p>a few others special forms simplifying the LETs (but still obsolete in my
      opinion):</p>
    <p>let-arrow* :</p>
    <p><!-- HTML generated using hilite.me --></p>

{% highlight scheme %}
```scheme


(let-arrow* (x ← 1
 	     y ← {x + 1})
           y)
2


(let-arrow* ({x ← 1}
             {y ← {x + 1}})
           x
           y)

2


(let-arrow* [ x 1
              y (+ x 1)
              z (+ 2 y) ]
            z y)

2

```
{% endhighlight %}

<p> </p>
    <p><br>
    </p>
    <p>letrec-arrow* , the same as let-arrow* but for recursive functions:</p>

{% highlight scheme %}
```scheme


(letrec-arrow* [ fact ← (lambda (n)
 			  (if  {n = 1}
 			       1
                               {n * (fact {n - 1})} )) ]
 	       (fact 5))

120

```
{% endhighlight %}

<br>
    <h2><br>
    </h2>
    <h2><u>18.Comments:</u></h2>
    <p>Github web site technology force me to convert this page in Github Markup
      Language, perheaps instead of HTML should i have make it directly in GML
      but i did not know it existed before doing it. I did not want to make this
      documentation so long and graphically complex to set up. Well it's done! <i><b>i
          hope you get interest in reading at least 10% :-)</b></i> . And get as
      pleasure to read and use than i take making and writing it.<br>
      <b>This documentation is at end and it is quite impressive how long it
        takes to document things! </b>Even if i suppose&nbsp; i could have
      forget&nbsp; things to talk about.<br>
    </p>
    <p><br>
    </p>
   <p><br>
    </p>
    <h2>19. <u>Special characters (for special people):</u></h2>
    <p>This is about the optional replacement symbols for some operators:</p>
    <br>
    <br>
    <p>The hexadécimal unicode can be entered under Linux with : Ctrl-Shift u
      following with the hexadecimal unicode and Enter or Space bar,<meta http-equiv="content-type" content="text/html; charset=UTF-8">
on <a
href="https://apple.stackexchange.com/questions/183045/how-can-i-type-unicode-characters-without-using-the-mouse"
moz-do-not-send="true">Mac OS use </a> <a
href="https://apple.stackexchange.com/questions/183045/how-can-i-type-unicode-characters-without-using-the-mouse"
moz-do-not-send="true">CTRL+CMD+space to bring up the characters
popover, </a> <a
href="https://apple.stackexchange.com/questions/183045/how-can-i-type-unicode-characters-without-using-the-mouse"
moz-do-not-send="true">then type in u + unicode and hit Enter to
get it</a>.</p>
    <ul>
      <li>&lt;- : ← , unicode 2190 (this doesn't looks like but it is an
        hexadecimal number !) This operator assignment was used in <a href="https://en.wikipedia.org/wiki/APL_%28programming_language%29"
          target="_blank">APL</a> </li>
      <li>-&gt; : → ,unicode 2192</li>
      <li>&lt;+ : ⥆ , unicode 2946 (Add a variable in the current environment)</li>
      <li>+&gt; : ⥅ , unicode 2945</li>
      <li>&lt;&gt; : ≠ , unicode 2260</li>
    </ul>
    <p>Example:</p>
    <pre>scheme@(guile-user)&gt; {v ⥆ 7}
scheme@(guile-user)&gt; v
7
</pre>
<div style="text-align: left;"><br>
    </div>
    <div style="text-align: left;">
      <h2><u>20. Scheme+ in action:</u></h2>
      <p>Example based on the <a href="https://en.wikipedia.org/wiki/Petrick%27s_method"
          target="_blank">Petrick method</a> algorithm:</p>
      <p><br>
      </p>

{% highlight scheme %}
```scheme

(def (Petrick non-essential-prime-implicants var-list)

  ;; create the conjunction of disjunction expression

  (declare mt conj-expr prim-imp col disj-expr disj-expr-sorted mt-var missing-term)

  (display-nl "Entering Petrick...")
  
  (for (x 1 lgt-mt) ;; loop over minterms
       
       {mt ← iepi[x 0]}
       
       (when (member mt non-expressed-minterms) ;; non expressed minterm
	 
	 {col ← '()}
	 
	 (for (y 1 lgt-pi) ;; loop over prime implicants
	      
	      {prim-imp ← iepi[0 y]} ;; prime implicant
	      
	      ;; check wether prime implicant is a non essential one?
	      (when (member prim-imp non-essential-prime-implicants)
		
		;; is the non essential prime implicant expressing this minterms?
		(when (string=? {iepi[x y]} " * ")
		  (insert-set! (minterm->var prim-imp) col))))
	 
	 ;; end for y
	 
	 (if (singleton-set? col)
	     {col ← (car col)}  ;; ( V ) -> V
	     (insert-set! 'or col))  ;; (V1 V2 ...) -> (or V1 V2 ...)
	 
	 (insert-set! col conj-expr)))
  
  ;; end for x

  (if (singleton-set? conj-expr)
      {conj-expr ← (car conj-expr)}  ;; ( conj-expr ) -> conj-expr
      (insert-set! 'and conj-expr))  ;; (e1 e2 ...) -> (and e1 e2 ...)


  ;; find the disjunctive form
  {disj-expr ← (dnf-n-arity-simp conj-expr)}
  
  ;; sorting terms
  ;; sort by x < 1 < 0
  {disj-expr-sorted ← (sort-arguments-in-operation-most-little-literal-first disj-expr)}
 
  ;; get the shortest minterm
  (if (isOR-AND? disj-expr-sorted)
      {mt-var ← (first (args disj-expr-sorted))}
      {mt-var ← disj-expr-sorted})

  {mt ← (var->minterm mt-var)}

  ;; TODO: possible bug missing term could be an expression ? (multiple terms)
  {missing-term ← (essential-prime-implicants-list->formula (list mt)
							    var-list)}

  missing-term
      
)

```
{% endhighlight %}
<br>
<br>
<p>Example based on the <a href="https://en.wikipedia.org/wiki/Quine%E2%80%93McCluskey_algorithm"
          target="_blank">Quine–McCluskey</a> algorithm:</p>
      <p><br>
      </p>


{% highlight scheme %}
```scheme

(def (Quine-Mc-Cluskey disj-norm-form var-list)
     
     (display-nl "Entering Quine-Mc-Cluskey")
     
     {and-terms ⥆ (args disj-norm-form)} ;; conjunctives minterms
     ;; variable list of expanded minterms 
     {expanded-var-terms  ⥆ ($ {debug-mode-save ← debug-mode}
			        {debug-mode  ← #t}
				(when debug-mode
				  (dv and-terms)) ;; dv:display value
				{debug-mode  ← debug-mode-save}
				(apply append
				       (map (lambda (min-term)
					      (expand-minterm var-list min-term))
					    and-terms)))}

     {sorted-expanded-var-terms  ⥆ (map sort-arguments expanded-var-terms)} ;; sorted variable list of expanded minterms
     {binary-minterms ⥆ (map var->binary sorted-expanded-var-terms)} ;; minterms in binary form
     {sorted-binary-minterms ⥆ (sort binary-minterms minterm-binary-weight-number<?)} ;; sorted binary minterms
     {uniq-sorted-binary-minterms ⥆ (remove-duplicates-sorted sorted-binary-minterms)}  ;; prevoir uniq pourquoi???? sais plus !
     {minterms ⥆ uniq-sorted-binary-minterms}
     {set-of-sets-of-minterms ⥆ (order-by-weight-minterms uniq-sorted-binary-minterms)} ;; set of sets of minterms ordered by weight
     {unified-minterms ⥆ ($ {debug-mode-save ← debug-mode}
			     {debug-mode ← #t}
			     (when debug-mode (display-nl "Quine-Mc-Cluskey:"))
			     (init-hash-table-with-set-and-value minterms-ht minterms #f)
			     (dv minterms-ht)
			     {debug-mode ← debug-mode-save}
			     (recursive-unify-minterms-set-of-sets  set-of-sets-of-minterms))}
	 
     {essential-prime-implicants ⥆ ($ {prime-implicants-lst ← ($ {debug-mode ← debug-mode-save}
								  (prime-implicants minterms-ht))}
				       (identify-essential-prime-implicants prime-implicants-lst minterms))}
       
     ;; dv : display value
     (dv disj-norm-form)
     (dv var-list)
     (dv and-terms)
     (dv expanded-var-terms)
     (dv sorted-expanded-var-terms)
     (dv binary-minterms)
     (dv sorted-binary-minterms)
     (dv uniq-sorted-binary-minterms)
     (dvsos set-of-sets-of-minterms)
     (dv unified-minterms)
     (dv minterms-ht)
     (dv prime-implicants-lst)
     (dv essential-prime-implicants)
     (display-nl "function expressed by essential prime implicants ?")
     (dv feepi)
     essential-prime-implicants)


;; e element
;; s set
;; sos set of sets
(define (put-elements-of-set-of-sets-in-minterms-ht sos)
  (map ;; deal with sets of the 'set of sets'
   (lambda (s) (map ;; deal with elements of a set
		(lambda (e) {minterms-ht[e] <- #f})
		s))
   sos))

;; unify function for two minterms
;;
;; (function-unify-two-minterms-and-tag '(1 0 0 0) '(1 0 1 0)) -> '(1 0 x 0)
(define (function-unify-two-minterms-and-tag mt1 mt2)
  {res ⥆ (unify-two-minterms mt1 mt2)}
  (when res
    {minterms-ht[mt1] <- #t}
    {minterms-ht[mt2] <- #t})
  res)



;; (init-hash-table-with-set-and-value ht '((1 0 0 0) (0 1 0 1) (1 0 1 0) (1 1 0 0) (0 1 1 1) (1 1 0 1) (1 1 1 0) (1 1 1 1)) #f)
;; '(#<void> #<void> #<void> #<void> #<void> #<void> #<void> #<void>)
;; > ht
;; '#hash(((1 1 0 1) . #f)
;;        ((1 1 0 0) . #f)
;;        ((0 1 0 1) . #f)
;;        ((0 1 1 1) . #f)
;;        ((1 0 0 0) . #f)
;;        ((1 1 1 1) . #f)
;;        ((1 1 1 0) . #f)
;;        ((1 0 1 0) . #f))

;; used by Quine - Mc Cluskey
(define (init-hash-table-with-set-and-value ht s val)
  (display "init-hash-table-with-set-and-value") (newline)
  {ht ← (make-hash-table)}
  (map (lambda (e) {ht[e] <- val}) s)
  (display "end of init-hash-table-with-set-and-value") (newline))


;; list of non expressed minterms
{non-expressed-minterms ⥆ '()} ;; could also be done with (declare non-expressed-minterms)

;; iepi : identifying essential prime implicant array
;; first line : minterms
;; first row : prime-implicants
;; for now i do not know the array dimension
(declare iepi lgt-pi lgt-mt)

;; example part of output:

;; {iepi[1 2]} = 0
;; {iepi[1 2] ← 1} = 1
;; #(() (0 0 0 0) (0 0 0 1) (0 0 1 0) (1 0 0 0) (0 1 0 1) (0 1 1 0) (1 0 0 1) (1 0 1 0) (0 1 1 1) (1 1 1 0))
;; #(0 0 0 0 0 0 0 0 0 0 0)
;; #(0 1 0 0 0 0 0 0 0 0 0)
;; #(0 0 0 0 0 0 0 0 0 0 0)
;; #(0 0 0 0 0 0 0 0 0 0 0)
;; #(0 0 0 0 0 0 0 0 0 0 0)
;; #(0 0 0 0 0 0 0 0 0 0 0)

;; iepi = 
;; #(() (0 0 0 0) (0 0 0 1) (0 0 1 0) (1 0 0 0) (0 1 0 1) (0 1 1 0) (1 0 0 1) (1 0 1 0) (0 1 1 1) (1 1 1 0))
;; #((0 x 0 1)      *           *                     )
;; #((0 1 x 1)                  *               *     )
;; #((0 1 1 x)                      *           *     )
;; #((x x 1 0)          *           *       *      (*))
;; #((x 0 0 x)  *   *       *          (*)            )
;; #((x 0 x 0)  *       *   *               *         )


(define (identify-essential-prime-implicants  prime-implicants minterms)
  
  {vct-prime-implicants ⥆ (list->vector prime-implicants)}
  {essential-prime-implicants-list ⥆ '()}
  {cpt-mt ⥆ 0} ;; counter of minterms
  {y-pos-epi ⥆ 0} ;; position of essential prime implicant in colomn if there exists one
  {star-in-column ⥆ #f} ;; at the beginning
  
  {lgt-pi ← (length prime-implicants)}
  {lgt-mt ← (length minterms)}
  
  ;; identifying essential prime implicant array
  ;; first line : minterms
  ;; first row : prime-implicants
  {iepi ← (make-array-2d (+ lgt-mt 1) (+ lgt-pi 1) 0)} ;; two dimensions array
 
  {iepi[0] ← (list->vector (cons '() minterms))}
 
  ;; set the title line

  ;; construction of the array
  ;; set the left column containing prime implicants 
  (for (y 0 (- lgt-pi 1))
         {iepi[0 (+ y 1)] ← {vct-prime-implicants[y]}})
 
  ;; identify prime implicants
  (for (x 1 lgt-mt)
       
       {cpt-mt ← 0}
       
       (for (y 1 lgt-pi)

	    (if (compare-minterm-and-implicant {iepi[0 y]}
					       {iepi[x 0]})
		;; then
		($
		  (incf cpt-mt)
		  (when (= 1 cpt-mt)
			{y-pos-epi ← y}) ;; position of essential prime implicant
		  {iepi[x y] ← " * "})
		
		;; else
		{iepi[x y] ← "   "})) ;; end for y
       
       (when (= 1 cpt-mt) ;; essential prime implicant
	     {iepi[x y-pos-epi] ← "(*)"}
	     ;; add essential prime implicant to list
	     {essential-prime-implicants-list ← (cons {iepi[0 y-pos-epi]} essential-prime-implicants-list)})

     ) ;; end for x
  
  {essential-prime-implicants-list ← (remove-duplicates essential-prime-implicants-list)}

  {feepi ← #t}
  
  ;; check if function is expressed by essential implicants
  (for/break break-x (x 1 lgt-mt) ;; loop over minterms
	     
	     (for/break break-y (y 1 lgt-pi) ;; loop over prime implicants

			;; check wether prime implicant is an essential one?
			(when (member {iepi[0 y]} essential-prime-implicants-list)
			  			      ;; is the essential prime implicant expressing this minterms?
			      (when (or (string=?  {iepi[x y]} "(*)")
					(string=?  {iepi[x y]} " * "))
				    
	
				    {star-in-column ← #t}
				    
				    (break-y)))) ;; that's enought! we know the minterm is expressed.

	     ;; end for/break break-y
	     
	     (unless star-in-column
		     {feepi ← #f} ;; function non expressed by prime implicants
		     ;; add minterm to non expressed minterms list
		     {non-expressed-minterms ← (insert {iepi[x 0]} non-expressed-minterms)}
		     ;;(break-x) ;; removed break-x as we have to check all the minterms now
		     )
	     
	     {star-in-column ← #f})  ;; set it for the next loop
  ;; end for/break break-x

  essential-prime-implicants-list)


```
{% endhighlight %}

<br>
<br>
    <h2><u>21. Contributors:</u></h2>
    Maxime Devos<br>
    Rebecca Turner<br>
<br>
<br>
<br>
Scheme+ by Damien Mattei
