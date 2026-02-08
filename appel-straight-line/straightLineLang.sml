
(* Straight-Line Program Interpreter *)
(* Author: DDPJR @patternscientist *)

type id = string

datatype binop = Plus | Minus | Times | Div

datatype stm = CompoundStm of stm * stm
             | AssignStm of id * exp
             | PrintStm of exp list
    
    and exp  = IdExp of id
             | NumExp of int
             | OpExp of exp * binop * exp
             | EseqExp of stm * exp

(* intPairMax : int * int -> int
*  REQUIRES: true
*  ENSURES: intPairMax((n1,n2)) evaluates to whichever integer of the pair
*  (n1,n2) is largest.
*)
fun intPairMax ((n1,n2) : int * int) : int = if n1 > n2 then n1 else n2

(* intListMax : int list -> int
*  REQUIRES: true
*  ENSURES: intListMax(xs) evaluates to the largest integer within the list xs
*  if xs is nonempty and 0 otherwise
*)
fun intListMax([]) = 0
  | intListMax(x::xs) = intPairMax(x,intListMax(xs))

(* map : ('X -> 'Y) * 'X list -> 'Y list
*  REQUIRES: true
*  ENSURES: map(f,xs) evaluates to the list obtained by replacing each x in xs
*  with f(x).
*)
fun map (f, []) = []
  | map (f, x::xs) = f(x) :: map (f,xs)

(* maxargs : stm -> int
*  REQUIRES: true
*  ENSURES:  maxargs(s) evaluates to the maximum number of arguments of any
*  print statment within any subexpression of a given statement.
*)
fun maxargs (AssignStm (i,e) : stm) : int = maxargsHelper e 
  | maxargs (PrintStm es) = intPairMax(length es, 
                                       intListMax(map(maxargsHelper, es))
                                        )
  | maxargs (CompoundStm (s1,s2)) = let 
                                      val argCount1 = maxargs s1 
                                      and argCount2 = maxargs s2
                                    in 
                                      intPairMax ((argCount1, argCount2))
                                    end   

and maxargsHelper (EseqExp (s,e)) = intPairMax ((maxargs s, maxargsHelper e))
  | maxargsHelper _               = 0

(* a := 5+3; b := ( print (a, a-1), 10 * a ); print (b) *)
val prog = CompoundStm (AssignStm ("a", OpExp (NumExp 5, Plus, NumExp 3)),
            CompoundStm (AssignStm ("b", EseqExp ( PrintStm [IdExp "a", OpExp
            (IdExp "a", Minus, NumExp 1)], OpExp (NumExp 10, Times, IdExp "a"))),
              PrintStm [IdExp "b"]))

val 2 = maxargs(prog)

(* print ( (print (0), 1), 2, (a := 3, 10 * a) ); print (3) *)
val prog2 = CompoundStm (PrintStm [EseqExp (PrintStm [NumExp 0], 
                                            NumExp 1), 
                                   NumExp 2, 
                                   EseqExp (AssignStm ("a", NumExp 3), 
                                            OpExp (NumExp 10, Times, IdExp "a"))
                                  ], 
                         PrintStm [NumExp 3]
                         )

val 3 = maxargs(prog2)

type table = (id * int) list

(* update : table * id * int -> table
*  REQUIRES: true
*  ENSURES: update(t,i,v) evaluates to a table that's that same as t but with
*  (i,v) appended to the front.
*)
fun update(t,i,v) = (i,v)::t

(* lookup : table * id -> int
*  REQUIRES: ivs is nonempty
*  ENSURES: lookup(t,i) evaluates to the integer value associated with the id i in table t.
*)
fun lookup([],_) = raise Fail "REQUIRES violated"
  | lookup((i',v')::t',i) = if i = i' then v' else lookup(t',i')

(* interpStm : stm * table -> table
*  REQUIRES: true
*  ENSURES: interpStm((s,t)) evaluates to a table nearly identical to the table
*  t, except some identifiers map to different integers as a result of
*  interpreting statement s.
*)
fun interpStm (CompoundStm (s1,s2) : stm,t : table) : table = interpStm (s2, interpStm (s1,t))
  | interpStm (PrintStm [] : stm, t : table) = t
  | interpStm (PrintStm (e::es),t) = let
                                      val (v,t') = interpExp (e,t)
                                     in
                                      print (Int.toString v); 
                                      print "\n";
                                      interpStm (PrintStm es,t')
                                     end
 | interpStm (AssignStm (i,e),t) = case interpExp(e,t) of (v,t') => update(t',i,v) 
                                       

(* interpExp : exp * table -> int * table 
*  REQUIRES: true
*  ENSURES: interpExp((e,t)) evaluates to (v,t'), where v is the interpreted integer value of
*  the expression e and t' is the table t updated with respect to e's
*  interpretation.
*)
and interpExp (IdExp i : exp, t : table) : int * table = (lookup(t,i),t)
  | interpExp (NumExp n,t) = (n,t)
  | interpExp (OpExp (e1,bnop,e2),t) = let 
                                        val (v1,t1) = interpExp (e1,t); 
                                        val (v2,t2) = interpExp (e2,t)
                                       in
                                        case bnop of 
                                             Plus => (v1 + v2,t2)
                                           | Minus => (v1 - v2,t2)
                                           | Times => (v1 * v2,t2)
                                           | Div => (v1 div v2,t2)
                                       end
 | interpExp (EseqExp (s,e),t) = interpExp (e,interpStm (s,t))

 (* interp : stm -> unit
 *  REQUIRES: true
 *  ENSURES: interp(s) interprets s with an empty table.
 *)
fun interp(s) = let val _ = interpStm(s,[]) in () end



