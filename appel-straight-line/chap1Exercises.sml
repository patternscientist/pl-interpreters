
(* Solution to chapter 1's exercises @patternscientist *)

(* Exercise 1.1 *)

type key = string
datatype tree = LEAF | TREE of tree * key * tree

val empty = LEAF  

fun insert(key,LEAF) = TREE(LEAF,key,LEAF)
  | insert(key,TREE(l,k,r)) = if key<k
                                then TREE(insert(key,l),k,r)
                              else if key>k
                                then TREE(l,k,insert(key,r))
                              else TREE(l,key,r)

(* 1.1.a. Implement a `member` function that returns `true` if the item is
* found and `false` otherwise. *)

(* we're asked to implement a kind of validator, but remember:
* "Parse, don't validate" *)


(* member : key * tree -> tree option
*  REQUIRES: t is a valid binary search tree.
*  ENSURES: member(k,t) = SOME t' iff t' is the unique subtree
*  of t where k is the root key; otherwise, member(k,t) = NONE.
*
*  REMARK: member(k,t) returns the entire relevant subtree when possible because doing so
*  provides stronger evidence that k is indeed a member of t as opposed to, say,
*  just returning the relevant subtree's root key. However, depending on context of use and
*  how transparent the logic of the function is to those using it, the entirety
*  of the subtree may be computationally irrelevant or unecessary to raise
*  credence.
*)
fun member(_ : key, LEAF : tree) : tree option = NONE
  | member(k,TREE(l,k',r)) = 
  if k < k'
    then member(k,l)
  else if k > k'
    then member(k,r)
  else SOME(TREE(l,k,r))

(* what if i had a function that just gave you a valid tree out of a regular
* one? *)
local
  fun validHelper(LEAF : tree, _ : key option, _ : key option) : tree option = SOME LEAF
    | validHelper(TREE(l, k, r), minOpt, maxOpt) =
    if (case minOpt of NONE => true | SOME min => k > min) andalso
       (case maxOpt of NONE => true | SOME max => k < max)
    then (case (validHelper(l, minOpt, SOME k), validHelper(r, SOME k, maxOpt)) of 
               (SOME l', SOME r') => SOME(TREE(l', k, r')) 
             | _                  => NONE)
    else NONE 
in
  fun valid(t : tree) : tree option = validHelper(t, NONE, NONE)
end

datatype validTree = VALID of tree

fun makeValidTree(t : tree) : validTree option = 
  case valid(t) of 
       NONE     => NONE
     | SOME(t') => SOME(VALID(t'))

fun member'(k : key, VALID(t) : validTree) : validTree option = 
  Option.map VALID(member(k,t))

(* testcases *)
val t = TREE(TREE(LEAF,"A",LEAF),"B",TREE(TREE(LEAF,"C",LEAF),"D",LEAF))
val SOME tValid = makeValidTree(t)

val SOME (TREE(LEAF,"A",LEAF)) = member("A",t)
val SOME (TREE(TREE(LEAF,"C",LEAF),"D",LEAF)) = member("D",t)
val NONE = member("E",t)

val SOME (VALID (TREE(LEAF,"A",LEAF))) = member'("A",tValid)
val SOME (VALID (TREE(TREE(LEAF,"C",LEAF),"D",LEAF)) ) = member'("D",tValid)
val NONE = member'("E",tValid)

