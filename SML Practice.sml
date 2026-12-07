(* Defining Functions *)
  (* Double Function - multiplies the input (int) by 2 *)
  fun double(x:int) = x*2;

  (* Tests *)
  double(4);
  double(3);
  double(10);

  (* Max function - returns the greater number from three inputs (int) *)
  fun max(x:int,y:int, z:int) = 
  if (x>y) andalso (x>z) then x
    else (if(y>x) andalso (y>z) then y else z);
  
  (* Tests *)
  max(1,2,3);
  max(6,2,0);
  max(1,18,5);

(* Recursive Functions *)
  (* Factorial Function - calculates the factorial of the input (int) *)
  fun factorial(x) = 
    if ( x = 0 ) then 1 
    else x * factorial(x-1);

  (* Tests *)
  factorial(12);
  factorial(5);
  factorial(3);

  (* Greatest Common Denominator Function - determines the greatest common denominator from two inputs (int) *)
  fun gcd(x, y) = 
    if (x = y) then x
    else if (x > y) then gcd(x-y, y)
    else gcd(x, y-x);

  (* Tests *)
  gcd(12,30);
  gcd(1,20);
  gcd(25,70);

(* List Functions *)
  (* Concatination Function - Combines/concatinates two lists (int list) *)
  fun concat(y,x:int list) =
    if (y = []) then x
    else hd(y)::concat(tl(y),x);

  (* Tests *)
  concat([2,3,6,5],[0,1]);
  concat([1,6,0,33],[50,1, 30]);
  concat([2,3,6,5],[0,13]);

  (* Length Function - returns the length of a list ('a list) *)
  fun length(L) = 
    if (L = []) then 0
    else (1 + length(tl(L)));

  (* Tests *)
  length([2,3,4]);
  length([5,7,2,88,3]);
  length([]); 

  (* Double All Function - multiples every value in a list (int list) by 2 *)
  fun doubleall(L) =
    if (L=nil) then []
    else (2*hd(L)::doubleall(tl(L)));

  (* Tests *)
  doubleall([1,2,3]);
  doubleall([7,12,3,0]);
  doubleall([1,9,10,4]);

  (* Reverse Function - returns a list (int list) in reverse order *)
  fun reverse(L:int list) =
    if (L=[]) then []
    else (reverse(tl(L)) @ [hd(L)]);

  (* Tests *)
  reverse([1,2,3]);
  reverse([7,12,3,0]);
  reverse([1,5,6,7,2]);

(* Pattern functions *)
  (* Pattern Reverse Function *)
  fun reverse_alternate(nil) = nil
    | reverse_alternate(x::xs) = reverse(xs) @ [x];

  (* Tests *)
  reverse_alternate([1,2,3]);
  reverse_alternate([7,12,3,0]);
  reverse_alternate([1,5,6,7,2]);

  (* Pattern Factorial Function *)
  fun factorial_alternate(0)=1
    | factorial_alternate(n) = n * factorial_alternate(n-1);

  (* Tests *)
  factorial_alternate(12);
  factorial_alternate(5);
  factorial_alternate(3);

  (* Pattern Length Function *)
  fun length_alternate(nil) = 0
    | length_alternate(h::t) = 1 + length_alternate(t);

  (* Tests *)
  length_alternate([2,3,4]);
  length_alternate([5,7,2,88,3]);
  length_alternate([]);

  (* Pattern Concat Function *)
  fun concat_alternate([],L) = L
    |  concat_alternate(h::t, L) = [h]@ concat_alternate(t,L);

  (* Tests *)
  concat_alternate([2,3,6,5],[0,1]);
  concat_alternate([1,6,0,33],[50,1, 30]);
  concat_alternate([2,3,6,5],[0,13]);

(* Higher-Order Functions *)
  (* Square functions *)
  fun square(x) = (x:int) * x;

  (* Tests *)
  square(2);
  square(4);
  square(6);

  (* Apply Function *)
  fun apply(f, L) = 
    if (L = []) then []
    else ((f(hd(L))::(apply(f,tl(L)))));

  (* Tests *)
  apply(square, [1,2,3]);
  apply(fact, [1,2,3]);
  apply(double, [1,2,3]);*)

(* Curried Fuctions *)
  (* Exponent Function - calculates x(int) to the power of y (int)*)
  fun exp(x,0) = 1
    | exp(x,y) = x * exp(x, y - 1);
    
  (* Tests *) 
  exp(3, 4);
  exp(3, 2);
  exp(3, 0);

  (* Curried Exponent Function *)
  fun exp_curried x 0 = 1
    | exp_curried x y = x * exp_curried x (y - 1);

  (* Tests *)
  exp_curried 3 4;
  exp_curried 3 2;
  exp_curried 3 0;

(* Datatypes *)
  (* Datatype Nat *)
  datatype Nat = Zero | Suc of Nat;

  (* Addition Function - defines addition of two Nats*)
  fun plus n Zero  = n
    | plus n (Suc(p)) = Suc(plus n p);

  (* Tests *)
  plus(Suc(Zero));
  plus(Suc(Zero)) (Suc(Zero));
  plus(Suc(Suc(Zero))) (Suc(Zero));

  (* Multiplication Function - defines multipication of two Nats*)
  fun times n Zero  = n
    | times n (Suc(p)) = plus (times n p) n ;

  (* Tests *)
  times(Suc(Zero));
  times(Suc(Zero)) (Suc(Zero));
  times(Suc(Suc(Zero))) (Suc(Zero));

  (* Nat to Integer Function - converts a Nat to an integer *)
  fun natint Zero = 0
    | natint (Suc(n)) = natint(n) + 1 ;

  (* Tests *)
  natint(Suc (Suc (Suc Zero)));
  natint(Suc (Suc (Suc (Suc (Suc Zero)))));
  natint(Suc (Suc (Suc (Suc (Suc (Suc (Suc Zero)))))));

  (*Integer to Nat Function - converts an integer to a Nat *)
  fun intnat 0 = Zero
    | intnat n = Suc(intnat(n - 1));

  (* Tests *)
  intnat(3);
  intnat(5);
  intnat(1);

(* Binary Trees *)
  (* Defining BinaryTree *)
  datatype 'a BinaryTree = btempty
  | bt of 'a * 'a BinaryTree * 'a BinaryTree;

  (* Defining BinaryTrees *)
  val t1 = bt(1,btempty, btempty);
  val t2 = bt(2,bt(3, btempty, btempty), bt(4,btempty,btempty));
  val t3 = bt(5,bt(6, bt(7, btempty, btempty), bt(8, btempty, btempty)), bt(9, btempty, btempty));
  val t4 = bt("*",bt("+", bt("4", btempty, btempty), bt("5", btempty, btempty)), bt("6", btempty, btempty));

  (* Lookup Function - searches a binary tree to determine if the provided root its subtree is not empty *)
  fun lookup(btempty,_) = false
    | lookup(bt(root:int, left, right), x:int) = 
        if (x = root) then true
        else if (x <= root) then lookup(left,x)
        else (lookup(right,x));

  (* Tests *)
  lookup(btempty, 1);
  lookup(t2, 3);
  lookup(t3, 5);

(* Tree Traversal *)
  (* Inorder Function - returns the in inorder order *)
  fun inorder(btempty) = []
    | inorder(bt(root:'a, left, right)) = 
      inorder(left) @ (root:: inorder(right));
      
  (* Tests *)
  inorder(t1);
  inorder(t2);
  inorder(t4);

  (* Preorder Function - returns the in preorder order *)
  fun preorder(btempty) = []
    | preorder(bt(root:'a, left, right)) = 
      root::(preorder(left) @ preorder(right));

  (* Tests *)
  preorder(t1);
  preorder(t2);
  preorder(t4);

  (* Postorder function - returns the in postorder order *)
  fun postorder(btempty) = []
    | postorder(bt(root:'a, left, right)) = 
      (postorder(left) @ postorder(right)) @ (root::[]);

  (* Tests *)
  postorder(t1);
  postorder(t2);
  postorder(t4);

(* Binary Tree Processing*)
  (* Left Subtree Function - returns the left subtree for the given BinaryTree*)
  fun left_subtree btempty = btempty
    | left_subtree(bt(_,left,_)) = left;

  (* Tests *)
  left_subtree t1;
  left_subtree t2;
  left_subtree t4;

  (* Right Subtree Function - returns the right subtree for the given BinaryTree*)
  fun right_subtree btempty = btempty
    | right_subtree(bt(_,_,right)) = right;

  (* Tests *)
  right_subtree t1;
  right_subtree t2;
  right_subtree t4;

  (* Label Function - returns the root for the given BinaryTree*)
  
    (* Exception created for inputs with a nil root (i.e. empty trees) *)
    exception label_has_nil_argument;
    
  fun label btempty = raise label_has_nil_argument
    | label(bt(value,_,_)) = value;

  (* Tests *)
  label t1;
  label t2;
  label t4;

(* Additional Problems (in class or from 'SML Exercises') *)
  (* Minimum Function - returns the minimum value from two inputs (int) *)
  fun min(x,y) = 
    if (x<y) then x
      else (if(y<x) then y else 0);
  (* Tests *)
  print("The min value is: ", min(5,3));
  min(55,87);
  min(4,9);

  (* Pattern Fibonacci Function - determines the fibonacci value of an input (int) *)
  fun fib(1) = 1
    | fib(0) = 0
    | fib(x) = fib(x-1)+fib(x-2);

  (* Tests *) 
  fib(25);
  fib(4);
  fib(0);

  (* Sum Function - recursively calculates the sum of the first n numbers *)
  fun sum(n) = 
    if (n = 0) then 0
    else sum(n-1) + n;

  (* Tests *)
  sum(46340);
  sum(5);
  sum(45);

  (* Filter Even Function  - function that keeps only the even numbers in a list *)
  fun filter_even(L) =
    if (L=[]) then []
    else (if (hd(L) mod  2 = 0) then hd(L)::filter_even(tl(L))
    else filter_even(tl(L)));
  
  (* Tests *)
  filter_even([2,4,5,6]);
  filter_even([5,41,9,60]);
  filter_even([2,4,7,63]);

  (* Sum List Function - function that sums the elements of a list*)
  fun sum_list(L)=
    if (L=[]) then 0
    else hd(L)+sum_list(tl(L));

  (* Tests *)
  sum_list([1,2,3]);
  sum_list([4,2,9]);
  sum_list([1,0]);

  (* Plus Five - adds 5 to all elements of a list without map and with map *)
    fun plus_five(nil) = nil
    | plus_five(h::tl) = h+5 :: plus_five(tl);
    plus_five([1,2]);
    plus_five([2,5,7]);
    plus_five([9,2,0,4]);

  (* Plus Five Mapped *)
  fun plus_five_mapped(L) = map plus_five [L];

  (* Tests *)
  plus_five_mapped([1,2]);
  plus_five_mapped([2,5,7]);
  plus_five_mapped([9,2,0,4]);

  (* Is Empty - checks if a list is empty*)
  fun is_empty nil = true
    | is_empty L = false;

  (* Tests *)
  is_empty([]);
  is_empty([2,4,5]);
  is_empty(["Not", "empty"]);
