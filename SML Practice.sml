(* Double Function *)
fun double(x:int) = x*2;

(* Tests *)
double(4);
double(3);
double(10);
(* Factorial Function *)
fun factorial(x) = 
  if ( x = 0 ) then 1 
  else x * factorial(x-1);

(* Tests *)
factorial(12);
factorial(5);
factorial(3);

(* Greatest Common Denominator Function *)
fun gcd(x, y) = 
  if (x = y) then x
  else if (x > y) then gcd(x-y, y)
  else gcd(x, y-x);
(* Tests *)
gcd(12,30);
gcd(1,20);
gcd(25,70);

fun min(x,y) = 
  if (x<y) then x
    else (if(y<x) then y else 0);

print("The min value is: ", min(5,3));

fun fib(x) = 
  if (x = 1) then 1 
  else (if (x = 0) then 0 else fib(x-1)+fib(x-2));
(**fib(25);**)


(**fun sum(n) = 
  if (n = 0) then 0
  else sum(n-1) + n;
**)
(**sum(46340);**)


(* Concatination Function*)
fun concat(y,x:int list) =
  if (y = []) then x
  else hd(y)::concat(tl(y),x);

(* Tests *)
concat([2,3,6,5],[0,1]);
concat([1,6,0,33],[50,1, 30]);
concat([2,3,6,5],[0,13]);

(* Length Function *)
fun length(L:'a list) = 
  if (L = []) then 0
  else (1 + length(tl(L));

(* Tests *)
length([2,3,4]);
length([5,7,2,88,3]);
length([]);

(* Double All Function *)
fun doubleall(L) =
  if (L=nil) then []
  else (2*hd(L)::doubleall(tl(L));

(* Tests *)
doubleall([1,2,3]);
doubleall([7,12,3,0]);
doubleall([1,9,10,4]);

(* Reverse Function*)
fun reverse(L:int list) =
  if (L=[]) then []
  else (reverse(tl(L)) @ [hd(L)]);
(* Tests *)
reverse([1,2,3]);
reverse([7,12,3,0]);
reverse([1,5,6,7,2]);

(*filter_even - function that keeps only the even numbers in a list*)
fun filter_even(L) =
  if (L=[]) then []
  else (if (hd(L) mod  2 = 0) then hd(L)::filter_even(tl(L))
  else filter_even(tl(L)));

filter_even([2,4,5,6]);

(*sum_list - function that sums the elements of a list*)
fun sum_list(L)=
  if (L=[]) then 0
  else hd(L)+sum_list(tl(L));

sum_list([1,2,3]);


(* Pattern functions *)
fun fact(0)=1
  | fact(n) = n * fact(n-1);

fun length(nil) = 0
  | length (h::t) = 1 + length(t);

fun concat([],L) = L
  |  concat(h::t, L) = [h]@concat(t,L);

(* Tests *)
fact(5);
length([2,3,4]);
concat([2,3,6,5],[0,1]);

fun apply()

datatype 'a BinaryTree = btempty
| bt of 'a * 'a BinaryTree * 'a BinaryTree;

val t1 = bt(1,btempty, btempty);
val t2 = bt(2,bt(3, btempty, btempty), bt(4,btempty,btempty));