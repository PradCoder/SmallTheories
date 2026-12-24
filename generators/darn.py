# Darn.py, Pesara Amarasekera
# Cause "I'm slow at Ocaml ... darn. I'll use python instead"
#
# Purpose "I wrote this file cause I succk at writing Ocaml "fast" enough
# it's easier to write terrible python code to get things started
# than write "terrible" ocaml code, which is of higher quality
#
# TODO:
# [X] try 1 sorted generation
# [] try multisorted generation <-- In progress
# [] try 1 sorted equation using pop (bottom up), push_top (top down) <-- Moved for later
# [] and other expression assembler operations

from itertools import chain # for concat map
# chubby chubby

# so I have size
# TODO:
# Get 1 sorted theory working ->
#                                   ^
# construct 1 sorted associativity -> backtracking on the 1 sorted method
#                                   ^
# construct multisorted associatvity ->  backtracking on sorted
def sze (ls : list[int]) -> int :
    return sum ([x + y for x,y in zip(list(range(1,len(ls)+1)), list(map(lambda x: x+1, ls)))])
    # [1,2,3]+[2,3,4] = [3,5,7]
    # = 15
# Python again

"""
    constructs an operation of a given arity over all possible permutation of sorts
"""
# I think I need to cut down more on arit
def enumerate_n_sort_fixed_arity(num_sorts : int, num_arity: int) -> list[list[int]]:
    #two sorts to count down and mix and match
    big_lst = []
    def backtrack_create_op(lst,r):
        if r > 0:
            for i in range(0,num_sorts):
                # addding an order might help in case
                backtrack_create_op(lst+[i],r-1)
        else:
            big_lst.append(lst)
            # okay so thinking through backtracking is actually helpful
            # operation[[types on the arity],[return type]]
    backtrack_create_op([],num_arity+1) #num of args + return type (1)
    return big_lst


def enumerate_n_sort(num_sorts: int, num_arity: int) -> list[list[list[int]]]:
    # iterate through the stuff and develop a theory enumerator not restricted to putting
    # out 1 theory with 1 op
    """
        sorts: [0 , 1] -- 2 sorts
        arity : 3
        theory: [
            {   [0]   ,  [0]  ,   [0]   },
                    |{   [1]   ,  [0]  ,   [0]   }, {   [0]   ,  [1]  ,   [0]   }, {   [0]   ,  [0]  ,   [1]  }|,
                    |{   [0]   ,  [0]  ,  [0]   }|
        ,   {   [0,0]   ,   [0]   },
                    |{   [ 0 , 1 ]   ,   [ 0 ]   }, {   [ 0 , 1 ]   ,  [ 1 ]   }, {   [ 1 , 1 ]   ,   [ 1 ]   }, {   [ 0 , 0 ]   ,   [ 0 ]   }|,
                    |{   [ 1 , 0 ]   ,   [ 0 ]   }, {   [ 1 , 0 ]  ,   [ 1 ]   }, {   [ 1 , 1 ]  ,   [ 0 ]   }, {   [ 0 , 0 ]  ,   [ 1 ]   }|
        ,   {   [ 0 , 0 , 0 ]     },
                    |{ [ 1 , 0 , 0 ] , [ 0 , 1 , 0 ] , [ 0 , 0 , 1 ] , [ 1 , 1 , 0 ], [ 1 , 0 , 1 ], [0 , 1 , 1],
                    |[ 0 , 0 , 0 ], [ 1 , 1 , 1 ]}|
                ]
    pseudocode for iteration:
    def recursive_arity_distribution(sort,arity):
    if arity >= 0:
        for sort in sorts:
            for ar in arity:
                backtrack(ar,arity-ar) - reduce by arity

    Consider iterative deepening
    """
    biglst = []
    def recursive_arity_distribution(sorts : int, arity: int):
        if arity >= 0:
            for sort in range(sorts):
                for ar in range(arity):
                    biglst.append(enumerate_n_sort_fixed_arity(num_sorts, ar))
                    if ar>0:
                        recursive_arity_distribution(sorts,arity-ar)
    for i in range(num_arity+1):
        recursive_arity_distribution(num_sorts, i)
    return biglst

def enumerate_one_sort(n) -> list[list[int]]:
    def construct (k,lo,r) -> list[list[int]]:
        if r == 0:
            return [[]]
        elif (r < k+1):
            return []
        else:
            return [
                [t]+rest # [t, *rest]
                for t in range(lo, r-k+1)
                for rest in construct(k+1,t,r-(k+1+t))
                ]

    return construct(1,0,n)

def to_code(ts: list[int]) -> str:
    parts = [f"({i + 1}|{t})" for i, t in enumerate(ts)]
    return "1" + "".join(parts)

def enumerate_theory(n: int) -> list[str]:
    return [to_code(ts) for ts in enumerate_one_sort(n)]

def enumerates(n: int) -> list[list[int]]:
    return [ts for i in range(n + 1) for ts in enumerate_one_sort(i)]

def enumerate_chunks(n: int) -> list[list[list[int]]]:
    return [enumerate_one_sort(i) for i in range(n + 1)]

def enumerate_theories(n: int) -> list[str]:
    return [code for i in range(n + 1) for code in enumerate_theory(i)]

def name(x: int) -> str:
    base = 26
    c = chr(ord("a") + (x % base))
    return c if x < base else f"{c}{x // base}"

def arrows(t: int) -> str:
    print("type of arrow",t)
    return " -> ".join([name(t)] * (t + 1))

def arrows_n(ts : list[int]) -> str:
    return " -> ".join([name(t) for t in ts])

def pretty_print_one(ts: list[int]) -> str:
    sort = f"{name(0)} : type"
    ops = [f"{name(i + 1)} : {arrows(t)}" for i, t in enumerate(ts)]
    return "\n".join([sort, *ops])

def pretty_print_n(sorts: int,ts: list[int]) -> str:
    sort = [f"{name(i)} : type" for i in range(sorts)]
    print("ts", ts)
    ops = [f"{name(sorts)} : {arrows_n(ts)}"]
    return "\n".join([*sort, *ops])
# iterated theories
def iterate_theories(n) -> int:
    return 0

def main():
    n = int(input()) # I'm debugging this here so enter a random number to proceed
    print(sze([1,2,3]))
    print(enumerate_one_sort(5))
    for chunk in enumerate_chunks(5):
        for theory in chunk:
            print(f"{pretty_print_one(theory)}\n")
    # number of sorts is two, number of arity is 3
    print(enumerate_n_sort_fixed_arity(2,3))
    for op in enumerate_n_sort_fixed_arity(2,3):
        print(f"{pretty_print_n(2,op)}\n")

    # for some reason I always need to track the number of sorts, I need to find
    # a cleanway to enuemerate through the stuff cleanly
    for chunk in enumerate_n_sort(2,3):
        print(f"check the stupid backtracking {chunk}\n")

    for chunk in enumerate_n_sort(2,3):
        if chunk:
            for theory in chunk:
                print(f"{pretty_print_n(2,theory)}\n")



if __name__ == "__main__":
    main()
