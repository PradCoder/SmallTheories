# try 1 sorted generation
# try 1 sorted equation using pop (bottom up), push_top (top down)
# and other expression assembler operations

from itertools import chain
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

def enumerate_n_sort(num_sorts : int, num_arity: int) -> list[list[int]]:
    #two sorts to count down and mix and match
    big_lst = []
    def backtrack_create_op(lst,r):
        if r > 0:
            for i in range(1,num_sorts+1):
                backtrack_create_op(lst+[i],r-1)
        else:
            big_lst.append(lst)
            # okay so thinking through backtracking is actually helpful
            # operation[[types on the arity],[return type]]
    backtrack_create_op([],num_arity+1) #num of args + return type (1)
    return big_lst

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
    return " -> ".join([name(t)] * (t + 1))

def pretty_print_one(ts: list[int]) -> str:
    sort = f"{name(0)} : type"
    ops = [f"{name(i + 1)} : {arrows(t)}" for i, t in enumerate(ts)]
    return "\n".join([sort, *ops])

def pretty_print_n(sorts: int,ts: list[int]) -> str:
    sort = [f"{name(i)} : type" for i in range(sorts)]
    ops = [f"{name(i + sorts)} : {arrows(t)}" for i, t in enumerate(ts)]
    return "\n".join([*sort, *ops])
# iterated theories
def iterate_theories(n) -> int:
    return 0

def main():
    n = int(input())
    print(sze([1,2,3]))
    print(enumerate_one_sort(5))
    for chunk in enumerate_chunks(5):
        for theory in chunk:
            print(f"{pretty_print_one(theory)}\n")
    print(enumerate_n_sort(2,3))
    for op in enumerate_n_sort(2,3):
        print(f"{pretty_print_n(2,op)}\n")


if __name__ == "__main__":
    main()
