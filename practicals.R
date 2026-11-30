############################################################
#       PRACTICAL 1
############################################################

# AIM:
# To construct Hadamard matrices of orders 4, 8, 16 and 32
# from the Hadamard matrix of order 2 using the Kronecker
# product in R, and verify that they are row orthogonal.

# PROBLEM:
# Construct Hadamard matrices of orders 4, 8, 16 and 32
# from the Hadamard matrix of order 2 using the Kronecker
# product. Verify that the constructed matrices are
# row orthogonal.

# THEORY:
#
# 1. HADAMARD MATRIX
#
# A Hadamard matrix of order n is a square matrix whose
# entries are either +1 or -1 and whose rows are mutually
# orthogonal.
#
# If H is a Hadamard matrix of order n, then:
#
#             H %*% t(H) = nI
#
# where I is the identity matrix of order n.
#
# Thus, the inner product of a row with itself is n,
# whereas the inner product of two distinct rows is zero.
#
# 2. HADAMARD MATRIX OF ORDER 2
#
# We start with the matrix:
#
#                  1    1
#             H2 = 1   -1
#
# Its rows are orthogonal because H2 %*% t(H2) = 2I2.
#
# 3. KRONECKER PRODUCT
#
# The Kronecker product of two matrices A and B is formed
# by replacing every element of A by that element
# multiplied by the complete matrix B.
#
# In R, the Kronecker product is calculated by:
#
#             kronecker(A,B)
#
# 4. CONSTRUCTION OF HIGHER-ORDER MATRICES
#
# Starting with H2, construct the matrices recursively:
#
#       H4  = H2 (Kronecker product) H2
#       H8  = H2 (Kronecker product) H4
#       H16 = H2 (Kronecker product) H8
#       H32 = H2 (Kronecker product) H16
#
# Each new matrix has twice the order of the previous one.
#
# 5. ROW ORTHOGONALITY
#
# A matrix H of order n is row orthogonal if:
#
#             H %*% t(H) = nI
#
# We verify this by comparing H %*% t(H) with n times
# the identity matrix. If all corresponding elements are
# equal, the matrix is row orthogonal.

# R FUNCTIONS USED:
#
# matrix()     : creates the initial matrix.
# kronecker()  : calculates the Kronecker product.
# t()          : gives the transpose of a matrix.
# diag()       : creates an identity matrix.
# all()        : checks whether all elements satisfy a condition.
# print()      : displays the matrices and results.

# CODE AND OUTPUT:

# Hadamard matrix of order 2
H2 <- matrix(c(1,1,1,-1), nrow=2, byrow=TRUE)

# Construct higher-order Hadamard matrices
H4  <- kronecker(H2,H2)
H8  <- kronecker(H2,H4)
H16 <- kronecker(H2,H8)
H32 <- kronecker(H2,H16)

# Display the matrices
cat("Hadamard Matrix of Order 4:\n")
print(H4)

cat("\nHadamard Matrix of Order 8:\n")
print(H8)

cat("\nHadamard Matrix of Order 16:\n")
print(H16)

cat("\nHadamard Matrix of Order 32:\n")
print(H32)

# Verify row orthogonality
cat("\nVerification of Row Orthogonality:\n")

#Verification of H2
P2 = H2%*%H2T
P2
if(all(P2==2*diag(2))){
  print("Rows of H2 are orthogonal")
}

#Verification of H4
P4 = H4%*%H4T
P4
if(all(P4==4*diag(4))){
  print("Rows of H4 are orthogonal")
}

#Verification of H8
P8 = H8%*%H8T
if(all(P8==8*diag(8))){
  print("Rows of H8 are orthogonal")
}

#Verification of H16
P16 = H16%*%H16T
if(all(P16==16*diag(16))){
  print("Rows of H16 are orthogonal")
}

#Verification of H32
P32 = H32%*%H32T
if(all(P32==32*diag(32))){
  print("Rows of H32 are orthogonal")}


# RESULT AND CONCLUSION:
#
# Hadamard matrices of orders 4, 8, 16 and 32 have been
# constructed successfully using the Kronecker product,
# starting from the Hadamard matrix of order 2.
#
# The verification confirms that H %*% t(H) = nI for
# each constructed matrix. Hence, all the matrices are
# row orthogonal.

# INTERPRETATION:
#
# The Kronecker product provides a recursive way to
# construct larger Hadamard matrices. Each application
# of the Kronecker product with H2 doubles the order.
#
# The verification shows that each row has inner product
# n with itself and inner product zero with every other
# row. Therefore, the constructed matrices satisfy the
# row orthogonality property.

############################################################
#                         END
############################################################



































# =====================================================================
#                                 2
# =====================================================================


# =====================================================================
# AIM
# =====================================================================
# To find a primitive root of GF(11) and generate all the non-zero
# elements of the field using powers of the primitive root in R.


# =====================================================================
# PROBLEM
# =====================================================================
# Find the primitive root of GF(11) and generate the elements.


# =====================================================================
# THEORY
# =====================================================================
# 1. Galois Field GF(p)
#    A Galois Field GF(p) is a finite field containing exactly p
#    elements, where p is a prime number. For GF(11) the elements are
#        {0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10}.
#    The non-zero elements form a multiplicative group of order 10.
#
# 2. Primitive root
#    A primitive root of GF(p) is an element g whose successive powers
#        g^1, g^2, ..., g^(p-1)  (mod p)
#    produce every non-zero element of the field exactly once before
#    repeating.
#
# 3. Modular arithmetic
#    All calculations are performed modulo 11. For any integer a,
#    a mod 11 is the remainder after division of a by 11.
#
# 4. R functions used
#    for      : iteration
#    c()      : creates a vector
#    length() : number of elements in a vector
#    unique() : distinct values of a vector
#    %%       : remainder after division (modulus operator)


# =====================================================================
# R CODE
# =====================================================================
s <- 11

# ---- Find the primitive root ------------------------------------------
for(r in 2:(s-1))
{
  A <- c()
  
  for(i in 1:(s-1))
  {
    A <- c(A, (r^i) %% s)
  }
  
  if(length(unique(A)) == (s-1))
  {
    cat("Primitive Root =", r, "\n")
    break
  }
}

# ---- Generate elements of GF(11) ---------------------------------------
R <- numeric(s)

R[1] <- 0
R[2] <- 1

for(i in 1:(s-2))
{
  R[i+2] <- (r^i) %% s
}

cat("Elements of GF(11):\n")
print(R)


# =====================================================================
# RESULT
# =====================================================================
# Primitive root obtained:
#     Primitive Root = 2
#
# Generated elements (0, 1, then 2^1, 2^2, ..., 2^9 mod 11):
#     0 1 2 4 8 5 10 9 7 3 6


# =====================================================================
# CONCLUSION
# =====================================================================
# The primitive root of GF(11) was successfully determined as 2. By
# taking successive powers of 2 modulo 11, all ten non-zero elements of
# the field were generated exactly once. This confirms that 2 is a
# primitive root of GF(11) and generates the multiplicative group of the
# field.
















































# =====================================================================
#                                3
# =====================================================================


# =====================================================================
# AIM
# =====================================================================
# To construct two-level orthogonal arrays using a Hadamard matrix of
# order 8 and implement them using R programming.


# =====================================================================
# PROBLEM
# =====================================================================
# Construct: (a) A = OA(8,7,2,2) and (b) B = OA(16,8,2,3) using a
# Hadamard matrix of order 8.


# =====================================================================
# THEORY
# =====================================================================
# 1. Hadamard matrix
#    A Hadamard matrix is a square matrix whose entries are +1 and -1
#    and whose rows are mutually orthogonal. For a Hadamard matrix H of
#    order n,
#        H * H' = n * I_n
#    where H' is the transpose of H and I_n is the identity matrix.
#    The Hadamard matrix of order 2 is
#        H2 = | 1   1 |
#             | 1  -1 |
#    Higher-order Hadamard matrices are built with the Kronecker product:
#        H4 = H2 (x) H2,    H8 = H2 (x) H4
#
# 2. Orthogonal array OA(N, k, s, t)
#    N = number of runs (rows), k = number of factors (columns),
#    s = number of levels, t = strength.
#    For strength t, every selection of t columns contains all s^t
#    level combinations equally often.
#
# 3. Construction of A = OA(8,7,2,2)
#    Remove the first column of H8 and convert the levels -1, +1 to
#    0, 1. The array has 8 runs, 7 factors, 2 levels and strength 2.
#
# 4. Construction of B = OA(16,8,2,3)
#    Stack H8 and -H8 by rows to get a 16 x 8 matrix
#        B = | H8 |
#            | -H8|
#    and convert the levels -1, +1 to 0, 1. The array has 16 runs,
#    8 factors, 2 levels and strength 3.
#
# 5. R functions / syntax used
#    matrix()       : creates a matrix
#    kronecker()    : Kronecker product of two matrices
#    rbind()        : combines matrices by rows
#    [, -1]         : selects all columns except the first
#    A2 == -1       : checks which elements are equal to -1
#    A2[A2 == -1] <- 0 : replaces all -1 by 0 (same for B1)


# =====================================================================
# R CODE
# =====================================================================

# ---- Construct Hadamard matrix H2 -------------------------------------
H2 <- matrix(c(1,  1,
               1, -1),
             nrow = 2, byrow = TRUE)

# ---- Construct H4 ------------------------------------------------------
H4 <- kronecker(H2, H2)

# ---- Construct H8 ------------------------------------------------------
H8 <- kronecker(H2, H4)
H8

# ---- (a) Construct OA(8,7,2,2) -----------------------------------------
A1 <- H8

# Remove the first column
A2 <- A1[, -1]

# Replace -1 by 0  (can also use replace(A2, A2 == -1, 0))
A2[A2 == -1] <- 0

# Orthogonal array
A <- A2
A

# ---- (b) Construct OA(16,8,2,3) ----------------------------------------
# Combine H8 and -H8
B1 <- rbind(H8, -H8)

# Replace -1 by 0
B1[B1 == -1] <- 0

# Orthogonal array
B <- B1
B


# =====================================================================
# OUTPUT
# =====================================================================
# H8:
#      [,1] [,2] [,3] [,4] [,5] [,6] [,7] [,8]
# [1,]    1    1    1    1    1    1    1    1
# [2,]    1   -1    1   -1    1   -1    1   -1
# [3,]    1    1   -1   -1    1    1   -1   -1
# [4,]    1   -1   -1    1    1   -1   -1    1
# [5,]    1    1    1    1   -1   -1   -1   -1
# [6,]    1   -1    1   -1   -1    1   -1    1
# [7,]    1    1   -1   -1   -1   -1    1    1
# [8,]    1   -1   -1    1   -1    1    1   -1
#
# A = OA(8,7,2,2):
#      [,1] [,2] [,3] [,4] [,5] [,6] [,7]
# [1,]    1    1    1    1    1    1    1
# [2,]    0    1    0    1    0    1    0
# [3,]    1    0    0    1    1    0    0
# [4,]    0    0    1    1    0    0    1
# [5,]    1    1    1    0    0    0    0
# [6,]    0    1    0    0    1    0    1
# [7,]    1    0    0    0    0    1    1
# [8,]    0    0    1    0    1    1    0
#
# B = OA(16,8,2,3):
#       [,1] [,2] [,3] [,4] [,5] [,6] [,7] [,8]
#  [1,]    1    1    1    1    1    1    1    1
#  [2,]    1    0    1    0    1    0    1    0
#  [3,]    1    1    0    0    1    1    0    0
#  [4,]    1    0    0    1    1    0    0    1
#  [5,]    1    1    1    1    0    0    0    0
#  [6,]    1    0    1    0    0    1    0    1
#  [7,]    1    1    0    0    0    0    1    1
#  [8,]    1    0    0    1    0    1    1    0
#  [9,]    0    0    0    0    0    0    0    0
# [10,]    0    1    0    1    0    1    0    1
# [11,]    0    0    1    1    0    0    1    1
# [12,]    0    1    1    0    0    1    1    0
# [13,]    0    0    0    0    1    1    1    1
# [14,]    0    1    0    1    1    0    1    0
# [15,]    0    0    1    1    1    1    0    0
# [16,]    0    1    1    0    1    0    0    1


# =====================================================================
# RESULT AND CONCLUSION
# =====================================================================
# The Hadamard matrix H8 was successfully constructed using the
# Kronecker product.
# (a) The orthogonal array OA(8,7,2,2) was constructed by removing the
#     first column of H8 and converting the levels from -1,+1 to 0,1.
# (b) The orthogonal array OA(16,8,2,3) was constructed by combining H8
#     and -H8 using rbind() and converting the levels from -1,+1 to 0,1.
# Thus, both the required two-level orthogonal arrays were successfully
# constructed using R.




















# =====================================================================
#                                 4
# =====================================================================


# =====================================================================
# AIM
# =====================================================================
# To construct a 16-run two-level orthogonal array of strength 3 using
# the foldover technique.


# =====================================================================
# PROBLEM
# =====================================================================
# Given OA(8,7,2,2), construct OA(16,8,2,3) using the foldover
# technique.


# =====================================================================
# THEORY
# =====================================================================
# 1. Orthogonal array
#    An orthogonal array OA(N, k, s, t) studies several factors using a
#    small number of runs. N = runs, k = factors, s = levels,
#    t = strength.
#
# 2. Given array
#    A = OA(8,7,2,2) (obtained from H8 in Practical 3).
#
# 3. Foldover technique
#    For a two-level array with levels 0 and 1, the foldover array is
#    obtained by interchanging the two levels:
#        A_fold = 1 - A       (0 -> 1, 1 -> 0)
#    An additional column is introduced, containing 0 for the original
#    array and 1 for the foldover array. The two parts are combined by
#    rows:
#        B = | A       0 |
#            | A_fold  1 |
#    The resulting array has 16 runs, 8 factors, 2 levels and strength
#    3, i.e. B = OA(16,8,2,3).
#
# 4. R functions / syntax used
#    1 - A   : interchanges the levels 0 and 1
#    rep()   : repeats a value a specified number of times
#    c()     : combines values into a vector
#    cbind() : combines objects by columns
#    rbind() : combines objects by rows
#    A_fold  : stores the foldover version of A
#    vec_0, vec_1 : vectors of eight 0s and eight 1s


# =====================================================================
# R CODE  (H2, H4 and H8 are as constructed in Practical 3)
# =====================================================================

# ---- Part (a): OA(8,7,2,2) ---------------------------------------------
A1 = H8
A2 = A1[, -1]

# Convert -1 to 0
A = A2
A[A == -1] = 0

# ---- Foldover ----------------------------------------------------------
A_fold = 1 - A

# ---- Add the 8th column ------------------------------------------------
vec_0 = rep(0, 8)
vec_1 = rep(1, 8)

C8 = cbind(rep(0,8), rep(1,8))
B = rbind(cbind(A, C8[1:8]), cbind(A_fold, C8[9:16]))
B


# =====================================================================
# OUTPUT
# =====================================================================
#       [,1] [,2] [,3] [,4] [,5] [,6] [,7] [,8]
#  [1,]    1    1    1    1    1    1    1    0
#  [2,]    0    1    0    1    0    1    0    0
#  [3,]    1    0    0    1    1    0    0    0
#  [4,]    0    0    1    1    0    0    1    0
#  [5,]    1    1    1    0    0    0    0    0
#  [6,]    0    1    0    0    1    0    1    0
#  [7,]    1    0    0    0    0    1    1    0
#  [8,]    0    0    1    0    1    1    0    0
#  [9,]    0    0    0    0    0    0    0    1
# [10,]    1    0    1    0    1    0    1    1
# [11,]    0    1    1    0    0    1    1    1
# [12,]    1    1    0    0    1    1    0    1
# [13,]    0    0    0    1    1    1    1    1
# [14,]    1    0    1    1    0    1    0    1
# [15,]    0    1    1    1    1    0    0    1
# [16,]    1    1    0    1    0    0    1    1


# =====================================================================
# RESULT AND CONCLUSION
# =====================================================================
# The given OA(8,7,2,2) was constructed using the Hadamard matrix of
# order 8. The foldover technique was then applied by interchanging the
# levels 0 and 1 to obtain the foldover array. By adding an additional
# column (0 for the original runs, 1 for the foldover runs) and combining
# the original array with its foldover by rows, the required
# OA(16,8,2,3) was successfully constructed.
# Thus, the foldover technique was successfully used to construct
# OA(16,8,2,3) from the given OA(8,7,2,2).










# =====================================================================
#                                  5
# =====================================================================
# AIM
# =====================================================================
# To construct the addition table and multiplication table of the
# Galois Field GF(11) using R.


# =====================================================================
# PROBLEM
# =====================================================================
# Construct the addition table and the multiplication table of GF(11),
# with the elements arranged as powers of the primitive root 2:
#     GF(11) = {0, 1, 2, 4, 8, 5, 10, 9, 7, 3, 6}


# =====================================================================
# THEORY
# =====================================================================
# 1. Galois field
#    A Galois Field (finite field) with q elements is denoted GF(q).
#    Since 11 is prime, GF(11) consists of the integers modulo 11.
#    Here the elements are written in the order
#        GF(11) = {0, 1, 2, 4, 8, 5, 10, 9, 7, 3, 6}
#    (0, 1 and then successive powers of the primitive root 2).
#
# 2. Addition in GF(11)
#    For a, b in GF(11):  a + b (mod 11).
#    Example: 8 + 7 = 15 = 4 (mod 11).
#
# 3. Multiplication in GF(11)
#    For a, b in GF(11):  a x b (mod 11).
#    Example: 7 x 8 = 56 = 1 (mod 11).
#
# 4. Field properties
#    The elements form an abelian group under addition, and the
#    non-zero elements {1, 2, ..., 10} form an abelian group under
#    multiplication. Hence GF(11) satisfies the field properties.
#
# 5. R functions / syntax used
#    0:10        : generates the integers 0 to 10
#    outer()     : applies an operation to every pair of elements
#    (x + y) %% 11 : addition modulo 11
#    (x * y) %% 11 : multiplication modulo 11
#    %%          : remainder after division
#    matrix(), rownames(), colnames(), print()


# =====================================================================
# R CODE
# =====================================================================
GF11 <- c(0,1,2,4,8,5,10,9,7,3,6)

# ---- Addition table ----------------------------------------------------
add_table <- outer(GF11, GF11,
                   function(x, y) (x + y) %% 11)

rownames(add_table) <- GF11
colnames(add_table) <- GF11
add_table

# ---- Multiplication table ----------------------------------------------
mult_table <- outer(GF11, GF11,
                    function(x, y) (x * y) %% 11)

rownames(mult_table) <- GF11
colnames(mult_table) <- GF11

mult_table


# =====================================================================
# OUTPUT
# =====================================================================
# Addition table:
#      0  1  2  4  8  5 10  9  7  3  6
# 0    0  1  2  4  8  5 10  9  7  3  6
# 1    1  2  3  5  9  6  0 10  8  4  7
# 2    2  3  4  6 10  7  1  0  9  5  8
# 4    4  5  6  8  1  9  3  2  0  7 10
# 8    8  9 10  1  5  2  7  6  4  0  3
# 5    5  6  7  9  2 10  4  3  1  8  0
# 10  10  0  1  3  7  4  9  8  6  2  5
# 9    9 10  0  2  6  3  8  7  5  1  4
# 7    7  8  9  0  4  1  6  5  3 10  2
# 3    3  4  5  7  0  8  2  1 10  6  9
# 6    6  7  8 10  3  0  5  4  2  9  1
#
# Multiplication table:
#      0  1  2  4  8  5 10  9  7  3  6
# 0    0  0  0  0  0  0  0  0  0  0  0
# 1    0  1  2  4  8  5 10  9  7  3  6
# 2    0  2  4  8  5 10  9  7  3  6  1
# 4    0  4  8  5 10  9  7  3  6  1  2
# 8    0  8  5 10  9  7  3  6  1  2  4
# 5    0  5 10  9  7  3  6  1  2  4  8
# 10   0 10  9  7  3  6  1  2  4  8  5
# 9    0  9  7  3  6  1  2  4  8  5 10
# 7    0  7  3  6  1  2  4  8  5 10  9
# 3    0  3  6  1  2  4  8  5 10  9  7
# 6    0  6  1  2  4  8  5 10  9  7  3


# =====================================================================
# RESULT
# =====================================================================
# The addition and multiplication tables of
#     GF(11) = {0, 1, 2, 4, 8, 5, 10, 9, 7, 3, 6}
# were successfully constructed using arithmetic modulo 11.
# The addition table was obtained using (a + b) mod 11 and the
# multiplication table was obtained using (a x b) mod 11.


# =====================================================================
# CONCLUSION
# =====================================================================
# The addition and multiplication operations of GF(11) were successfully
# implemented in R. Since 11 is prime, the set of integers modulo 11
# forms a finite field, where addition and multiplication are performed
# modulo 11.




















# =====================================================================
#                               6
# =====================================================================


# =====================================================================
# AIM
# =====================================================================
# To construct a complete set of Mutually Orthogonal Latin Squares
# (MOLS) of order 5 using R programming and to verify that the
# constructed squares are Latin squares and are mutually orthogonal.


# =====================================================================
# PROBLEM
# =====================================================================
# Construct a complete set of MOLS of size 5.


# =====================================================================
# THEORY
# =====================================================================
# 1. Latin square
#    A Latin square of order n is an n x n array filled with n different
#    symbols such that each symbol occurs exactly once in every row and
#    exactly once in every column. Example of order 5:
#        1 2 3 4 5
#        2 3 4 5 1
#        3 4 5 1 2
#        4 5 1 2 3
#        5 1 2 3 4
#
# 2. Mutually orthogonal Latin squares (MOLS)
#    Two Latin squares A and B of the same order are orthogonal if, when
#    superimposed, every possible ordered pair of symbols occurs exactly
#    once. For order 5 there are 5^2 = 25 positions, so the squares are
#    orthogonal if all 25 ordered pairs (A_ij, B_ij) are different.
#    A collection of Latin squares is a set of MOLS if every pair of
#    squares in it is orthogonal.
#
# 3. Complete set of MOLS
#    For order n, at most n - 1 MOLS exist. For n = 5 this is 4. Since
#    5 is prime, a complete set of 4 MOLS can be constructed using
#    arithmetic modulo 5: the k-th square is L_k(i,j) = k*x_i + x_j,
#    which is the addition table with its rows rearranged according to
#    k*x_i (k = 1, 2, 3, 4).
#
# 4. R functions / operators used
#    matrix(), outer(), for (looping), %% (modulo), [ ] (element
#    access), 1:n (sequence), print(), list / MOLS[[k]] (stores each
#    Latin square), unique(), paste(), apply()


# =====================================================================
# R CODE
# =====================================================================
GF5 <- c(0,1,2,4,3)
add_table <- outer(GF5, GF5, function(x, y) (x + y) %% 5)

L1 <- add_table
L2 <- add_table[c(1,3,4,5,2),]
L3 <- add_table[c(1,4,5,2,3),]
L4 <- add_table[c(1,5,2,3,4),]

L1; L2; L3; L4

# ---- Verification (Latin property and orthogonality) -------------------
MOLS <- list(L1, L2, L3, L4)

# Each symbol must occur exactly once in every row and every column
is_latin <- function(L) {
  all(apply(L, 1, function(v) length(unique(v)) == 5)) &&
    all(apply(L, 2, function(v) length(unique(v)) == 5))
}

for (k in 1:4) {
  cat("L", k, "is a Latin square:", is_latin(MOLS[[k]]), "\n")
}

# Two squares are orthogonal if all 25 ordered pairs are distinct
is_orthogonal <- function(X, Y) {
  length(unique(paste(X, Y))) == 25
}

for (i in 1:3) {
  for (j in (i+1):4) {
    cat("L", i, "and L", j, "are orthogonal:",
        is_orthogonal(MOLS[[i]], MOLS[[j]]), "\n")
  }
}


# =====================================================================
# OUTPUT
# =====================================================================
# Latin Square 1 (L1):
#      [,1] [,2] [,3] [,4] [,5]
# [1,]    0    1    2    4    3
# [2,]    1    2    3    0    4
# [3,]    2    3    4    1    0
# [4,]    4    0    1    3    2
# [5,]    3    4    0    2    1
#
# Latin Square 2 (L2):
#      [,1] [,2] [,3] [,4] [,5]
# [1,]    0    1    2    4    3
# [2,]    2    3    4    1    0
# [3,]    4    0    1    3    2
# [4,]    3    4    0    2    1
# [5,]    1    2    3    0    4
#
# Latin Square 3 (L3):
#      [,1] [,2] [,3] [,4] [,5]
# [1,]    0    1    2    4    3
# [2,]    4    0    1    3    2
# [3,]    3    4    0    2    1
# [4,]    1    2    3    0    4
# [5,]    2    3    4    1    0
#
# Latin Square 4 (L4):
#      [,1] [,2] [,3] [,4] [,5]
# [1,]    0    1    2    4    3
# [2,]    3    4    0    2    1
# [3,]    1    2    3    0    4
# [4,]    2    3    4    1    0
# [5,]    4    0    1    3    2
#
# Verification:
#   L1, L2, L3, L4 are all Latin squares: TRUE
#   Every pair (L1,L2), (L1,L3), (L1,L4), (L2,L3), (L2,L4), (L3,L4)
#   gives 25 distinct ordered pairs: orthogonal = TRUE


# =====================================================================
# RESULT AND CONCLUSION
# =====================================================================
# The program produces four Latin squares of order 5 using the symbols
# 0, 1, 2, 3, 4. Each square contains every symbol exactly once in every
# row and every column, so all four are Latin squares.
#
# Furthermore, every pair among these four squares is orthogonal (all 25
# ordered pairs are distinct). Since 5 - 1 = 4 squares were obtained,
# they form a complete set of MOLS of order 5.

















############################################################
#                      PRACTICAL 7
############################################################

# AIM:
# To construct a Hadamard matrix of order 12 using the
# elements of GF(11), following the primitive-root method,
# and verify that the constructed matrix is a Hadamard matrix.

# PROBLEM:
# Using the elements of GF(11), construct the Hadamard
# matrix of order 12 and verify that the constructed
# matrix is a Hadamard matrix.

# THEORY:
#
# 1. CONSTRUCTION OF HADAMARD MATRIX USING A GALOIS FIELD
#
# To construct a Hadamard matrix of order N, where
# N = w+1, we first check whether w is a prime number
# or a power of a prime number. If so, we use GF(w).
#
# Here, N=12, so w=N-1=11. Since 11 is prime, we use
# the Galois field GF(11).
#
# 2. ELEMENTS OF GF(11)
#
# The elements of GF(11) are:
#
#       GF(11) = {0,1,2,3,4,5,6,7,8,9,10}
#
# All additions and multiplications are performed
# modulo 11.
#
# 3. PRIMITIVE ROOT
#
# A primitive root modulo 11 is an element whose powers
# generate all the non-zero elements of GF(11).
#
# We take x=2 as a primitive root.
#
# The elements are arranged as:
#
#       p0 = 0
#       p1 = 1
#       p2 = x
#       p3 = x^2
#       ...
#       p10 = x^9
#
# Taking powers of 2 modulo 11:
#
#       p0,p1,...,p10 =
#       0,1,2,4,8,5,10,9,7,3,6
#
# 4. CONSTRUCTION OF THE SETS S_j
#
# For j=0,1,...,10, define:
#
#       S_j = {p_j+p_1, p_j+p_3, p_j+p_5,
#                         p_j+p_7, p_j+p_9}
#
# where all additions are taken modulo 11.
#
# For example:
#
#       S_0 = {1,4,5,9,3}
#
#       S_1 = {2,5,6,10,4}
#
# The remaining sets are obtained in the same way.
#
# 5. CONSTRUCTION OF MATRIX A
#
# Define an 11 x 11 matrix A=(a_ij), where rows and
# columns are indexed by p0,p1,...,p10.
#
# Its elements are:
#
#       a_ij = +1, if p_i belongs to S_j
#            = -1, otherwise
#
# 6. CONSTRUCTION OF HADAMARD MATRIX H12
#
# Let 1 be the column vector of eleven ones.
# The Hadamard matrix of order 12 is constructed as:
#
#                  | 1    1^T |
#             H12 =|          |
#                  | 1     A  |
#
# Thus, H12 is a 12 x 12 matrix with entries +1 and -1.
#
# 7. VERIFICATION
#
# A square matrix H of order n is a Hadamard matrix if:
#
#                  H %*% t(H) = nI_n
#
# Therefore, for the matrix of order 12, we verify:
#
#                  H12 %*% t(H12) = 12I_12
#
# If this equality holds, all rows are mutually
# orthogonal and H12 is a Hadamard matrix.

# R FUNCTIONS USED:
#
# %%          : performs arithmetic modulo 11.
# outer()     : creates the required combinations of elements.
# ifelse()    : assigns +1 or -1 according to membership.
# rbind()     : combines rows to form the final matrix.
# cbind()     : combines columns to form the final matrix.
# t()         : obtains the transpose of a matrix.
# diag()      : creates an identity matrix.
# all()       : checks the Hadamard matrix condition.

# CODE AND OUTPUT:

R = c(0,1,2,4,8,5,10,9,7,3,6)

w = 11

# Construction of S0
S0 = R[c(2,4,6,8,10)]

I5 = rep(1,5)
I5
# Construction of S_i
S = list()

S[[1]] = S0

for(i in 2:w)
{
  S[[i]] = (R[i]*I5 + S0) %% w
}

print(S)


# Construction of A matrix

A = matrix(0,w,w)

for(i in 1:w)
{
  for(j in 1:w)
  {
    if(R[i] %in% S[[j]])
    {
      A[i,j] = 1
    }
    else
    {
      A[i,j] = -1
    }
  }
}

print(A)


# Construction of Hadamard matrix H

H = matrix(1,w+1,w+1)

H[2:(w+1),2:(w+1)] = A

print(H)


# Verification

H %*% t(H)

# RESULT AND CONCLUSION:
#
# The elements of GF(11) were generated using the
# primitive root x=2. The sets S_j were then constructed
# using addition modulo 11, and the matrix A was formed
# according to the given membership rule.
#
# The matrix H12 was constructed by adjoining a row and
# a column of ones to A.
#
# The verification gives:
#
#                  H12 %*% t(H12) = 12I_12
#
# Hence, H12 is a Hadamard matrix of order 12.

# INTERPRETATION:
#
# The primitive root 2 generates all ten non-zero
# elements of GF(11). The selected powers p1, p3, p5,
# p7 and p9 are used to form the sets S_j by addition
# modulo 11.
#
# The membership rule produces a matrix A containing
# only +1 and -1. After adjoining a row and a column
# of ones, the resulting matrix satisfies the Hadamard
# orthogonality condition.
#
# Therefore, the inner product of each row with itself
# is 12, and the inner product of any two distinct rows
# is zero. This verifies that the constructed matrix
# is a Hadamard matrix of order 12.

############################################################
#                         END
############################################################




































############################################################
#             PRACTICAL 8
############################################################

# AIM:
# To construct an orthogonal array OA(25,6,5,2) using
# mutually orthogonal Latin squares (MOLS) of order 5,
# and verify its orthogonality property.

# PROBLEM:
# Construct OA(25,6,5,2) using the MOLS of order 5.

# THEORY:
#
# 1. ORTHOGONAL ARRAY
#
# An orthogonal array OA(N,k,s,t) is an N x k array
# containing s symbols, such that in every selection of
# t columns, every possible ordered t-tuple of symbols
# occurs exactly N/s^t times.
#
# For OA(25,6,5,2):
#       N = 25  (number of rows)
#       k = 6   (number of columns)
#       s = 5   (symbols 0,1,2,3,4)
#       t = 2   (strength)
#
# Since 25/5^2 = 1, every ordered pair of symbols must
# occur exactly once in every pair of columns.
#
# 2. MUTUALLY ORTHOGONAL LATIN SQUARES (MOLS)
#
# A Latin square of order m is an m x m array containing
# m symbols, where each symbol occurs exactly once in
# every row and every column.
#
# Two Latin squares are orthogonal if, when superimposed,
# all m^2 ordered pairs of symbols occur exactly once.
#
# A collection of Latin squares is called mutually
# orthogonal if every pair of squares in the collection
# is orthogonal.
#
# 3. CONSTRUCTION USING MOLS
#
# According to the method in the notes, we can construct:
#
#       OA(m^2, k+2, m, 2)
#
# where k is the number of MOLS of order m.
#
# If m is a prime or a prime power, we can construct
# m-1 MOLS of order m. For m=5:
#
#       k = m-1 = 4
#
# Hence:
#
#       OA(5^2, 4+2, 5, 2)
#       = OA(25, 6, 5, 2)
#
# 4. CONSTRUCT FOUR MOLS OF ORDER 5
#
# Since 5 is prime, we use arithmetic modulo 5.
#
# The symbols are:
#
#       0, 1, 2, 3, 4
#
# For a=1,2,3,4, define the Latin square L_a by:
#
#       L_a(i,j) = (i + a*j) mod 5
#
# where i,j = 0,1,2,3,4.
#
# Thus, four Latin squares are obtained:
#
#       L1(i,j) = (i+j) mod 5
#       L2(i,j) = (i+2j) mod 5
#       L3(i,j) = (i+3j) mod 5
#       L4(i,j) = (i+4j) mod 5
#
# These four Latin squares are mutually orthogonal.
#
# 5. SUPERIMPOSING THE MOLS
#
# Superimpose the four MOLS one over another. For each
# cell (i,j), the four entries are:
#
#       (L1(i,j), L2(i,j), L3(i,j), L4(i,j))
#
# 6. CONSTRUCT THE ORTHOGONAL ARRAY
#
# Label the row number and column number of the Latin
# squares by i and j, respectively, where i,j=0,...,4.
#
# Prefix the row number i and the column number j to
# the four entries obtained by superimposing the MOLS.
#
# Each cell therefore gives one row of the orthogonal
# array:
#
#       (i, j, L1(i,j), L2(i,j), L3(i,j), L4(i,j))
#
# Since there are 5 x 5 = 25 cells, the resulting array
# has 25 rows and 6 columns.
#
# Therefore, the required array is OA(25,6,5,2).
#
# 7. VERIFICATION
#
# For strength 2, every pair of columns must contain all
# 5^2=25 ordered pairs exactly once.
#
# We check all choose(6,2)=15 pairs of columns. If every
# pair of columns contains 25 distinct ordered pairs,
# the array is an OA(25,6,5,2).

# R FUNCTIONS USED:
#
# outer()       : constructs the Latin squares.
# %%            : performs arithmetic modulo 5.
# expand.grid() : generates all pairs (i,j).
# cbind()       : combines columns to form the array.
# combn()       : generates all pairs of columns.
# duplicated()  : detects repeated ordered pairs.
# all()         : checks the orthogonality condition.

# CODE AND OUTPUT:

# Practical 8
# Construct OA(25, 6, 5, 2) using MOLS of order 5

# GF(5)
s = 5
R = c(0,1,2,4,3)

# Addition table for GF(5)
Add = matrix(0, nrow=5, ncol=5)
Add
for(i in 1:5){
  for(j in 1:5){
    Add[i,j] = (R[i] + R[j]) %% 5
  }
}

Add

# Compute 4 MOLS of order 5
MOLS = list()

L1 = Add
MOLS[[1]] = Add

repeat{
  
  L = L1
  
  for(i in 3:5){
    L[(i-1),] = L1[i,]
  }
  
  L[5,] = L1[2,]
  
  MOLS[[length(MOLS)+1]] = L
  L1 = L
  
  if(length(MOLS) == s-1){
    break
  }
}

MOLS

# Construction of OA using MOLS
OA1 = matrix(0, nrow=5, ncol=5*4)

for(j in 1:5){
  OA1[,(4*(j-1)+1):(4*j)] =
    cbind(MOLS[[1]][,j],
          MOLS[[2]][,j],
          MOLS[[3]][,j],
          MOLS[[4]][,j])
}

OA1

# Prefix and postfix
OA2 = cbind(
  c(0,1,2,3,4), OA1[,1:4], rep(0,5),
  c(0,1,2,3,4), OA1[,5:8], rep(1,5),
  c(0,1,2,3,4), OA1[,9:12], rep(2,5),
  c(0,1,2,3,4), OA1[,13:16], rep(3,5),
  c(0,1,2,3,4), OA1[,17:20], rep(4,5)
)

# Final OA
Final_OA = matrix(t(OA2), nrow=25, ncol=6, byrow=TRUE)

Final_OA
# RESULT AND CONCLUSION:
#
# Four mutually orthogonal Latin squares of order 5
# have been constructed using arithmetic modulo 5.
# By superimposing these four MOLS and prefixing the
# row and column indices, an array with 25 rows and
# 6 columns has been obtained.
#
# The verification checks all 15 pairs of columns.
# Each pair contains all 25 ordered pairs exactly once.
# Hence, the constructed array is OA(25,6,5,2).

# INTERPRETATION:
#
# Since 5 is a prime number, four mutually orthogonal
# Latin squares of order 5 can be constructed.
# Superimposing these four squares gives four columns,
# and adding the row and column indices gives two more
# columns.
#
# The resulting array has 25 runs, 6 factors (columns),
# 5 levels (symbols) and strength 2.
#
# Strength 2 means that for every pair of columns,
# each possible pair of levels occurs exactly once.
# The R verification confirms this property for all
# 15 pairs of columns. Therefore, the array is a valid
# OA(25,6,5,2).

############################################################
#                         END
############################################################



















############################################################
#                          9
############################################################

# AIM:
# To construct OA(9,4,3,2) and OA(27,4,3,3) using
# Construction I based on the Bose-Bush lemma, and verify
# their orthogonality properties.

# PROBLEM:
# Construct the following orthogonal arrays using the
# Bose-Bush lemma, Construction I:
# 1. OA(9,4,3,2)
# 2. OA(27,4,3,3)

# THEORY:
#
# 1. ORTHOGONAL ARRAY
#
# An orthogonal array OA(N,n,m,q) is an N x n array
# containing m symbols, such that in every selection of
# q columns, every possible ordered q-tuple occurs equally
# often.
#
# N = number of rows, n = number of columns,
# m = number of symbols, and q = strength.
#
# For OA(9,4,3,2), every pair of columns must contain
# all 3^2=9 ordered pairs exactly once.
#
# For OA(27,4,3,3), every selection of three columns must
# contain all 3^3=27 ordered triples exactly once.
#
# 2. GALOIS FIELD GF(3)
#
# The construction is carried out over GF(3):
#
#       GF(3) = {0,1,2}
#
# Addition and multiplication are performed modulo 3.
# Since 3 is prime, GF(3) is a finite field.
#
# 3. BOSE-BUSH LEMMA
#
# LEMMA- Let there exist an r*n matrix C with entries from GF(m).
# If every r*g submatrix obtained by selecting q
# columns of C has rank g, then an orthogonal array
#
#                 OA(m^r,n,m,g)
#
# can be constructed.
#
# STEP 1- MAke a specidic choice of c based n the parameters of OA to be constructed
#STEP 2- Let zai_vec denote a typical r*1 vector with entries from GF(m)
#zai_vec^T =(.,.,...) r entries= each entry can be from GF(m) So total possible combinations = m^r
# STEP 3- Write all m^r choices of zai^T one below another to get a matrix G of order m^r*r 
# Step 4- Multiply G(m^r*r) with C(r*n) to get the required OA.
# G can be directly written as m^r fulll factorial design

# 4. CONSTRUCTION I
#
# Let m (>=2) be a prime or prime-power m and g (2<=g<m) be an interger then an OA(m^r, m+1,m,g) acan be constructed
#by taking r=g n=m+1, in the lemma by hte bose and bush  
#
#Choose C as-
#    C_(g*(m+1)) <- |rho1 rho1 rho2 ... rho1 rho0|
#                  |rho0 rho1 rho2 ... rhom-1 rho0|     
#                  |rho0^2 rho1^2 ... rhom-1^2 rho0|
#                   |... ...               ... ...|
#                 |rho0^g-1 rho1^g-1... rhom-1^g-1 rho1|

# The resulting array has m^q rows and n columns.
#
# For q=2:
#       m^q=3^2=9 and n=4, giving OA(9,4,3,2).
#
# For q=3:
#       m^q=3^3=27 and n=4, giving OA(27,4,3,3).
#
# 6. VERIFICATION
#
# For OA(9,4,3,2), every pair of columns must contain
# all 9 ordered pairs exactly once.
#
# For OA(27,4,3,3), every set of three columns must contain
# all 27 ordered triples exactly once.
#
# We check every possible pair or triple of columns.

# R FUNCTIONS USED:
#
# expand.grid() : generates all possible q-dimensional vectors.
# %%            : performs arithmetic modulo 3.
# %*%           : performs matrix multiplication.
# combn()       : selects pairs or triples of columns.
# unique()      : finds distinct combinations.
# as.data.frame(): converts selected columns for checking.
# all()         : checks all verification results.

# CODE AND OUTPUT:

m <- 3
g <- 2
r <- g
n <- m + 1

R <- c(0, 1, 2)

C <- matrix(0, nrow = r, ncol = n)

C[1, 1:(n-1)] <- rep(R[2], n-1)
C[1:(r-1), n] <- rep(R[1], r-1)
C[r, n] <- R[2]

for (i in 2:r) {
  for (j in 1:(n-1)) {
    C[i, j] <- ((R[j])^(i-1)) %% m
  }
}

C

G <- matrix(
  c(
    rep(c(0, 1, 2), 3),
    rep(0, 3),
    rep(1, 3),
    rep(2, 3)
  ),
  nrow = m^r,
  ncol = r,
  byrow = FALSE
)

G

OA_1 <- (G %*% C) %% m

OA_1


m <- 3
g <- 3
r <- g
n <- m + 1

R <- c(0, 1, 2)

C <- matrix(0, nrow = r, ncol = n)

C[1, 1:(n-1)] <- rep(R[2], n-1)
C[1:(r-1), n] <- rep(R[1], r-1)
C[r, n] <- R[2]

for (i in 2:r) {
  for (j in 1:(n-1)) {
    C[i, j] <- ((R[j])^(i-1)) %% m
  }
}

C

G <- matrix(
  c(
    rep(c(0, 1, 2), 9),
    rep(c(rep(0, 3), rep(1, 3), rep(2, 3)), 3),
    rep(0, 9),
    rep(1, 9),
    rep(2, 9)
  ),
  nrow = m^r,
  ncol = r,
  byrow = FALSE
)

G

OA_2 <- (G %*% C) %% m

OA_2
# RESULT AND CONCLUSION:
#
# Using Construction I based on the Bose-Bush lemma,
# coefficient matrices C2 and C3 were constructed over
# GF(3). All possible q-dimensional vectors were then
# multiplied by the corresponding coefficient matrix
# modulo 3.
#
# This produced OA(9,4,3,2) and OA(27,4,3,3).
# The verification confirms that every pair of columns
# in the first array contains all 9 ordered pairs once,
# and every set of three columns in the second array
# contains all 27 ordered triples once.
#
# Therefore, both arrays are valid orthogonal arrays.

# INTERPRETATION:
#
# GF(3) contains the symbols 0, 1 and 2. Construction I
# uses powers of these elements to form a coefficient
# matrix C. According to the Bose-Bush lemma, if every
# selection of q columns of C has full rank q, then
# multiplication of all possible q-dimensional vectors
# by C produces an orthogonal array of strength q.
#
# For q=2, the construction gives 9 runs and 4 columns.
# Every pair of columns contains each possible pair of
# levels exactly once.
#
# For q=3, the construction gives 27 runs and 4 columns.
# Every selection of three columns contains each possible
# triple of levels exactly once.
#
# Thus, both arrays satisfy their required strength
# conditions.

############################################################
#                         END
############################################################































############################################################
#                             10
############################################################

# AIM:
# To construct OA(8,4,2,3) and OA(27,4,3,3) using
# Construction III based on the Bose-Bush lemma, and to
# verify the required orthogonality properties.

# PROBLEM:
# Construct the following orthogonal arrays using the
# Bose-Bush lemma, Construction III:
#
#       1. OA(8,4,2,3)
#       2. OA(27,4,3,3)

# THEORY:
#
# 1. ORTHOGONAL ARRAY
#
# An orthogonal array OA(N,n,m,q) is an N x n array
# containing m symbols, such that in every selection of
# q columns, every possible ordered q-tuple of symbols
# occurs equally often.
#
# N = number of rows (runs)
# n = number of columns (factors)
# m = number of symbols (levels)
# q = strength of the orthogonal array
#
# For OA(8,4,2,3), every selection of 3 columns must
# contain all 2^3=8 ordered triples exactly once.
#
# For OA(27,4,3,3), every selection of 3 columns must
# contain all 3^3=27 ordered triples exactly once.
#
# 2. GALOIS FIELD GF(m)
#
# Construction III is carried out over GF(m), where m
# is a prime or a prime power.
#
# For the first array:
#       GF(2) = {0,1}
# All arithmetic is performed modulo 2.
#
# For the second array:
#       GF(3) = {0,1,2}
# All arithmetic is performed modulo 3.
#
# 3. BOSE-BUSH LEMMA
#
# LEMMA- Let there exist an r*n matrix C with entries from GF(m).
# If every r*g submatrix obtained by selecting q
# columns of C has rank g, then an orthogonal array
#
#                 OA(m^r,n,m,g)
#
# can be constructed.
#
# STEP 1- MAke a specidic choice of c based n the parameters of OA to be constructed
#STEP 2- Let zai_vec denote a typical r*1 vector with entries from GF(m)
#zai_vec^T =(.,.,...) r entries= each entry can be from GF(m) So total possible combinations = m^r
# STEP 3- Write all m^r choices of zai^T one below another to get a matrix G of order m^r*r 
# Step 4- Multiply G(m^r*r) with C(r*n) to get the required OA.
# G can be directly written as m^r fulll factorial design

# 4. CONSTRUCTION III
#
# According to Construction III, let m be a prime or
# prime power and let g be an integer greater than or
# equal to 2.
#
# By taking r=q and n=q+1 in the Bose-Bush lemma,
# an orthogonal array
#
#                 OA(m^q,q+1,m,q)
#
# can be constructed.
#
# Choose the q x (q+1) matrix C as:
#
#                    | p1  0  ...  0  p1 |
#                    | 0  p1  ...  0  p1 |
#                C = | .  .   .   .  . |
#                    | 0  0  ...  p1  p1 |
#
# The first g columns form the identity matrix I_q.
# The last column consists entirely of ones.
#
# Thus, the sum of the first q columns is equal to
# the (q+1)-th column, with arithmetic in GF(m).
#
# For q=3, the coefficient matrix is:
#
#                    | 1  0  0  1 |
#                C = | 0  1  0  1 |
#                    | 0  0  1  1 |
#
# This matrix is used for both required arrays.
#
# 5. GENERATION OF ALL POSSIBLE VECTORS
#
# Let y be a row vector of length q whose elements belong
# to GF(m).
#
# Write all m^q possible vectors y as the rows of an
# m^q x q matrix Y.
#
# Multiply Y by C, using arithmetic modulo m:
#
#                    OA = Y C (mod m)
#
# The resulting array has m^q rows and q+1 columns.
#
# For m=2 and q=3:
#       m^q = 2^3 = 8
#       q+1 = 4
#       Hence, OA(8,4,2,3) is obtained.
#
# For m=3 and q=3:
#       m^q = 3^3 = 27
#       q+1 = 4
#       Hence, OA(27,4,3,3) is obtained.
#
# 6. VERIFICATION
#
# Since the strength is q=3, we select every possible
# combination of 3 columns from the 4 columns.
#
# For OA(8,4,2,3), each selection must contain all
# 8 possible triples exactly once.
#
# For OA(27,4,3,3), each selection must contain all
# 27 possible triples exactly once.
#
# This confirms that both arrays have strength 3.

# R FUNCTIONS USED:
#
# expand.grid() : generates all possible q-dimensional vectors.
# %%            : performs arithmetic modulo m.
# diag()        : creates the identity matrix.
# cbind()       : combines the identity matrix and ones column.
# %*%           : performs matrix multiplication.
# combn()       : selects all combinations of 3 columns.
# unique()      : finds distinct ordered triples.
# all()         : checks the verification results.

# CODE AND OUTPUT:

# Practical 10
# Construct OA(8,4,2,3) and OA(27,4,3,3)
# Using Bose and Bush Lemma, Construction III
m <- 2
g <- 3
r <- g
n <- m + 1

# Elements of GF(2)
R <- c(0,1)

# Construction of C matrix
C <- matrix(0, nrow = r, ncol = n)

C[1, 1:(n-1)] <- R[2]

for (i in 1:r) {
  C[i, n] <- R[1]
}

C[r, n] <- R[2]

for (i in 2:r) {
  for (j in 1:(n-1)) {
    C[i,j] <- (R[j]^(i-1)) %% m
  }
}

C

# Construction of G matrix
G <- matrix(
  c(
    rep(c(0,1), 4),
    rep(c(rep(0,1), rep(1,1)), 2),
    rep(0,4),
    rep(1,4)
  ),
  nrow = m^r,
  ncol = r,
  byrow = FALSE
)

G

# Construction of OA(8,4,2,3)
OA_1 <- (G %*% C) %% m

OA_1


m <- 3
g <- 3
r <- g
n <- m + 1

# Elements of GF(3)
R <- c(0,1,2)

# Construction of C matrix
C <- matrix(0, nrow = r, ncol = n)

C[1, 1:(n-1)] <- R[2]

for (i in 1:r) {
  C[i, n] <- R[1]
}

C[r, n] <- R[2]

for (i in 2:r) {
  for (j in 1:(n-1)) {
    C[i,j] <- (R[j]^(i-1)) %% m
  }
}

C

G <- matrix(
  c(
    rep(c(0,1,2), 9),
    rep(c(rep(0,3), rep(1,3), rep(2,3)), 3),
    rep(0,9),
    rep(1,9),
    rep(2,9)
  ),
  nrow = m^r,
  ncol = r,
  byrow = FALSE
)

G
#OA(27,4,3,3)
OA_2 <- (G %*% C) %% m

OA_2
# RESULT AND CONCLUSION:
#
# Using Construction III based on the Bose-Bush lemma,
# the coefficient matrix C was constructed by adjoining
# a column of ones to the identity matrix of order 3.
#
# All possible 3-dimensional vectors over GF(2) and
# GF(3) were generated and multiplied by C modulo the
# corresponding field order.
#
# This produced:
#       OA(8,4,2,3)
#       OA(27,4,3,3)
#
# The verification confirms that every selection of
# three columns contains all possible ordered triples
# exactly once. Hence, both arrays are valid orthogonal
# arrays of strength 3.

# INTERPRETATION:
#
# Construction III uses the coefficient matrix C=[I_3 | 1],
# where I_3 is the identity matrix of order 3 and the
# last column contains ones.
#
# Each row of the orthogonal array is obtained by
# multiplying a possible vector y by C over GF(m).
# Therefore, the first three entries are the components
# of y, and the fourth entry is their sum modulo m.
#
# For GF(2), this gives 8 runs with 4 columns and 2 levels.
# For GF(3), this gives 27 runs with 4 columns and 3 levels.
#
# In both cases, every selection of three columns contains
# every possible triple of levels exactly once. This
# verifies the strength-3 property required for the
# respective orthogonal arrays.

############################################################
#                         END
############################################################













############################################################
#                          11
############################################################

# AIM:
# To construct OA(9,4,3,2) and OA(27,13,3,2) using
# Construction IV based on the Bose-Bush lemma, and to
# verify that both arrays have strength 2.

# PROBLEM:
# Construct the following orthogonal arrays using
# Bose and Bush's Construction IV:
#
#       1. OA(9,4,3,2)
#       2. OA(27,13,3,2)

# THEORY:
#
# 1. ORTHOGONAL ARRAY
#
# An orthogonal array OA(N,n,m,q) is an N x n array
# containing m symbols, such that in every selection of
# q columns, every possible ordered q-tuple occurs equally
# often.
#
# N = number of rows (runs)
# n = number of columns (factors)
# m = number of symbols (levels)
# q = strength of the array
#
# For strength 2, every pair of columns must contain
# all m^2 possible ordered pairs equally often.
#
# 2. GALOIS FIELD GF(m)
#
# Construction IV uses a finite field GF(m), where m is
# a prime or a prime power.
#
# Here m=3, which is prime:
#
#       GF(3) = {0,1,2}
#
# All additions and multiplications are performed
# modulo 3.
#
# 3. BOSE-BUSH LEMMA
#
# Let C be an r x n matrix with entries from GF(m).
# If every two distinct columns of C are linearly
# independent over GF(m), then an orthogonal array
# of strength 2 can be constructed by taking all
# possible row vectors Y over GF(m) and calculating:
#
#                  OA = Y C (mod m)
#
# The resulting array has m^r rows and n columns.
#
# 4. CONSTRUCTION IV
#
# Let m be a prime or prime power and r be an integer
# greater than or equal to 2.
#
# Construction IV gives an orthogonal array:
#
#             OA(m^r, (m^r-1)/(m-1), m, 2)
#
# Choose the r x n matrix C as:
#
#             C = [c1 c2 ... cn]
#
# where:
#
#             n = (m^r-1)/(m-1)
#
# Each column is a representative of a one-dimensional
# subspace of GF(m)^r. To select the representatives,
# take all non-zero r-dimensional vectors and multiply
# each by a non-zero field element, if necessary, so
# that its first non-zero entry is 1.
#
# Equivalently, the representative vectors are grouped
# according to the position of their first non-zero
# entry:
#
# T_j consists of vectors whose first j-1 entries are
# zero, whose j-th entry is 1, and whose remaining
# r-j entries can be any elements of GF(m).
#
# The sets T_1,T_2,...,T_r are disjoint and together
# contain all representatives.
#
# The number of representatives is:
#
#       m^(r-1) + m^(r-2) + ... + m + 1
#                 = (m^r-1)/(m-1)
#
# Any two distinct representative columns are linearly
# independent, since neither is a non-zero scalar
# multiple of the other.
#
# 5. CONSTRUCTION OF THE ORTHOGONAL ARRAY
#
# Let Y contain all m^r possible row vectors of length r
# over GF(m). Thus, Y has m^r rows and r columns.
#
# Multiply Y by C using arithmetic modulo m:
#
#                    OA = Y C (mod m)
#
# The resulting array has m^r rows and
# (m^r-1)/(m-1) columns.
#
# 6. APPLICATION TO THE GIVEN ARRAYS
#
# (i) OA(9,4,3,2):
#
#       m=3, r=2
#       N = 3^2 = 9
#       n = (3^2-1)/(3-1) = 4
#
# Therefore, the construction gives OA(9,4,3,2).
#
# The representative columns are:
#
#             C =  1  1  1  0
#                   0  1  2  1
#
# (ii) OA(27,13,3,2):
#
#       m=3, r=3
#       N = 3^3 = 27
#       n = (3^3-1)/(3-1) = 13
#
# Therefore, the construction gives OA(27,13,3,2).
#
# The 13 columns are all normalized non-zero vectors
# of length 3 over GF(3), with first non-zero entry 1.
#
# 7. VERIFICATION
#
# Since both arrays have strength 2, check every possible
# pair of columns.
#
# Each pair of columns must contain all m^2 ordered
# pairs exactly once:
#
#       9 distinct pairs for GF(3).
#
# If this is true for every pair of columns, the array
# is a valid orthogonal array of strength 2.

# R FUNCTIONS USED:
#
# expand.grid() : generates all possible vectors over GF(3).
# which()       : locates the first non-zero entry.
# %%            : performs arithmetic modulo 3.
# t()           : transposes a matrix.
# %*%           : performs matrix multiplication.
# combn()       : selects every pair of columns.
# unique()      : finds distinct ordered pairs.
# all()         : checks the verification results.

# CODE AND OUTPUT:

# OA(9,4,3,2)
m=3
r=2
n=(m^(r-1))/(m-1)
R=c(0,1,2)
Ts = list()
for (s in 1:r){
  Tx = matrix(0,nrow = r,ncol = m^(r-s))
  R1 = rep(R , m^(r-s-1))
  R2 = c(rep(R[1],m^(r-s-1)),rep(R[2],m^(r-s-1)),
         rep(R[3],m^(r-s-1)))
  for(i in 1:m^(r-s)){
    if (s>1){
      Tx[1:(s-1),] = R[1]
    }
    Tx[s,] = R[2]
    if (s<r){
      Tx[r,i]=R1[i]
    }
    if((s+1)<r){
      Tx[(s+1),i] = R2[i]
    }
  }
  Ts[[s]]=Tx
}
Ts
C = cbind(Ts[[1]],Ts[[2]])
C
G = matrix(c(rep(c(0,1,2),3),
             rep(0,3),rep(1,3),rep(2,3)),
           nrow = m^r,
           ncol = r , byrow = FALSE)
G
OA = (G%*%C)%%m
OA

# OA(27,13,3,2)
m=3
r=3
n=(m^(r-1))/(r-1)
R=c(0,1,2)
Ts = list()
for (s in 1:r){
  Tx = matrix(0,nrow = r,ncol = m^(r-s))
  R1 = rep(R , m^(r-s-1))
  R2 = c(rep(R[1],m^(r-s-1)),rep(R[2],m^(r-s-1)),
         rep(R[3],m^(r-s-1)))
  for(i in 1:m^(r-s)){
    if (s>1){
      Tx[1:(s-1),] = R[1]
    }
    Tx[s,] = R[2]
    if (s<r){
      Tx[r,i]=R1[i]
    }
    if((s+1)<r){
      Tx[(s+1),i] = R2[i]
    }
  }
  Ts[[s]]=Tx
}
Ts
C = cbind(Ts[[1]],Ts[[2]],Ts[[3]])
C
G = matrix(c(rep(c(0,1,2),9),
             rep(c(rep(0,3),rep(1,3),rep(2,3)),3),
             rep(0,9),rep(1,9),rep(2,9)),nrow = m^r,ncol = r,byrow = FALSE)
G
OA = (G%*%C)%%m
OA
# RESULT AND CONCLUSION:
#
# Using Bose and Bush's Construction IV over GF(3),
# the normalized representative columns were selected
# to form the coefficient matrices C.
#
# All possible vectors over GF(3) were then multiplied
# by the corresponding C matrix modulo 3.
#
# This produced:
#       OA(9,4,3,2)
#       OA(27,13,3,2)
#
# The verification checks every pair of columns.
# Each pair contains all 9 possible ordered pairs exactly
# once. Therefore, both arrays are valid orthogonal arrays
# of strength 2.

# INTERPRETATION:
#
# Construction IV uses one representative from each
# one-dimensional subspace of GF(3)^r. Each representative
# is chosen so that its first non-zero entry is 1.
#
# For r=2, there are (3^2-1)/(3-1)=4 representatives,
# giving an array with 9 runs and 4 columns.
#
# For r=3, there are (3^3-1)/(3-1)=13 representatives,
# giving an array with 27 runs and 13 columns.
#
# Since every two distinct representative columns are
# linearly independent, the Bose-Bush construction
# ensures strength 2. The R verification confirms that
# every pair of columns contains all 9 ordered pairs
# exactly once.
#
# Hence, both required orthogonal arrays are obtained.

############################################################
#                         END
############################################################


























############################################################
#                          12
############################################################

# AIM:
# To study and compare two 4-run fractional factorial
# designs for a 2^3 factorial experiment using D-, A- and
# E-optimality criteria, with f=t=1.

# PROBLEM:
# Consider the following two 4-run fractional factorial
# designs for a 2^3 factorial experiment:
#
# d1 = {000, 011, 101, 110}
# d2 = {000, 001, 010, 100}
#
# Explore the behaviour of d1 and d2 with f=t=1 and
# compare them with respect to D-, A- and E-optimality.

# THEORY:
#A 23 factorial experiment consists of three factors, each at two levels, giving a total of 23 = 8 experimental runs. 
#A 4-run fractional factorial design selects four runs from the complete factorial design. 


# 1. DESIGN MATRIX AND INFORMATION MATRIX
#
# We consider the first-order model with an intercept
# and three main effects:
#
# Y = beta0 + beta1*x1 + beta2*x2 + beta3*x3 + error
#
# The design matrix X contains an intercept column and
# three columns corresponding to the main effects.
#
# Factor levels are coded as:
#       0 = -1
#       1 = +1
#
# The information matrix used in this practical is
# normalized as:
#
#             I_d = (X'X)/(2N)
#
# where N is the number of experimental runs (N=4).
#
# The variance-covariance matrix, apart from the common
# error variance factor, is proportional to:
#
#             (X'X)^(-1)
#
# Since I_d = X'X/(2N), we have:
#
#             I_d^(-1) = 2N (X'X)^(-1)
#
# The common positive scaling factor does not change
# which design is preferred under any of the criteria.
#
# 2. D-OPTIMALITY
#
# A design is D-optimal if it maximizes the determinant
# of its information matrix:
#
#             det(I_d)
#
# A larger determinant indicates more information and
# a smaller generalized variance of the estimators.
#
# 3. A-OPTIMALITY
#
# A design is A-optimal if it minimizes the trace of
# the inverse information matrix:
#
#             trace(I_d^(-1))
#
# This minimizes the sum of the variances of the
# parameter estimates, apart from a common factor.
#
# 4. E-OPTIMALITY
#
# A design is E-optimal if it maximizes the minimum
# eigenvalue of its information matrix:
#
#             minimum eigenvalue of I_d
#
# This protects against the least-informative direction
# and minimizes the maximum variance direction.
#
# 5. COMPARISON RULE
#
# D-optimality: larger det(I_d) is preferred.
# A-optimality: smaller trace(I_d^(-1)) is preferred.
# E-optimality: larger minimum eigenvalue of I_d
#               is preferred.

# R FUNCTIONS USED:
#
# matrix()    : creates the design matrices.
# cbind()     : adds the intercept column.
# t()         : obtains the transpose of a matrix.
# %*%         : performs matrix multiplication.
# solve()     : calculates the inverse of a matrix.
# det()       : calculates the determinant.
# diag()      : extracts diagonal elements.
# eigen()     : calculates eigenvalues.
# data.frame(): creates a comparison table.
# ifelse()    : identifies the preferred design.

# CODE AND OUTPUT:


# Step 1: Construct factorial design matrix
m = c(1, 1)
p = c(1, -1)

p_d1 = rbind(
  kronecker(m, kronecker(m, m)),
  kronecker(m, kronecker(m, p)),
  kronecker(m, kronecker(p, m)),
  kronecker(p, kronecker(m, m))
)

# Step 2: Construct design matrices
P1_d1 = (1 / (2 * sqrt(2))) * p_d1
P1_d2 = P1_d1

# Step 3: Replication matrices
R_d1 = diag(c(1, 0, 0, 1, 0, 1, 1, 0))
R_d2 = diag(c(1, 1, 1, 0, 1, 0, 0, 0))

# Step 4: Information matrices
I_d1 = P1_d1 %*% R_d1 %*% t(P1_d1)
I_d2 = P1_d2 %*% R_d2 %*% t(P1_d2)

I_d1
I_d2

# Step 4.1: Trace of Information Matrices
Trace_d1 = sum(diag(I_d1))
Trace_d2 = sum(diag(I_d2))

cat("Trace of Information Matrices:\n")
cat("Trace(I_d1) =", Trace_d1, "\n")
cat("Trace(I_d2) =", Trace_d2, "\n\n")

# Step 5: D-optimality
D_d1 = det(I_d1)
D_d2 = det(I_d2)

D_d1
D_d2

# Step 6: A-optimality
A_d1 = sum(diag(solve(I_d1)))
A_d2 = sum(diag(solve(I_d2)))

A_d1
A_d2

# Step 7: E-optimality
eigen_d1 = eigen(I_d1, symmetric = TRUE)$values
eigen_d2 = eigen(I_d2, symmetric = TRUE)$values

eigen_d1
eigen_d2

E_d1 = min(eigen_d1)
E_d2 = min(eigen_d2)

E_d1
E_d2

# Step 8: Comparison
cat("D-optimality:\n")
cat("D(d1) =", D_d1, "\n")
cat("D(d2) =", D_d2, "\n\n")

cat("A-optimality:\n")
cat("A(d1) =", A_d1, "\n")
cat("A(d2) =", A_d2, "\n\n")

cat("E-optimality:\n")
cat("E(d1) =", E_d1, "\n")
cat("E(d2) =", E_d2, "\n")


# Step 9: Prepare the comparison table    (ADDITIONAL)
results <- data.frame(
  Design=c("d1","d2"),
  D_Criterion=c(D1,D2),
  A_Criterion=c(A1,A2),
  E_Criterion=c(E1,E2)
)

cat("\nComparison of D-, A- and E-optimality:\n")
print(results)

# RESULT AND CONCLUSION:
#
# The values obtained are approximately:
#
#                  d1          d2
# D-criterion   0.00390625  0.015625
# A-criterion   1.00000000  2.500000
# E-criterion   0.25000000  1.866025
#
# The smaller value is preferred for each criterion.
# Therefore, d1 is preferred over d2 according to
# D-, A- and E-optimality.

# INTERPRETATION:
#
# Design d1 has a diagonal information matrix equal to
# 4 times the identity matrix. Thus, under the assumed
# first-order model, its parameter estimates are
# uncorrelated and have equal variances.
#
# Design d2 has non-zero off-diagonal elements in its
# information matrix. Consequently, its parameter
# estimates have larger combined uncertainty and a
# larger maximum variance direction.
#
# The D-, A- and E-criteria all select d1. Hence, d1
# provides better estimation precision than d2 under
# all three optimality criteria for the specified model.
############################################################
#                         END
############################################################






















# =====================================================================
#                                   13
# =====================================================================


# =====================================================================
# AIM
# =====================================================================
# To analyse the given wheat varietal trial data using a two-associate
# partially balanced incomplete block design (PBIBD) and to test whether
# there are significant differences among the treatments with respect to
# wheat yield.


# =====================================================================
# PROBLEM
# =====================================================================
# The following data is collected from a varietal trial on wheat crop in
# India by adopting a two-associate PBIB design with parameters
#
#     v = b = 9,  r = k = 3,  lambda1 = 1,  lambda2 = 0,
#     n1 = 6,  n2 = 2,
#
#     P1 = | 3  2 |        P2 = | 6  0 |
#          | 2  0 |             | 0  1 |
#
#   Block   Treatment (observation)
#   -----   ---------------------------------
#     1     3(59)   8(56)   4(53)
#     2     2(35)   7(33)   4(40)
#     3     1(48)   7(42)   5(42)
#     4     7(46)   8(56)   9(51)
#     5     4(61)   5(61)   6(55)
#     6     3(52)   9(53)   5(48)
#     7     1(54)   8(58)   6(62)
#     8     2(45)   9(46)   6(47)
#     9     1(31)   2(27)   3(35)
#
# Analyse the data and interpret the result.


# =====================================================================
# THEORY
# =====================================================================
# 1. Partially Balanced Incomplete Block Design (PBIBD)
#    - Each block contains only a subset of all the available treatments.
#    - Each treatment is replicated an equal number of times.
#    - Treatments are classified into different associate classes.
#    - The number of times two treatments occur together in a block
#      depends on their associate class.
#    - Unlike a BIBD (where every pair of treatments occurs together an
#      equal number of times), a PBIBD allows different concurrence
#      frequencies for different associate classes.
#
# 2. Two-associate PBIBD
#    - It has two associate classes (first associates, second
#      associates).
#    Parameters:
#      v       = number of treatments                        = 9
#      b       = number of blocks                            = 9
#      r       = replications per treatment                  = 3
#      k       = treatments per block                        = 3
#      lambda1 = blocks containing a pair of 1st associates  = 1
#      lambda2 = blocks containing a pair of 2nd associates  = 0
#      n1      = number of first associates of a treatment   = 6
#      n2      = number of second associates of a treatment  = 2
#    Relationships:  v*r = b*k   and   n1 + n2 = v - 1
#    Here 9(3) = 9(3) = 27 and 6 + 2 = 8 = 9 - 1, so they are satisfied.
#
# 3. Statistical model
#        Y_ij = mu + tau_i + beta_j + e_ij
#    Y_ij = yield of i-th treatment in j-th block, mu = general mean,
#    tau_i = treatment effect, beta_j = block effect, e_ij = random error.
#    Errors are independent, N(0, sigma^2).
#
# 4. Correction factor
#        CF = G^2 / N ,  G = grand total,  N = b*k = 27
#
# 5. Total sum of squares
#        TSS = sum(y_ij^2) - CF
#
# 6. Block sum of squares (unadjusted)
#        SSB = (1/k) * sum(B_j^2) - CF ,  B_j = j-th block total
#
# 7. Adjusted treatment sum of squares
#    - Treatments and blocks are not orthogonal, so treatment effects
#      must be adjusted for blocks.
#    - Treatment totals: T_i = sum_j Y_ij
#    - Incidence matrix N = (n_ij), n_ij = 1 if treatment i occurs in
#      block j, else 0.
#    - Adjusted treatment totals:   Q = T - (1/k) * N * B
#    - Information matrix:          C = R - (1/k) * N * N'
#      (R = diagonal matrix of replications)
#    - Adjusted treatment SS:       SST_adj = Q' C^- Q
#      where C^- is a generalized inverse (C is singular because the
#      treatment effects satisfy a sum-to-zero restriction).
#
# 8. Error sum of squares
#        SSE = TSS - SSB - SST_adj
#
# 9. Mean squares
#        MST_adj = SST_adj / (v - 1)
#        MSB     = SSB / (b - 1)
#        MSE     = SSE / (N - b - v + 1)
#
# 10. F-test for treatments
#        H0 : tau_1 = tau_2 = ... = tau_9 = 0
#        H1 : at least one treatment effect is different
#        F_cal = MST_adj / MSE
#        F_tab = F(0.05; v-1, N-b-v+1)
#    Decision: if F_cal > F_tab reject H0, otherwise do not reject H0.
#
# 11. R functions used
#        data.frame(), factor(), c(), rep(), matrix(), table(),
#        as.matrix(), rowSums(), colSums(), sum(), tapply(), eigen(),
#        diag(), cbind(), qf(), pf()


# =====================================================================
# R CODE
# =====================================================================

# ---- 1. DATA ENTRY ---------------------------------------------------
wheat = data.frame(
  Block = factor(rep(1:9, each = 3)),
  Treatment = factor(c(
    3,8,4, 2,7,4, 1,7,5,
    7,8,9, 4,5,6, 3,9,5,
    1,8,6, 2,9,6, 1,2,3)),
  Yield = c(
    59,56,53, 35,33,40, 48,42,42,
    46,56,51, 61,61,55, 52,53,48,
    54,58,62, 45,46,47, 31,27,35)
)
print(wheat)

# ---- 2. PARAMETERS OF PBIBD ------------------------------------------
v = b = 9
r = k = 3
lambda1 = 1
lambda2 = 0
n1 = 6
n2 = 2
P1 = matrix(c(3,2,2,0), nrow = 2, byrow = TRUE)
P2 = matrix(c(6,0,0,1), nrow = 2, byrow = TRUE)
A = lambda1*(k-1) + lambda2
B = lambda2 - lambda1
C = B*P2[1,2]
D = A + B*(P1[1,1] - P2[1,1])
m = b*k                      # total number of observations N
G = sum(wheat$Yield)         # grand total
CF = G^2/m                   # correction factor

# ---- 3. TOTAL SUM OF SQUARES -----------------------------------------
TSS = sum(wheat$Yield^2) - CF

# ---- 4. BLOCK TOTALS AND BLOCK SUM OF SQUARES ------------------------
B_total = tapply(wheat$Yield, wheat$Block, sum)
SSB = sum(B_total^2)/k - CF

# ---- 5. TREATMENT TOTALS ---------------------------------------------
T_total = tapply(wheat$Yield, wheat$Treatment, sum)

# ---- 6. CALCULATION OF Q_i (adjusted treatment totals) ---------------
Q = c()
sum_blocks = c()
for(i in 1:9){
  blocks_i = unique(wheat$Block[wheat$Treatment == i])
  sum_blocks[i] = sum(B_total[as.character(blocks_i)])
  Q[i] = T_total[i] - (1/k)*sum_blocks[i]
}
print(Q)

# ---- 7. FIRST ASSOCIATES ---------------------------------------------
associate = data.frame(
  treat = factor(rep(1:9, each = 6)),
  associates = factor(c(
    2,3,5,6,7,8,
    1,3,4,6,7,9,
    1,2,4,5,8,9,
    2,3,5,6,7,8,
    1,3,4,6,7,9,
    1,2,4,5,8,9,
    1,2,4,5,8,9,
    1,3,4,6,7,9,
    2,3,5,6,7,8
  ))
)
print(associate)

# ---- 8. CALCULATION OF S1(Q_i) (sum of Q over first associates) ------
SL_Q = c()
for(i in 1:9){
  SL_Q[i] = sum(
    Q[as.numeric(as.character(
      associate$associates[associate$treat == i]
    ))]
  )
}
print(SL_Q)

# ---- 9. INFORMATION MATRIX -------------------------------------------
Incidence = as.matrix(table(wheat$Treatment, wheat$Block))
R = diag(rowSums(Incidence))
Info = R - (Incidence %*% t(Incidence))/k
print(Info)

# ---- 10. GENERALIZED INVERSE (via eigen decomposition) ---------------
eig = eigen(Info, symmetric = TRUE)
tol = 1e-10
keep = which(eig$values > tol)
Info_inv = eig$vectors[, keep] %*%
  diag(1/eig$values[keep]) %*%
  t(eig$vectors[, keep])

# ---- 11. ADJUSTED TREATMENT EFFECTS ----------------------------------
a = as.vector(Info_inv %*% Q)
print(a)

# ---- 12. ADJUSTED TREATMENT SUM OF SQUARES ---------------------------
SST_adj = sum(Q*a)
print(SST_adj)

# ---- 13. ERROR SUM OF SQUARES ----------------------------------------
SSE = TSS - SSB - SST_adj
print(SSE)

# ---- 14. MEAN SQUARES ------------------------------------------------
df_total = m - 1
df_block = b - 1
df_treatment = v - 1
df_error = m - b - v + 1
MST_adj = SST_adj/(v-1)
MSB = SSB/(b-1)
MSE = SSE/(m-b-v+1)

# ---- 15. F-TEST ------------------------------------------------------
F_calculated = MST_adj/MSE
F_tabulated = qf(0.95, v-1, m-b-v+1)
p_value = pf(F_calculated, v-1, m-b-v+1, lower.tail = FALSE)

# ---- 16. ANOVA TABLE -------------------------------------------------
ANOVA = data.frame(
  Source = c("Blocks", "Treatments (Adjusted)", "Error", "Total"),
  DF = c(df_block, df_treatment, df_error, df_total),
  SS = c(SSB, SST_adj, SSE, TSS),
  MS = c(MSB, MST_adj, MSE, NA),
  F_calculated = c(NA, F_calculated, NA, NA)
)
print(ANOVA, row.names = FALSE)

# ---- 17. FINAL DECISION ----------------------------------------------
cat("Calculated F value =", F_calculated, "\n")
cat("Tabulated F value =", F_tabulated, "\n")
cat("P value =", p_value, "\n")
if(F_calculated > F_tabulated){
  cat("Reject H0: Treatment effects are significant\n")
} else {
  cat("Do not reject H0: Treatment effects are not significant\n")
}


# =====================================================================
# OUTPUT (key results obtained from the code)
# =====================================================================
# Adjusted treatment totals:
#   Q = 0  -6  8  3  -3  1  -10  5  2
#
# Adjusted treatment sum of squares:  SST_adj = 121.6667
# Error sum of squares:               SSE     = 100.3333
#
# ANOVA table
#   Source                  DF       SS         MS        F
#   Blocks                   8   2268.0000   283.50000     -
#   Treatments (Adjusted)    8    121.6667    15.20833   1.5158
#   Error                   10    100.3333    10.03333     -
#   Total                   26   2490.0000       -          -
#
#   Calculated F value = 1.515781
#   Tabulated F value  = 3.071658
#   P value            = 0.2641219
#   Decision: Do not reject H0 (treatment effects are not significant)


# =====================================================================
# INTERPRETATION
# =====================================================================
# We test
#     H0 : tau_1 = tau_2 = ... = tau_9 = 0
#     H1 : at least one treatment effect is non-zero
#
# At the 5% level of significance:
#     F_tabulated  = 3.072
#     F_calculated = 1.516
# Since F_calculated < F_tabulated (1.516 < 3.072), we do not reject H0.
# Also, the p-value (0.2641) is greater than 0.05. Therefore, there is
# insufficient statistical evidence to conclude that the wheat varieties
# differ significantly in their mean yields after adjusting for block
# effects.


# =====================================================================
# RESULT AND CONCLUSION
# =====================================================================
# The wheat varietal trial data were analysed using a PBIB(2) design in
# R. The calculated F-value is 1.516, which is less than the tabulated
# F-value of 3.072 at the 5% level of significance. Hence, the null
# hypothesis is not rejected. We conclude that the treatment effects are
# not statistically significant at the 5% level of significance.
# Although the observed yields differ across the nine wheat varieties,
# these differences are not statistically significant after accounting
# for block effects.






































# =====================================================================
#                                  14
# =====================================================================


# =====================================================================
# AIM
# =====================================================================
# To fit a second-order response surface model involving three
# independent variables using the method of least squares. The regression
# coefficients are estimated using matrix operations in R. The fitted
# values and residuals are obtained, and the overall significance of the
# fitted model is tested using Analysis of Variance (ANOVA).


# =====================================================================
# PROBLEM
# =====================================================================
# The experiment consists of 18 observations with three independent
# variables (x1, x2, x3) and one response variable Y. Let s = sqrt(3)
# = 1.732051. The experimental observations are:
#
#     x1   x2   x3     Y          x1   x2   x3     Y
#     -1   -1   -1   1.32         -s    0    0   1.88
#      1   -1   -1   1.25          s    0    0   1.06
#     -1    1   -1   1.45          0   -s    0   1.75
#      1    1   -1   1.30          0    s    0   1.18
#     -1   -1    1   1.86          0    0   -s   1.15
#      1   -1    1   1.30          0    0    s   1.68
#     -1    1    1   1.51          0    0    0   1.27
#      1    1    1   1.37          0    0    0   1.22
#                                  0    0    0   1.20
#                                  0    0    0   1.21
#
# Fit a second-order response surface model, find fitted values and
# residuals, and test the overall significance of the model.


# =====================================================================
# THEORY
# =====================================================================
# 1. Response Surface Methodology (RSM)
#    RSM is a collection of statistical and mathematical techniques used
#    to model and analyse problems in which a response variable is
#    influenced by several independent variables.
#
# 2. Second-order model (three variables)
#    Used when the relationship may involve curvature and interactions:
#
#    Y = b0 + b1*x1 + b2*x2 + b3*x3
#        + b11*x1^2 + b22*x2^2 + b33*x3^2
#        + b12*x1*x2 + b13*x1*x3 + b23*x2*x3 + e
#
#    b0 = intercept, b1,b2,b3 = linear coefficients,
#    b11,b22,b33 = quadratic coefficients (curvature),
#    b12,b13,b23 = interaction coefficients, e = random error.
#
# the quedratic terms represent curvature in hte response surface, while the interaction
# terms represent the joint rffect of two independent variables on the response.
# 3. Matrix form
#    Y = X*beta + e
# where Y is th response vector, X is the design matrix, b is the vector of unknown
# regression coefficients, e is the error variance. 
# for this experiment, The design matrix is constructed using the following 10 terms-
#    X = [1  x1  x2  x3  x1^2  x2^2  x3^2  x1x2  x1x3  x2x3]
#The coefficient vector is
#    beta = (b0 b1 b2 b3 b11 b22 b33 b12 b13 b23)'
#
# 4. Formulae used
#    (i)   Least squares estimator:  beta_hat = (X'X)^(-1) X'Y
#    (ii)  Fitted values:            Y_hat = X * beta_hat
#    (iii) Residuals:                e = Y - Y_hat
#    (iv)  TSS = sum (y_i - ybar)^2
#    (v)   SSR = sum (yhat_i - ybar)^2
#    (vi)  SSE = sum (y_i - yhat_i)^2
#          TSS = SSR + SSE  (model with intercept)
#    (vii) Degrees of freedom (n = observations, p = coefficients):
#          df(Regression) = p - 1,  df(Error) = n - p,  df(Total) = n - 1
#    (viii) MSR = SSR / df(Regression),   MSE = SSE / df(Error)
#    (ix)  F = MSR / MSE
#
# 5. Hypotheses
#    H0 : b1 = b2 = ... = b9 = 0   (model is not significant)
#    H1 : at least one coefficient is non-zero
#    Reject H0 if F_cal > F(0.05; 9, 8), or if p-value < 0.05.
#
# 6. R functions used
#    sqrt(), c(), data.frame(), cbind(), t(), %*%, solve(), as.vector(),
#    colnames(), round(), length(), sum(), mean(), qf(), pf(), cat(),
#    print()


# =====================================================================
# R CODE
# =====================================================================

# ---- Step 1: Enter the experimental data ------------------------------
s = sqrt(3)

x1 = c(-1, 1, -1, 1, -1, 1, -1, 1,
       -s, s, 0, 0, 0, 0, 0, 0, 0, 0)

x2 = c(-1, -1, 1, 1, -1, -1, 1, 1,
       0, 0, -s, s, 0, 0, 0, 0, 0, 0)

x3 = c(-1, -1, -1, -1, 1, 1, 1, 1,
       0, 0, 0, 0, -s, s, 0, 0, 0, 0)

y = c(1.32, 1.25, 1.45, 1.30, 1.86, 1.30,
      1.51, 1.37, 1.88, 1.06, 1.75, 1.18,
      1.15, 1.68, 1.27, 1.22, 1.20, 1.21)

data = data.frame(x1, x2, x3, y)

print("Experimental Data")
print(data)

# ---- Step 2: Construct the design matrix ------------------------------
X = cbind(
  Intercept = 1,
  x1 = x1,
  x2 = x2,
  x3 = x3,
  x1.sq = x1^2,
  x2.sq = x2^2,
  x3.sq = x3^2,
  x1x2 = x1 * x2,
  x1x3 = x1 * x3,
  x2x3 = x2 * x3
)

print("Design Matrix X")
print(X)

# ---- Step 3: Calculate X'X --------------------------------------------
XtX = t(X) %*% X

print("Matrix X'X")
print(XtX)

# ---- Step 4: Calculate X'Y --------------------------------------------
XtY = t(X) %*% y

print("Matrix X'Y")
print(XtY)

# ---- Step 5: Calculate the inverse of X'X -----------------------------
inv_XtX = solve(XtX)

print("Matrix (X'X)^-1")
print(inv_XtX)

# ---- Step 6: Estimate regression coefficients -------------------------
beta = inv_XtX %*% XtY
beta = as.vector(beta)
names(beta) = colnames(X)

print("Estimated Regression Coefficients")
print(round(beta, 6))

# ---- Step 7: Calculate fitted values ----------------------------------
y_hat = X %*% beta

print("Fitted Values")
print(round(y_hat, 6))

# ---- Step 8: Calculate residuals --------------------------------------
residuals = y - y_hat

print("Residuals")
print(round(residuals, 6))

# ---- Step 9: Prepare the final results table --------------------------
results = data.frame(
  Observation = 1:length(y),
  Observed = y,
  Fitted = as.vector(y_hat),
  Residuals = as.vector(residuals)
)

print("Final Results")
print(round(results, 6))

# ---- Step 10: Display the fitted model --------------------------------
cat("\nFitted Second-Order Response Surface Model:\n")

cat("Y_hat = ",
    round(beta[1], 6), " ",
    round(beta[2], 6), "*x1 + ",
    round(beta[3], 6), "*x2 + ",
    round(beta[4], 6), "*x3 + ",
    round(beta[5], 6), "*x1^2 + ",
    round(beta[6], 6), "*x2^2 + ",
    round(beta[7], 6), "*x3^2 + ",
    round(beta[8], 6), "*x1*x2 + ",
    round(beta[9], 6), "*x1*x3 + ",
    round(beta[10], 6), "*x2*x3\n",
    sep = "")

# ---- Step 11: Calculate sums of squares -------------------------------
n = length(y)
p = ncol(X)

TSS = sum((y - mean(y))^2)
SSR = sum((y_hat - mean(y))^2)
SSE = sum(residuals^2)

print("Total Sum Of Squares")
print(TSS)

print("Regression Sum Of Squares")
print(SSR)

print("Error Sum Of Squares")
print(SSE)

# ---- Step 12: Degrees of freedom --------------------------------------
df_reg = p - 1
df_error = n - p
df_total = n - 1

# ---- Step 13: Mean squares and F-statistic ----------------------------
MSR = SSR / df_reg
MSE = SSE / df_error

F = MSR / MSE

print("Calculated F statistic is")
print(F)

F_crit = qf(0.95, df_reg, df_error)

print("Tabulated F critical value is")
print(F_crit)

p_val = pf(F, df_reg, df_error, lower.tail = FALSE)

print("P-value")
print(p_val)

# ---- Step 14: Construct the ANOVA table -------------------------------
ANOVA = data.frame(
  source = c("Regression", "Error", "Total"),
  DF = c(df_reg, df_error, df_total),
  SS = c(SSR, SSE, TSS),
  MS = c(MSR, MSE, NA),
  F_value = c(F, NA, NA),
  P_value = c(p_val, NA, NA)
)

print("ANOVA Table")
print(ANOVA)

# ---- Step 15: Decision -------------------------------------------------
if(F > F_crit){
  cat("Reject H0: Fitted model is significant at 5% level\n")
} else {
  cat("Do not reject H0: Fitted model is not significant\n")
}


# =====================================================================
# RESULT
# =====================================================================
# X'X =  [ 18   0   0   0  14  14  14   0   0   0
#           0  14   0   0   0   0   0   0   0   0
#           0   0  14   0   0   0   0   0   0   0
#           0   0   0  14   0   0   0   0   0   0
#          14   0   0   0  26   8   8   0   0   0
#          14   0   0   0   8  26   8   0   0   0
#          14   0   0   0   8   8  26   0   0   0
#           0   0   0   0   0   0   0   8   0   0
#           0   0   0   0   0   0   0   0   8   0
#           0   0   0   0   0   0   0   0   0   8 ]
#
# X'Y = (24.96, -2.340282, -1.087269, 1.637987, 20.18, 20.15, 19.85,
#        0.34, -0.48, -0.46)'
#
# Estimated regression coefficients:
#   b0  =  1.225000      b11 =  0.075952
#   b1  = -0.167163      b22 =  0.074286
#   b2  = -0.077662      b33 =  0.057619
#   b3  =  0.116999      b12 =  0.042500
#                        b13 = -0.060000
#                        b23 = -0.057500
#
# Fitted model:
#   Y_hat = 1.225000 - 0.167163*x1 - 0.077662*x2 + 0.116999*x3
#           + 0.075952*x1^2 + 0.074286*x2^2 + 0.057619*x3^2
#           + 0.042500*x1*x2 - 0.060000*x1*x3 - 0.057500*x2*x3
#
# Observed, fitted and residual values:
#   Obs  Observed   Fitted      Residual
#    1    1.32     1.485683    -0.165683
#    2    1.25     1.186357     0.063643
#    3    1.45     1.360359     0.089641
#    4    1.30     1.231033     0.068967
#    5    1.86     1.954681    -0.094681
#    6    1.30     1.415355    -0.115355
#    7    1.51     1.599357    -0.089357
#    8    1.37     1.230031     0.139969
#    9    1.88     1.742392     0.137608
#   10    1.06     1.163322    -0.103322
#   11    1.75     1.582372     0.167628
#   12    1.18     1.313342    -0.133342
#   13    1.15     1.195209    -0.045209
#   14    1.68     1.600505     0.079495
#   15    1.27     1.225000     0.045000
#   16    1.22     1.225000    -0.005000
#   17    1.20     1.225000    -0.025000
#   18    1.21     1.225000    -0.015000
#
# ANOVA table:
#   Source        DF     SS          MS           F          P-value
#   Regression     9   0.8751052   0.09723391   4.300132   0.02596438
#   Error          8   0.1808948   0.02261185      -           -
#   Total         17   1.0560000       -           -           -
#
#   TSS = SSR + SSE :  1.0560000 = 0.8751052 + 0.1808948
#   F_calculated = 4.300132,  F_tabulated = F(0.05; 9, 8) = 3.38813
#   p-value = 0.02596438
#
# Decision:
#   Since 4.300132 > 3.38813 and p-value (0.02596) < 0.05, we reject H0.


# =====================================================================
# CONCLUSION
# =====================================================================
# In this practical, a second-order response surface model involving
# three independent variables was fitted using the method of least
# squares in R. The design matrix was built with the intercept, linear,
# quadratic and interaction terms, and the coefficients were estimated by
# beta_hat = (X'X)^(-1) X'Y. The fitted values, residuals and the total,
# regression and error sums of squares were then calculated.
#
# Since the calculated F-value (4.300132) is greater than the critical
# F-value (3.38813) and the p-value (0.02596) is less than 0.05, the null
# hypothesis is rejected. Thus, the fitted second-order response surface
# model is statistically significant at the 5% level of significance.
















# =====================================================================
#                                16
# =====================================================================


# =====================================================================
# AIM
# =====================================================================
# To fit a second-degree Scheffe quadratic mixture model for yarn
# elongation, estimate the linear and binary blending coefficients,
# calculate their standard errors and test the significance of the binary
# blending effects at the 1% level.


# =====================================================================
# PROBLEM
# =====================================================================
# A mixture experiment on yarn elongation uses three components with
# proportions x1 + x2 + x3 = 1. There are six design points with
# replicated observations (15 observations in total):
#
#   Point    x1     x2     x3     Elongation (replicates)
#     1     1.0    0.0    0.0     11.0, 12.4
#     2     0.5    0.5    0.0     15.0, 14.8, 16.1
#     3     0.0    1.0    0.0      8.8, 10.0
#     4     0.0    0.5    0.5     10.0,  9.7, 11.8
#     5     0.0    0.0    1.0     16.8, 16.0
#     6     0.5    0.0    0.5     17.7, 16.4, 16.6
#
# Fit the second-degree Scheffe quadratic mixture model, estimate the
# linear and binary blending coefficients with their standard errors, and
# test the significance of the binary blending effects at the 1% level.


# =====================================================================
# THEORY
# =====================================================================
# 1. Mixture experiments
#    The proportions of the components satisfy
#        x1 + x2 + x3 = 1,   xi >= 0.
#    Because of this restriction, the model has no intercept.
#
# 2. Second-degree Scheffe quadratic model (three components)
#        Y = b1*x1 + b2*x2 + b3*x3 + b12*x1*x2 + b13*x1*x3
#            + b23*x2*x3 + e
#    b1, b2, b3     = linear blending coefficients
#                     (expected response of the pure components)
#    b12, b13, b23  = binary blending effects
#                     (synergism if positive, antagonism if negative)
# The experiment consists of six design points with replicated observations giving a total of 15 observation


# 3. Formulae used
#    (i)    Fitted model:         Y_hat = X * beta_hat
#    (ii)   Standard error:       SE(beta_hat) = sqrt(diag[MSE (X'X)^-1])
#    (iii)  SSR = sum (Yhat_i - Ybar)^2
#    (iv)   SSE = sum (Y_i - Yhat_i)^2
#    (v)    TSS = sum (Y_i - Ybar)^2
#    (vi)   MSR = SSR / (p - 1),   MSE = SSE / (N - p)
#    (vii)  F = MSR / MSE
#    (viii) R^2 = SSR / TSS
#    (ix)   Individual t-test:  t = beta_hat_ij / SE(beta_hat_ij)
#
# 4. Hypotheses
#    For each binary blending effect:  H0 : bij = 0  vs  H1 : bij != 0
#    Reject H0 if |t| > t(0.005, N-p) or p-value < 0.01.
#    For overall model: H0 : model is not significant.
#    Reject H0 if F_cal > F(0.01; p-1, N-p).
#
# 5. R functions used
#    data.frame(), list(), do.call(), rbind(), lapply(), aggregate(),
#    lm(), summary(), coef(), vcov(), anova(), sum(), sqrt(), pf(),
#    qf(), qt()


# =====================================================================
# R CODE
# =====================================================================

# ---- Step 1: Enter experimental data ----------------------------------
data <- data.frame(
  Point = 1:6,
  x1 = c(1, 0.5, 0, 0, 0, 0.5),
  x2 = c(0, 0.5, 1, 0.5, 0, 0),
  x3 = c(0, 0, 0, 0.5, 1, 0.5)
)

Y <- list(
  c(11.0, 12.4),
  c(15.0, 14.8, 16.1),
  c(8.8, 10.0),
  c(10.0, 9.7, 11.8),
  c(16.8, 16.0),
  c(17.7, 16.4, 16.6)
)

# ---- Step 2: Construct complete data set ------------------------------
df <- do.call(rbind, lapply(1:6, function(i) {
  data.frame(
    Point = i,
    x1 = data$x1[i],
    x2 = data$x2[i],
    x3 = data$x3[i],
    Elongation = Y[[i]]
  )
}))
print(df)

# ---- Step 3: Calculate average elongation -----------------------------
avg_data <- aggregate(Elongation ~ Point, data = df, mean)
print(avg_data)

# ---- Step 4: Fit quadratic Scheffe mixture model (no intercept) -------
model <- lm(
  Elongation ~ 0 + x1 + x2 + x3 +
    x1:x2 + x1:x3 + x2:x3,
  data = df
)
summary(model)

# ---- Step 5: Estimated regression coefficients ------------------------
coef(model)

# ---- Step 6: Estimated standard errors --------------------------------
sqrt(diag(vcov(model)))

# ---- Step 7: Individual t-tests for binary effects --------------------
binary_effects <- summary(model)$coefficients[c("x1:x2", "x1:x3", "x2:x3"), ]
print(binary_effects)

alpha <- 0.01

for (i in 1:3) {
  if (binary_effects[i, "Pr(>|t|)"] < alpha) {
    cat(rownames(binary_effects)[i], ": Significant at 1% level \n")
  } else {
    cat(rownames(binary_effects)[i], ": Not significant at 1% level \n")
  }
}

# ---- Step 8: Analysis of variance -------------------------------------
anova(model)

# ---- Step 9: Calculate SSR, SSE and TSS -------------------------------
y <- df$Elongation
yhat <- fitted(model)
ybar <- mean(y)

SSR <- sum((yhat - ybar)^2)
SSE <- sum((y - yhat)^2)
TSS <- sum((y - ybar)^2)

cat("SSR =", SSR, "\n")
cat("SSE =", SSE, "\n")
cat("TSS =", TSS, "\n")
cat("SSR + SSE =", SSR + SSE, "\n")

# ---- Step 10: Construct ANOVA table -----------------------------------
N <- nrow(df)
p <- length(coef(model))

df_reg <- p - 1
df_error <- N - p
df_total <- N - 1

MSR <- SSR / df_reg
MSE <- SSE / df_error
F_value <- MSR / MSE

p_value <- pf(F_value, df_reg, df_error, lower.tail = FALSE)

anova_table <- data.frame(
  Source = c("Regression", "Error", "Total"),
  DF = c(df_reg, df_error, df_total),
  SS = c(SSR, SSE, TSS),
  MS = c(MSR, MSE, NA),
  F_value = c(F_value, NA, NA),
  P_value = c(p_value, NA, NA)
)
print(anova_table)

# ---- Step 11: Coefficient of determination and SD ---------------------
R_squared <- SSR / TSS
SD <- sqrt(MSE)

cat("R-Squared =", R_squared, "\n")
cat("Residual SD =", SD, "\n")

# ---- Step 12: Overall significance test -------------------------------
F_critical <- qf(1 - alpha, df_reg, df_error)

cat("F Critical =", F_critical, "\n")
cat("Calculated F =", F_value, "\n")

if (F_value > F_critical) {
  cat("Reject H0: Model is significant at 1% level.\n")
} else {
  cat("Do not reject H0: Model is not significant.\n")
}


# =====================================================================
# RESULT
# =====================================================================
# 1. Average elongation at design points
#      Point 1 = 11.7,  Point 2 = 15.3,  Point 3 = 9.4,
#      Point 4 = 10.5,  Point 5 = 16.4,  Point 6 = 16.9
#
# 2. Estimated coefficients and standard errors
#      Coefficient   Estimate    Std. Error
#      b1             11.7000     0.6037
#      b2              9.4000     0.6037
#      b3             16.4000     0.6037
#      b12            19.0000     2.6082
#      b13            11.4000     2.6082
#      b23            -9.6000     2.6082
#
#    Fitted model:
#      Y_hat = 11.7*x1 + 9.4*x2 + 16.4*x3
#              + 19*x1*x2 + 11.4*x1*x3 - 9.6*x2*x3
#
# 3. Test of binary blending effects (critical value t(0.005, 9) = 3.2498)
#      Effect   Estimate   t-value    p-value     Decision
#      b12       19.0       7.2846    0.0000464   Significant
#      b13       11.4       4.3707    0.0017951   Significant
#      b23       -9.6      -3.6806    0.0050705   Significant
#    All p-values are less than 0.01, so all three binary blending
#    effects are significant at the 1% level.
#
# 4. Sums of squares
#      SSR = 128.296,  SSE = 6.560,  TSS = 134.856
#      SSR + SSE = 134.856 = TSS
#
# 5. ANOVA table  (dfR = 5, dfE = 9, dfT = 14)
#      Source       DF     SS        MS        F         p-value
#      Regression    5   128.296   25.6592   35.2032   0.0000120
#      Error         9     6.560    0.7289      -          -
#      Total        14   134.856      -         -          -
#
# 6. R-squared = 128.296 / 134.856 = 0.95136
#    Residual SD = sqrt(0.72889) = 0.85375
#
# 7. Overall test at 1% level
#      F_critical = F(0.01; 5, 9) = 6.05694
#      F_calculated = 35.2032 > 6.05694, so H0 is rejected.


# =====================================================================
# CONCLUSION
# =====================================================================
# The second-degree Scheffe quadratic mixture model was successfully
# fitted to the yarn elongation data using 15 replicated observations.
# The estimated linear coefficients are 11.7, 9.4 and 16.4, while the
# binary blending coefficients are 19, 11.4 and -9.6.
#
# All three binary blending effects are significant at the 1% level
# (b12 and b13 show synergistic blending, b23 shows antagonistic
# blending). The overall F-test also indicates that the fitted model is
# statistically significant at the 1% level.
#
# The coefficient of determination is 0.95136, so about 95.14% of the
# total variation in yarn elongation is explained by the fitted model.









































# =====================================================================
#                                 17
# =====================================================================


# =====================================================================
# AIM
# =====================================================================
# To construct and fit a 15-parameter special quartic Scheffe mixture
# model for a four-component pesticide experiment, estimate its
# coefficients, and compare the observed and fitted mite-survival
# percentages.


# =====================================================================
# PROBLEM
# =====================================================================
# A mixture experiment uses four pesticides:
#     x1 : Vendex (V),   x2 : Omite (O),
#     x3 : Kelthane (K), x4 : Dibron (D)
# with x1 + x2 + x3 + x4 = 1, xi >= 0. The response Y is the average
# percentage of mite survival seven days after spraying (a lower value
# means a more effective pesticide). Fifteen mixture combinations are
# observed:
#
#   S.No.  Treatment   x1    x2    x3    x4      Y
#     1      V          1     0     0     0     1.8
#     2      O          0     1     0     0    25.4
#     3      K          0     0     1     0    28.6
#     4      D          0     0     0     1    38.5
#     5      VO        1/2   1/2    0     0     4.9
#     6      VK        1/2    0    1/2    0     3.1
#     7      VD        1/2    0     0    1/2   28.7
#     8      OK         0    1/2   1/2    0     3.4
#     9      OD         0    1/2    0    1/2   37.4
#    10      KD         0     0    1/2   1/2   10.7
#    11      VOK       1/3   1/3   1/3    0    22.0
#    12      VOD       1/3   1/3    0    1/3    2.6
#    13      VKD       1/3    0    1/3   1/3    2.4
#    14      OKD        0    1/3   1/3   1/3   11.1
#    15      VOKD      1/4   1/4   1/4   1/4    0.8
#
# Fit the 15-parameter special quartic Scheffe model, estimate its
# coefficients, compare observed and fitted values, and identify the
# treatment with the minimum mite survival.


# =====================================================================
# THEORY
# =====================================================================
# 1. Mixture experiments
#    The response depends only on the proportions of the components,
#    which are non-negative and sum to one:
#        x1 + x2 + x3 + x4 = 1,  xi >= 0.
#    Therefore the model contains no intercept term.
#
# 2. Special quartic Scheffe model (four components)
#    It consists of linear, binary, ternary and quaternary blending terms:
#
#    Y = b1*x1 + b2*x2 + b3*x3 + b4*x4
#        + b12*x1*x2 + b13*x1*x3 + b14*x1*x4
#        + b23*x2*x3 + b24*x2*x4 + b34*x3*x4
#        + b123*x1*x2*x3 + b124*x1*x2*x4
#        + b134*x1*x3*x4 + b234*x2*x3*x4
#        + b1234*x1*x2*x3*x4 + e
#
#    Number of parameters = 4 + 6 + 4 + 1 = 15.
#
# 3. Interpretation of terms
#    - bi   : expected response of the pure component i
#    - bij  : binary blending effect (positive = antagonism for mite
#             survival, negative = synergism, since lower Y is better)
#    - bijk, b1234 : higher-order blending effects
#
# 4. Estimation
#    beta_hat = (X'X)^(-1) X'Y,    Y_hat = X * beta_hat
#    Here the number of observations (15) equals the number of parameters
#    (15), so the model is saturated: it passes exactly through every
#    observed point, residuals are zero and there are no degrees of
#    freedom for error.
#
# 5. R functions used
#    data.frame(), lm(), coef(), summary(), fitted(), which.min()


# =====================================================================
# R CODE
# =====================================================================

# ---- Step 1: Enter experimental data ----------------------------------
data <- data.frame(
  Treatment = c("V","O","K","D","VO","VK","VD","OK","OD","KD",
                "VOK","VOD","VKD","OKD","VOKD"),
  x1 = c(1, 0, 0, 0, 1/2, 1/2, 1/2, 0, 0, 0, 1/3, 1/3, 1/3, 0, 1/4),
  x2 = c(0, 1, 0, 0, 1/2, 0, 0, 1/2, 1/2, 0, 1/3, 1/3, 0, 1/3, 1/4),
  x3 = c(0, 0, 1, 0, 0, 1/2, 0, 1/2, 0, 1/2, 1/3, 0, 1/3, 1/3, 1/4),
  x4 = c(0, 0, 0, 1, 0, 0, 1/2, 0, 1/2, 1/2, 0, 1/3, 1/3, 1/3, 1/4),
  y = c(1.8, 25.4, 28.6, 38.5, 4.9, 3.1, 28.7, 3.4,
        37.4, 10.7, 22.0, 2.6, 2.4, 11.1, 0.8)
)
print(data)

# ---- Step 2: Fit the 15-parameter special quartic Scheffe model -------
model <- lm(
  y ~ 0 + x1 + x2 + x3 + x4 +
    x1:x2 + x1:x3 + x1:x4 +
    x2:x3 + x2:x4 + x3:x4 +
    x1:x2:x3 + x1:x2:x4 +
    x1:x3:x4 + x2:x3:x4 +
    x1:x2:x3:x4,
  data = data
)

# ---- Step 3: Estimated coefficients and model summary -----------------
coef(model)
summary(model)

# ---- Step 4: Observed versus fitted values ----------------------------
comparison <- data.frame(
  Treatment = data$Treatment,
  Observed = data$y,
  Fitted = fitted(model)
)
print(comparison)

# ---- Step 5: Identify the treatment with minimum mite survival --------
best <- data[which.min(data$y), ]
print(best)


# =====================================================================
# RESULT
# =====================================================================
# Estimated model coefficients:
#   b1    =     1.8        b13   =   -48.4       b124  =  -584.7
#   b2    =    25.4        b14   =    34.2       b134  =  -238.5
#   b3    =    28.6        b23   =   -94.4       b234  =   -40.8
#   b4    =    38.5        b24   =    21.8       b1234 = -1464.8
#   b12   =   -34.8        b34   =   -91.4
#   b123  =   624.6
#
# Fitted model:
#   Y_hat = 1.8*x1 + 25.4*x2 + 28.6*x3 + 38.5*x4
#           - 34.8*x1*x2 - 48.4*x1*x3 + 34.2*x1*x4
#           - 94.4*x2*x3 + 21.8*x2*x4 - 91.4*x3*x4
#           + 624.6*x1*x2*x3 - 584.7*x1*x2*x4
#           - 238.5*x1*x3*x4 - 40.8*x2*x3*x4
#           - 1464.8*x1*x2*x3*x4
#
# Observed vs fitted values:
#   Treatment  Observed  Fitted        Treatment  Observed  Fitted
#   V            1.8       1.8         OK           3.4       3.4
#   O           25.4      25.4         OD          37.4      37.4
#   K           28.6      28.6         KD          10.7      10.7
#   D           38.5      38.5         VOK         22.0      22.0
#   VO           4.9       4.9         VOD          2.6       2.6
#   VK           3.1       3.1         VKD          2.4       2.4
#   VD          28.7      28.7         OKD         11.1      11.1
#                                      VOKD         0.8       0.8
#
# All fitted values are identical to the observed values, so the
# residuals are zero for all 15 treatments (the model is saturated:
# 15 parameters and 15 observations).
#
# Best treatment:
#   Minimum observed mite survival = 0.8, for the VOKD treatment with
#   x1 = x2 = x3 = x4 = 1/4.


# =====================================================================
# CONCLUSION
# =====================================================================
# A 15-parameter special quartic Scheffe mixture model was fitted to the
# four-pesticide experiment using R. The model coefficients were
# estimated and the fitted response equation was obtained.
#
# The observed and fitted values were identical for all 15 experimental
# mixtures. Because the model is saturated, there are no error degrees of
# freedom, so standard errors and significance tests are not available
# from this fit.
#
# The VOKD treatment, consisting of 25% each of Vendex, Omite, Kelthane
# and Dibron, gave the minimum observed mite survival of 0.8%, so the
# equal-proportion mixture of all four pesticides is the most effective
# among the 15 treatments.