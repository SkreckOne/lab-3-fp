$ cat test_data.csv | dune exec lab-3-fp -- --newton  -n 4 --step 0.5
>newton: 0.00 0.00                  
>newton: 0.50 0.12
>newton: 1.00 1.00
>newton: 1.50 3.38
>newton: 2.00 8.00
>newton: 2.50 15.62
>newton: 3.00 27.00
>newton: 3.50 42.88
>newton: 4.00 64.00
Finished.


$ cat test_data.csv | dune exec lab-3-fp -- --newton --lagrange --linear  -n 4 --step 0.5
>linear: 0.00 0.00                  
>lagrange: 0.00 0.00
>newton: 0.00 0.00
>linear: 0.50 0.50
>lagrange: 0.50 0.12
>newton: 0.50 0.12
>linear: 1.00 1.00
>lagrange: 1.00 1.00
>newton: 1.00 1.00
>linear: 1.50 1.50
>lagrange: 1.50 3.38
>newton: 1.50 3.38
>linear: 2.00 2.00
>lagrange: 2.00 8.00
>newton: 2.00 8.00
>linear: 2.50 2.50
>lagrange: 2.50 15.62
>newton: 2.50 15.62
>linear: 3.00 3.00
>lagrange: 3.00 27.00
>newton: 3.00 27.00
>linear: 3.50 18.50
>lagrange: 3.50 42.88
>newton: 3.50 42.88
>linear: 4.00 22.00
>lagrange: 4.00 64.00
>newton: 4.00 64.00
Finished.
