static int sq(int x) { return x * x; }
int sum(const int *v, int n) {
    int t = 0;
    for (int i = 0; i < n; i++)
        t += sq(v[i]);
    return t;
}
int twice(int x) { return sum(&x, 1) + sum(&x, 1); }
