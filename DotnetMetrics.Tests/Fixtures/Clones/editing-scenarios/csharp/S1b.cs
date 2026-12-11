class S1b
{
    void SumProd(int n)
    {
        float sum = 0.0f; // C1'
        float prod = 1.0f; // C
        for (int i = 1; i <= n; i++)
        {
            sum = sum + i; /* running total */
            prod = prod * i;
            Foo(sum, prod);
        }
    }
}
