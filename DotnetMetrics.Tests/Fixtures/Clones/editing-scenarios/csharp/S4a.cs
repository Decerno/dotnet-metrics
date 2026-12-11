class S4a
{
    void SumProd(int n)
    {
        float prod = 1.0f;
        float sum = 0.0f; // C1
        for (int i = 1; i <= n; i++)
        {
            sum = sum + i;
            prod = prod * i;
            Foo(sum, prod);
        }
    }
}
