class S3e
{
    void SumProd(int n)
    {
        float sum = 0.0f; // C1
        float prod = 1.0f;
        for (int i = 1; i <= n; i++)
        {
            if (i % 2 == 1) sum += i;
            prod = prod * i;
            Foo(sum, prod);
        }
    }
}
