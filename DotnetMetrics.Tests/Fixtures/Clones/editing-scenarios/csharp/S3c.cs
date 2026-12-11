class S3c
{
    void SumProd(int n)
    {
        float sum = 0.0f; // C1
        float prod = 1.0f;
        for (int i = 1; i <= n; i++)
        {
            sum = sum + i;
            prod = prod * i;
            if (n % 2 == 0)
            {
                Foo(sum, prod);
            }
        }
    }
}
