class S2a
{
    void SumProd(int n)
    {
        float s = 0.0f; // C1
        float p = 1.0f;
        for (int j = 1; j <= n; j++)
        {
            s = s + j;
            p = p * j;
            Foo(s, p);
        }
    }
}
