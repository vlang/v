[[vk::binding(0, 0)]] RWStructuredBuffer<uint> a;
[[vk::binding(0, 1)]] RWStructuredBuffer<uint> b;

[numthreads(1, 1, 1)]
void main() {
    a[0] = 1;
    b[0] = 2;
}
