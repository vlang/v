RWStructuredBuffer<uint> values;

[numthreads(1, 1, 1)]
void main(uint3 id : SV_DispatchThreadID) {
    values[0] = 42;
}
