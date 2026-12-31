RWStructuredBuffer<uint> a;
RWStructuredBuffer<uint> b;
RWStructuredBuffer<uint> result;

[numthreads(64, 1, 1)]
void main(uint3 id : SV_DispatchThreadID) {
    result[id.x] = a[id.x] + b[id.x];
}
