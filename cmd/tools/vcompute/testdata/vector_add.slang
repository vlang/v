RWStructuredBuffer<float> a;
RWStructuredBuffer<float> b;

[shader("compute")]
[numthreads(64, 1, 1)]
void main(uint3 id : SV_DispatchThreadID) {
    a[id.x] = a[id.x] + b[id.x];
}
