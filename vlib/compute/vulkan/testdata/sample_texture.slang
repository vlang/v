Texture2D<float4> tex;
SamplerState samp;
RWStructuredBuffer<float> result;

[numthreads(1, 1, 1)]
void main(uint3 id : SV_DispatchThreadID) {
    result[0] = tex.SampleLevel(samp, float2(0.5, 0.5), 0).r;
}
