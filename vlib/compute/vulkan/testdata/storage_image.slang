RWTexture2D<float> img;

[numthreads(1, 1, 1)]
void main() {
    img[uint2(0, 0)] = 0.5;
}
