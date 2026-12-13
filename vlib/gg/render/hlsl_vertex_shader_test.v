// vtest build: !musl? && !self_ubuntu_musl_ci? // render imports Sokol, which needs X11/GL headers
module render

import os

// hlsl_vs_source returns the HLSL vertex shader source from shaders.v.
fn hlsl_vs_source() string {
	src := os.read_file(os.join_path(@DIR, 'shaders.v')) or { panic(err) }.replace('\r\n', '\n')
	return src.all_after('const hlsl_vs = r"').all_before('"\n\nconst hlsl_fs')
}

// test_hlsl_vertex_shader_multiplies_vector_by_matrix guards the D3D11 vertex
// shader against transposing the GLSL-style column-major matrices: HLSL's
// matrix constructor fills rows, so the matrix built from vs_params is the
// transpose of the GLSL matrix and the vector has to be the left mul operand.
fn test_hlsl_vertex_shader_multiplies_vector_by_matrix() {
	hlsl := hlsl_vs_source()
	assert hlsl.contains('mul(float4(inp.position, 1.0), mvp)')
	assert hlsl.contains('mul(float4(inp.texcoord0, 0.0, 1.0), tm)')
	assert !hlsl.contains('mul(mvp, float4(inp.position')
	assert !hlsl.contains('mul(tm, float4(inp.texcoord0')
}
