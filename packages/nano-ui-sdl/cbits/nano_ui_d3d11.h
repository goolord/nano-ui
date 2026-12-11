#ifndef NANO_UI_D3D11_H
#define NANO_UI_D3D11_H

#include <SDL3/SDL.h>
#include <stdbool.h>
#include <stdint.h>

typedef struct NanoUiD3D11 NanoUiD3D11;
typedef struct NanoUiD3D11Tex NanoUiD3D11Tex;

/* Blend mode constants for nano_ui_d3d11_set_blend. */
#define NANO_D3D11_BLEND_NONE             0
#define NANO_D3D11_BLEND_ALPHA            1
#define NANO_D3D11_BLEND_PREMUL           2
#define NANO_D3D11_BLEND_TRANSPARENT_DRAW 3

/* Create a Win32 HWND with WS_EX_NOREDIRECTIONBITMAP and CS_HREDRAW|CS_VREDRAW,
 * wrapped in an SDL_Window via SDL_PROP_WINDOW_CREATE_WIN32_HWND_POINTER, and
 * initialize a triple-buffered Direct3D 11 + DirectComposition renderer on it.
 * Returns NULL when unavailable (non-Windows, dummy video driver, or no D3D11/
 * DirectComposition support), leaving *out_win = NULL. */
NanoUiD3D11 *nano_ui_d3d11_create_window_and_renderer(
    const char *title_utf8,
    int w,
    int h,
    SDL_WindowFlags flags,
    int transparent,
    SDL_Window **out_win);

/* Release the Direct3D 11 + DirectComposition renderer (unbinds DirectComposition
 * from the HWND so window teardown animations stay clean). */
void nano_ui_d3d11_destroy(NanoUiD3D11 *d);

/* Destroy an SDL_Window created by nano_ui_d3d11_create_window_and_renderer
 * together with its owned Win32 HWND. */
void nano_ui_d3d11_destroy_window(SDL_Window *win);

/* Whether HLSL fragment shader compilation via d3dcompiler_47.dll is available. */
int nano_ui_d3d11_has_shaders(NanoUiD3D11 *d);

/* Current window pixel size (or swapchain dimensions when the window cannot say). */
void nano_ui_d3d11_output_size(NanoUiD3D11 *d, int *out_w, int *out_h);

/* Active swapchain viewport dimensions in pixels. */
void nano_ui_d3d11_swapchain_size(NanoUiD3D11 *d, int *out_w, int *out_h);

/* Allocated DXGI swapchain backbuffer capacity in pixels (>= swapchain_size). */
void nano_ui_d3d11_swapchain_capacity(NanoUiD3D11 *d, int *out_w, int *out_h);

/* Whether the allocated swapchain capacity exceeds the active viewport size. */
int nano_ui_d3d11_is_oversized(NanoUiD3D11 *d);

/* Resize the DirectComposition swapchain to exact (w, h) pixels if changed. */
int nano_ui_d3d11_resize(NanoUiD3D11 *d, int w, int h);

/* Resize the DirectComposition swapchain for (w, h) pixels. When bucketed != 0
 * (during active modal resize drags), grows capacity in coarse buckets and
 * avoids shrinking mid-drag so consecutive frames skip ResizeBuffers. */
int nano_ui_d3d11_resize_live(NanoUiD3D11 *d, int w, int h, int bucketed);

/* Texture management (RGBA8 UNORM; render_target != 0 adds RTV binding). */
NanoUiD3D11Tex *nano_ui_d3d11_create_texture(NanoUiD3D11 *d, int w, int h, int render_target);
void nano_ui_d3d11_destroy_texture(NanoUiD3D11Tex *tex);
int nano_ui_d3d11_update_texture(
    NanoUiD3D11 *d,
    NanoUiD3D11Tex *tex,
    int x,
    int y,
    int w,
    int h,
    const uint8_t *pixels,
    int pitch);

/* Target, clear, clip, and blend state. target == NULL binds the swapchain. */
int nano_ui_d3d11_set_target(NanoUiD3D11 *d, NanoUiD3D11Tex *target, int blend_mode);
NanoUiD3D11Tex *nano_ui_d3d11_get_target(NanoUiD3D11 *d);
void nano_ui_d3d11_set_blend(NanoUiD3D11 *d, int blend_mode);
int nano_ui_d3d11_get_blend(NanoUiD3D11 *d);
void nano_ui_d3d11_clear(NanoUiD3D11 *d, uint8_t r, uint8_t g, uint8_t b, uint8_t a);
void nano_ui_d3d11_begin_pass(NanoUiD3D11 *d, float scale, int index_total);
void nano_ui_d3d11_end_pass(NanoUiD3D11 *d);
void nano_ui_d3d11_set_clip(NanoUiD3D11 *d, int has_clip, int x, int y, int w, int h);
void nano_ui_d3d11_set_origin(NanoUiD3D11 *d, float ox, float oy);

/* Draw a coalesced plain range from the core's 32-byte SDL_Vertex buffer. */
void nano_ui_d3d11_draw_plain(
    NanoUiD3D11 *d,
    const uint8_t *verts,
    int vert_count,
    const uint8_t *indices,
    int index_start,
    int index_n,
    NanoUiD3D11Tex *texture);

/* Draw a Tier 1 custom HLSL shader range. Returns 1 on success, 0 on fallback. */
int nano_ui_d3d11_draw_shader(
    NanoUiD3D11 *d,
    const uint8_t *verts,
    int vert_count,
    const uint8_t *indices,
    int index_start,
    int index_n,
    NanoUiD3D11Tex *texture,
    uint64_t hash,
    const uint8_t *hlsl,
    int hlsl_len,
    const uint8_t *uniform_bytes,
    int uniform_len);

/* Composite a Tier 2 offscreen target quad through a cached HLSL shader. */
int nano_ui_d3d11_composite_effect(
    NanoUiD3D11 *d,
    NanoUiD3D11Tex *src_tex,
    float px,
    float py,
    float pw,
    float ph,
    float u0,
    float v0,
    float u1,
    float v1,
    uint64_t hash,
    const uint8_t *hlsl,
    int hlsl_len,
    const uint8_t *uniform_bytes,
    int uniform_len);

/* Unshaded premultiplied-alpha quad fallback for Tier 2 effects. */
void nano_ui_d3d11_blit_quad_premul(
    NanoUiD3D11 *d,
    NanoUiD3D11Tex *src_tex,
    float px,
    float py,
    float pw,
    float ph,
    float u0,
    float v0,
    float u1,
    float v1);

/* Blit the retained texture onto the swapchain (1:1 or stretched).
 * When premultiply != 0, multiplies RGB by A for DXGI_ALPHA_MODE_PREMULTIPLIED;
 * otherwise forces opaque alpha 1.0. When bucketed != 0, avoids ResizeBuffers
 * reallocations while dragging. */
int nano_ui_d3d11_copy_retain_to_swapchain(
    NanoUiD3D11 *d,
    NanoUiD3D11Tex *retain,
    int src_w,
    int src_h,
    int dst_w,
    int dst_h,
    int stretch,
    int premultiply,
    int bucketed);

/* Present the DirectComposition swapchain. sync_interval is 0 or 1;
 * immediate != 0 presents with sync_interval 0 without waiting for vblank. */
int nano_ui_d3d11_present(NanoUiD3D11 *d, int sync_interval, int immediate);

/* Read back a rectangle of RGBA32 pixels from target (or swapchain when NULL). */
int nano_ui_d3d11_read_pixels(
    NanoUiD3D11 *d,
    NanoUiD3D11Tex *tex_or_null,
    int x,
    int y,
    int w,
    int h,
    uint8_t *out_rgba);

/* Control runtime vsync override (used by tests such as fakeVsyncCheck). */
void nano_ui_d3d11_set_vsync(NanoUiD3D11 *d, int vsync);
int nano_ui_d3d11_get_vsync(NanoUiD3D11 *d);

#endif
