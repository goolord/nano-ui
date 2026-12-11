#include "nano_ui_d3d11.h"

#ifdef _WIN32

#define COBJMACROS
#define CINTERFACE
#include <windows.h>
#include <d3d11.h>
#include <dxgi1_2.h>
#include <stddef.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "nano_ui_ttf_shared.h"

_Static_assert(sizeof(SDL_Vertex) == NANO_UI_VERTEX_BYTES, "SDL_Vertex must be the core's 32-byte vertex");
_Static_assert(offsetof(SDL_Vertex, position) == 0, "SDL_Vertex starts with its position");
_Static_assert(offsetof(SDL_Vertex, color) == 8, "SDL_Vertex colour follows the 2-float position");
_Static_assert(offsetof(SDL_Vertex, tex_coord) == 24, "SDL_Vertex UV follows the 4-float colour");

/* ---- Static COM GUIDs (avoids linking -ldxguid) ---- */

static const GUID NUI_IID_IDXGIDevice =
    { 0x54EC77FA, 0x1377, 0x44E6, { 0x8C, 0x32, 0x88, 0xFD, 0x5F, 0x44, 0xC8, 0x4C } };
static const GUID NUI_IID_IDXGIFactory2 =
    { 0x50C83A1C, 0xE072, 0x4C48, { 0x87, 0xB0, 0x36, 0x30, 0xFA, 0x36, 0xA6, 0xD0 } };
static const GUID NUI_IID_ID3D11Texture2D =
    { 0x6F15AAF2, 0xD208, 0x4E89, { 0x9A, 0xB4, 0x48, 0x95, 0x35, 0xD3, 0x4F, 0x9C } };
static const GUID NUI_IID_IDCompositionDevice =
    { 0xC37EA93A, 0xE7AA, 0x450D, { 0xB1, 0x6F, 0x97, 0x46, 0xCB, 0x04, 0x07, 0xF3 } };

/* ---- Minimal C COM vtables for DirectComposition (MinGW dcomp.h uses C++ overloads) ---- */

typedef struct NuiDCompVisual NuiDCompVisual;
typedef struct NuiDCompTarget NuiDCompTarget;
typedef struct NuiDCompDevice NuiDCompDevice;

typedef struct {
    HRESULT (STDMETHODCALLTYPE *QueryInterface)(NuiDCompVisual *, REFIID, void **);
    ULONG   (STDMETHODCALLTYPE *AddRef)(NuiDCompVisual *);
    ULONG   (STDMETHODCALLTYPE *Release)(NuiDCompVisual *);
    /* SetOffsetX (2), SetOffsetY (2), SetTransform (2), SetTransformParent,
     * SetEffect, SetBitmapInterpolationMode, SetBorderMode, SetClip (2) */
    void *pad[12];
    HRESULT (STDMETHODCALLTYPE *SetContent)(NuiDCompVisual *, IUnknown *);
} NuiDCompVisualVtbl;
struct NuiDCompVisual { const NuiDCompVisualVtbl *lpVtbl; };

typedef struct {
    HRESULT (STDMETHODCALLTYPE *QueryInterface)(NuiDCompTarget *, REFIID, void **);
    ULONG   (STDMETHODCALLTYPE *AddRef)(NuiDCompTarget *);
    ULONG   (STDMETHODCALLTYPE *Release)(NuiDCompTarget *);
    HRESULT (STDMETHODCALLTYPE *SetRoot)(NuiDCompTarget *, NuiDCompVisual *);
} NuiDCompTargetVtbl;
struct NuiDCompTarget { const NuiDCompTargetVtbl *lpVtbl; };

typedef struct {
    HRESULT (STDMETHODCALLTYPE *QueryInterface)(NuiDCompDevice *, REFIID, void **);
    ULONG   (STDMETHODCALLTYPE *AddRef)(NuiDCompDevice *);
    ULONG   (STDMETHODCALLTYPE *Release)(NuiDCompDevice *);
    HRESULT (STDMETHODCALLTYPE *Commit)(NuiDCompDevice *);
    HRESULT (STDMETHODCALLTYPE *WaitForCommitCompletion)(NuiDCompDevice *);
    HRESULT (STDMETHODCALLTYPE *GetFrameStatistics)(NuiDCompDevice *, void *);
    HRESULT (STDMETHODCALLTYPE *CreateTargetForHwnd)(NuiDCompDevice *, HWND, BOOL, NuiDCompTarget **);
    HRESULT (STDMETHODCALLTYPE *CreateVisual)(NuiDCompDevice *, NuiDCompVisual **);
} NuiDCompDeviceVtbl;
struct NuiDCompDevice { const NuiDCompDeviceVtbl *lpVtbl; };

/* ---- Dynamically loaded DLL entry points ---- */

typedef HRESULT (WINAPI *PFN_D3D11CreateDevice)(
    IDXGIAdapter *, D3D_DRIVER_TYPE, HMODULE, UINT,
    const D3D_FEATURE_LEVEL *, UINT, UINT,
    ID3D11Device **, D3D_FEATURE_LEVEL *, ID3D11DeviceContext **);

typedef HRESULT (WINAPI *PFN_DCompositionCreateDevice)(
    IDXGIDevice *, REFIID, void **);

typedef HRESULT (WINAPI *PFN_D3DCompile)(
    LPCVOID, SIZE_T, LPCSTR, const void *, void *,
    LPCSTR, LPCSTR, UINT, UINT, ID3DBlob **, ID3DBlob **);

typedef BOOL (WINAPI *PFN_AdjustWindowRectExForDpi)(LPRECT, DWORD, BOOL, DWORD, UINT);
typedef UINT (WINAPI *PFN_GetDpiForSystem)(void);
typedef HRESULT (WINAPI *PFN_DwmSetWindowAttribute)(HWND, DWORD, LPCVOID, DWORD);

static struct {
    int loaded;
    PFN_D3D11CreateDevice create_device;
    PFN_DCompositionCreateDevice create_dcomp;
    PFN_D3DCompile compile;
    PFN_AdjustWindowRectExForDpi adjust_rect_dpi;
    PFN_GetDpiForSystem dpi_for_system;
    PFN_DwmSetWindowAttribute dwm_set_attr;
} g_d3d_dlls;

static void nui_load_dlls(void)
{
    if (g_d3d_dlls.loaded) return;
    g_d3d_dlls.loaded = 1;

    HMODULE d3d11 = LoadLibraryW(L"d3d11.dll");
    if (d3d11) {
        g_d3d_dlls.create_device = (PFN_D3D11CreateDevice)(void *)GetProcAddress(d3d11, "D3D11CreateDevice");
    }
    HMODULE dcomp = LoadLibraryW(L"dcomp.dll");
    if (dcomp) {
        g_d3d_dlls.create_dcomp = (PFN_DCompositionCreateDevice)(void *)GetProcAddress(dcomp, "DCompositionCreateDevice");
    }
    HMODULE d3dcomp = LoadLibraryW(L"d3dcompiler_47.dll");
    if (d3dcomp) {
        g_d3d_dlls.compile = (PFN_D3DCompile)(void *)GetProcAddress(d3dcomp, "D3DCompile");
    }
    HMODULE user32 = GetModuleHandleW(L"user32.dll");
    if (user32) {
        g_d3d_dlls.adjust_rect_dpi = (PFN_AdjustWindowRectExForDpi)(void *)GetProcAddress(user32, "AdjustWindowRectExForDpi");
        g_d3d_dlls.dpi_for_system = (PFN_GetDpiForSystem)(void *)GetProcAddress(user32, "GetDpiForSystem");
    }
    HMODULE dwm = GetModuleHandleW(L"dwmapi.dll");
    if (!dwm) dwm = LoadLibraryW(L"dwmapi.dll");
    if (dwm) {
        g_d3d_dlls.dwm_set_attr = (PFN_DwmSetWindowAttribute)(void *)GetProcAddress(dwm, "DwmSetWindowAttribute");
    }
}

/* ---- Built-in HLSL shaders ---- */

static const char *NUI_HLSL_VS_SRC =
    "cbuffer XformCB : register(b0) {\n"
    "  float4 uXform;\n"
    "};\n"
    "struct VSIn {\n"
    "  float2 pos : POSITION;\n"
    "  float4 col : COLOR0;\n"
    "  float2 uv  : TEXCOORD0;\n"
    "};\n"
    "struct VSOut {\n"
    "  float4 pos : SV_POSITION;\n"
    "  float4 col : COLOR0;\n"
    "  float2 uv  : TEXCOORD0;\n"
    "};\n"
    "VSOut main(VSIn i) {\n"
    "  VSOut o;\n"
    "  o.pos = float4(i.pos * uXform.xy + uXform.zw, 0.0, 1.0);\n"
    "  o.col = i.col;\n"
    "  o.uv  = i.uv;\n"
    "  return o;\n"
    "}\n";

static const char *NUI_HLSL_PS_PLAIN_SRC =
    "Texture2D uInput : register(t0);\n"
    "SamplerState uSampler : register(s0);\n"
    "struct PSIn {\n"
    "  float4 pos : SV_POSITION;\n"
    "  float4 col : COLOR0;\n"
    "  float2 uv  : TEXCOORD0;\n"
    "};\n"
    "float4 main(PSIn i) : SV_TARGET {\n"
    "  return i.col * uInput.SampleLevel(uSampler, i.uv, 0.0);\n"
    "}\n";

static const char *NUI_HLSL_PS_PREMUL_SRC =
    "Texture2D uInput : register(t0);\n"
    "SamplerState uSampler : register(s0);\n"
    "struct PSIn {\n"
    "  float4 pos : SV_POSITION;\n"
    "  float4 col : COLOR0;\n"
    "  float2 uv  : TEXCOORD0;\n"
    "};\n"
    "float4 main(PSIn i) : SV_TARGET {\n"
    "  float4 c = uInput.SampleLevel(uSampler, i.uv, 0.0);\n"
    "  return float4(c.rgb * c.a, c.a);\n"
    "}\n";

static const char *NUI_HLSL_PS_OPAQUE_SRC =
    "Texture2D uInput : register(t0);\n"
    "SamplerState uSampler : register(s0);\n"
    "struct PSIn {\n"
    "  float4 pos : SV_POSITION;\n"
    "  float4 col : COLOR0;\n"
    "  float2 uv  : TEXCOORD0;\n"
    "};\n"
    "float4 main(PSIn i) : SV_TARGET {\n"
    "  float4 c = uInput.SampleLevel(uSampler, i.uv, 0.0);\n"
    "  return float4(c.rgb, 1.0);\n"
    "}\n";

#ifndef D3DCOMPILE_OPTIMIZATION_LEVEL3
#define D3DCOMPILE_OPTIMIZATION_LEVEL3 (1 << 15)
#endif

#ifndef WS_EX_NOREDIRECTIONBITMAP
#define WS_EX_NOREDIRECTIONBITMAP 0x00200000L
#endif

#define NUI_SWAP_BUFFERS 3
#define NUI_SWAP_BUCKET 512
#define NUI_SWAP_GROW_MARGIN 256
#define NUI_SWAP_MAX_DIM 16384

struct NanoUiD3D11Tex {
    ID3D11Texture2D *tex;
    ID3D11ShaderResourceView *srv;
    ID3D11RenderTargetView *rtv;
    int w;
    int h;
};

typedef struct {
    uint64_t hash;
    ID3D11PixelShader *ps;
} NuiD3DShaderEntry;

struct NanoUiD3D11 {
    HWND hwnd;
    SDL_Window *win;
    SDL_WindowID window_id;
    int transparent;
    int vsync;

    ID3D11Device *dev;
    ID3D11DeviceContext *ctx;
    IDXGIFactory2 *factory;
    IDXGISwapChain1 *swap_chain;
    ID3D11Texture2D *swap_tex;
    ID3D11RenderTargetView *swap_rtv;
    int swap_w, swap_h;
    int swap_cap_w, swap_cap_h;

    NuiDCompDevice *dcomp;
    NuiDCompTarget *dcomp_target;
    NuiDCompVisual *dcomp_visual;

    ID3D11VertexShader *vs;
    ID3D11InputLayout *layout;
    ID3D11PixelShader *ps_plain;
    ID3D11PixelShader *ps_premul;
    ID3D11PixelShader *ps_opaque;
    ID3D11SamplerState *sampler;
    ID3D11RasterizerState *rs_noclip;
    ID3D11RasterizerState *rs_clip;
    ID3D11BlendState *blends[4];
    NanoUiD3D11Tex *white_tex;

    ID3D11Buffer *vbo;
    size_t vbo_cap;
    ID3D11Buffer *ibo;
    size_t ibo_cap;
    ID3D11Buffer *quad_vbo;
    ID3D11Buffer *cb_xform;
    ID3D11Buffer *cb_user;
    size_t cb_user_cap;

    ID3D11Texture2D *staging;
    int staging_w, staging_h;
    DXGI_FORMAT staging_fmt;

    /* Per-pass cached state */
    float scale;
    float origin_x, origin_y;
    int index_total;
    int cur_w, cur_h;
    NanoUiD3D11Tex *cur_target;
    int cur_blend;
    int has_clip;
    D3D11_RECT clip;

    const uint8_t *uploaded_verts;
    int uploaded_vert_count;
    const uint8_t *uploaded_indices;
    int uploaded_index_count;

    int xform_valid;
    float xform_ox, xform_oy, xform_scale;
    int xform_w, xform_h;

    ID3D11PixelShader *bound_ps;
    ID3D11ShaderResourceView *bound_srv;
    int bound_blend;
    int bound_clip;
    int pipeline_bound;

    NuiD3DShaderEntry *shaders;
    int shader_count, shader_cap;
};

/* ---- Window class for WS_EX_NOREDIRECTIONBITMAP HWNDs ---- */

static const WCHAR *NUI_D3D_CLASS_NAME = L"NanoUID3D11Window";
static const WCHAR *NUI_OWNS_HWND_PROP = L"NanoUIOwnsHwnd";
static int g_d3d_class_registered = 0;

/* SDL wraps external HWNDs by setting data->wndproc to the window's prior
 * WndProc and always forwarding to it at the end of WIN_WindowProc instead of
 * returning SDL's own returnCode. Returning SDL's expected values here keeps
 * WM_CLOSE, WM_SETCURSOR, WM_GETMINMAXINFO, keyboard, and borderless messages
 * identical to SDL's native window class. */
static LRESULT CALLBACK nui_base_wndproc(HWND hwnd, UINT msg, WPARAM wp, LPARAM lp)
{
    switch (msg) {
    case WM_PAINT:
        ValidateRect(hwnd, NULL);
        return 0;
    case WM_CLOSE:
    case WM_GETMINMAXINFO:
    case WM_KEYDOWN:
    case WM_KEYUP:
    case WM_SYSKEYDOWN:
    case WM_SYSKEYUP:
    case WM_CHAR:
    case WM_MOUSELEAVE:
        return 0;
    case WM_ERASEBKGND:
    case WM_INPUTLANGCHANGE:
        return 1;
    case WM_UNICHAR:
        return (wp == UNICODE_NOCHAR) ? 1 : 0;
    case WM_SETCURSOR:
        if (LOWORD(lp) == HTCLIENT) {
            return TRUE;
        }
        break;
    case WM_SYSCOMMAND:
        /* Suppress bare-Alt activation of the system menu modal loop, matching
         * SDL3's default keyboard behaviour while keeping Alt+Space working. */
        if ((wp & 0xFFF0) == SC_KEYMENU && lp == 0) {
            return 0;
        }
        break;
    case 0x00AE: /* WM_NCUAHDRAWCAPTION */
    case 0x00AF: /* WM_NCUAHDRAWFRAME */
        if ((GetWindowLongPtrW(hwnd, GWL_STYLE) & WS_CAPTION) != WS_CAPTION) {
            return 0;
        }
        break;
    default:
        break;
    }
    return DefWindowProcW(hwnd, msg, wp, lp);
}

static BOOL CALLBACK nui_icon_enum_cb(HMODULE hmod, LPCWSTR type, LPWSTR name, LONG_PTR lparam)
{
    WNDCLASSEXW *wc = (WNDCLASSEXW *)lparam;
    (void)type;
    wc->hIcon = (HICON)LoadImageW(hmod, name, IMAGE_ICON,
                                  GetSystemMetrics(SM_CXICON), GetSystemMetrics(SM_CYICON),
                                  LR_DEFAULTCOLOR);
    wc->hIconSm = (HICON)LoadImageW(hmod, name, IMAGE_ICON,
                                    GetSystemMetrics(SM_CXSMICON), GetSystemMetrics(SM_CYSMICON),
                                    LR_DEFAULTCOLOR);
    return FALSE;
}

static int nui_ensure_window_class(void)
{
    if (g_d3d_class_registered) return 1;
    HINSTANCE hinst = GetModuleHandleW(NULL);
    WNDCLASSEXW wc;
    memset(&wc, 0, sizeof(wc));
    wc.cbSize = sizeof(wc);
    wc.style = CS_HREDRAW | CS_VREDRAW;
    wc.lpfnWndProc = nui_base_wndproc;
    wc.hInstance = hinst;
    wc.hCursor = LoadCursorW(NULL, MAKEINTRESOURCEW(32512)); /* IDC_ARROW */
    wc.hbrBackground = NULL;
    wc.lpszClassName = NUI_D3D_CLASS_NAME;
    EnumResourceNamesW(hinst, MAKEINTRESOURCEW(14), nui_icon_enum_cb, (LONG_PTR)&wc); /* RT_GROUP_ICON */
    if (!RegisterClassExW(&wc) && GetLastError() != ERROR_CLASS_ALREADY_EXISTS) {
        return 0;
    }
    g_d3d_class_registered = 1;
    return 1;
}

/* ---- HLSL compilation & COM helpers ---- */

#define SAFE_REL(p) do { if (p) { (p)->lpVtbl->Release(p); (p) = NULL; } } while (0)

static ID3DBlob *nui_compile_hlsl(const char *src, size_t len, const char *target, const char *label)
{
    if (!g_d3d_dlls.compile || !src || len == 0) return NULL;
    ID3DBlob *code = NULL;
    ID3DBlob *err = NULL;
    HRESULT hr = g_d3d_dlls.compile(
        src, len, label, NULL, NULL, "main", target,
        D3DCOMPILE_OPTIMIZATION_LEVEL3, 0, &code, &err);
    if (FAILED(hr)) {
        if (err) {
            const char *msg = (const char *)err->lpVtbl->GetBufferPointer(err);
            if (msg) {
                fprintf(stderr, "nano-ui-sdl: HLSL compile failed (%s): %s\n", label, msg);
            }
            SAFE_REL(err);
        }
        SAFE_REL(code);
        return NULL;
    }
    SAFE_REL(err);
    return code;
}

static int nui_create_blend(
    ID3D11Device *dev,
    BOOL enable,
    D3D11_BLEND src, D3D11_BLEND dst, D3D11_BLEND_OP op,
    D3D11_BLEND src_a, D3D11_BLEND dst_a, D3D11_BLEND_OP op_a,
    ID3D11BlendState **out)
{
    D3D11_BLEND_DESC bd;
    memset(&bd, 0, sizeof(bd));
    bd.RenderTarget[0].BlendEnable = enable;
    bd.RenderTarget[0].SrcBlend = src;
    bd.RenderTarget[0].DestBlend = dst;
    bd.RenderTarget[0].BlendOp = op;
    bd.RenderTarget[0].SrcBlendAlpha = src_a;
    bd.RenderTarget[0].DestBlendAlpha = dst_a;
    bd.RenderTarget[0].BlendOpAlpha = op_a;
    bd.RenderTarget[0].RenderTargetWriteMask = D3D11_COLOR_WRITE_ENABLE_ALL;
    return SUCCEEDED(ID3D11Device_CreateBlendState(dev, &bd, out));
}

static int nui_create_dynamic_buffer(ID3D11Device *dev, UINT bind_flags, size_t bytes, ID3D11Buffer **out)
{
    D3D11_BUFFER_DESC desc;
    memset(&desc, 0, sizeof(desc));
    desc.ByteWidth = (UINT)bytes;
    desc.Usage = D3D11_USAGE_DYNAMIC;
    desc.BindFlags = bind_flags;
    desc.CPUAccessFlags = D3D11_CPU_ACCESS_WRITE;
    return SUCCEEDED(ID3D11Device_CreateBuffer(dev, &desc, NULL, out));
}

static void nui_unbind_ps_srv(NanoUiD3D11 *d)
{
    if (d->bound_srv) {
        ID3D11ShaderResourceView *null_srv = NULL;
        ID3D11DeviceContext_PSSetShaderResources(d->ctx, 0, 1, &null_srv);
        d->bound_srv = NULL;
    }
}

static void nui_release_device_resources(NanoUiD3D11 *d)
{
    if (d->ctx) {
        ID3D11DeviceContext_OMSetRenderTargets(d->ctx, 0, NULL, NULL);
        ID3D11DeviceContext_ClearState(d->ctx);
        ID3D11DeviceContext_Flush(d->ctx);
    }
    if (d->dcomp_visual) {
        d->dcomp_visual->lpVtbl->SetContent(d->dcomp_visual, NULL);
    }
    if (d->dcomp_target) {
        d->dcomp_target->lpVtbl->SetRoot(d->dcomp_target, NULL);
    }
    if (d->dcomp) {
        d->dcomp->lpVtbl->Commit(d->dcomp);
    }
    SAFE_REL(d->dcomp_visual);
    SAFE_REL(d->dcomp_target);
    SAFE_REL(d->dcomp);

    for (int i = 0; i < d->shader_count; i++) {
        SAFE_REL(d->shaders[i].ps);
    }
    free(d->shaders);
    d->shaders = NULL;
    d->shader_count = 0;
    d->shader_cap = 0;

    if (d->white_tex) {
        nano_ui_d3d11_destroy_texture(d->white_tex);
        d->white_tex = NULL;
    }
    SAFE_REL(d->staging);
    d->staging_w = 0;
    d->staging_h = 0;

    SAFE_REL(d->vbo); d->vbo_cap = 0;
    SAFE_REL(d->ibo); d->ibo_cap = 0;
    SAFE_REL(d->quad_vbo);
    SAFE_REL(d->cb_xform);
    SAFE_REL(d->cb_user); d->cb_user_cap = 0;

    for (int i = 0; i < 4; i++) SAFE_REL(d->blends[i]);
    SAFE_REL(d->rs_noclip);
    SAFE_REL(d->rs_clip);
    SAFE_REL(d->sampler);
    SAFE_REL(d->ps_opaque);
    SAFE_REL(d->ps_premul);
    SAFE_REL(d->ps_plain);
    SAFE_REL(d->layout);
    SAFE_REL(d->vs);

    SAFE_REL(d->swap_rtv);
    SAFE_REL(d->swap_tex);
    SAFE_REL(d->swap_chain);
    SAFE_REL(d->factory);
    SAFE_REL(d->ctx);
    SAFE_REL(d->dev);

    d->swap_w = 0;
    d->swap_h = 0;
    d->swap_cap_w = 0;
    d->swap_cap_h = 0;
    d->cur_target = NULL;
    d->bound_ps = NULL;
    d->bound_srv = NULL;
    d->bound_blend = -1;
    d->bound_clip = -1;
    d->pipeline_bound = 0;
    d->xform_valid = 0;
}

static int nui_init_device_resources(NanoUiD3D11 *d, int init_w, int init_h)
{
    if (!g_d3d_dlls.create_device || !g_d3d_dlls.create_dcomp || !g_d3d_dlls.compile) {
        return 0;
    }
    if (init_w < 1) init_w = 1;
    if (init_h < 1) init_h = 1;

    static const D3D_FEATURE_LEVEL levels[] = {
        D3D_FEATURE_LEVEL_11_1,
        D3D_FEATURE_LEVEL_11_0,
        D3D_FEATURE_LEVEL_10_1,
        D3D_FEATURE_LEVEL_10_0
    };
    D3D_FEATURE_LEVEL fl = D3D_FEATURE_LEVEL_11_0;
    HRESULT hr = g_d3d_dlls.create_device(
        NULL, D3D_DRIVER_TYPE_HARDWARE, NULL,
        D3D11_CREATE_DEVICE_BGRA_SUPPORT,
        levels, 4, D3D11_SDK_VERSION,
        &d->dev, &fl, &d->ctx);
    if (FAILED(hr)) {
        hr = g_d3d_dlls.create_device(
            NULL, D3D_DRIVER_TYPE_HARDWARE, NULL,
            D3D11_CREATE_DEVICE_BGRA_SUPPORT,
            levels + 1, 3, D3D11_SDK_VERSION,
            &d->dev, &fl, &d->ctx);
    }
    if (FAILED(hr) || !d->dev || !d->ctx) {
        return 0;
    }

    IDXGIDevice *dxgi_dev = NULL;
    IDXGIAdapter *adapter = NULL;
    hr = ID3D11Device_QueryInterface(d->dev, &NUI_IID_IDXGIDevice, (void **)&dxgi_dev);
    if (FAILED(hr) || !dxgi_dev) goto fail;
    hr = IDXGIDevice_GetAdapter(dxgi_dev, &adapter);
    if (FAILED(hr) || !adapter) goto fail;
    hr = IDXGIAdapter_GetParent(adapter, &NUI_IID_IDXGIFactory2, (void **)&d->factory);
    SAFE_REL(adapter);
    if (FAILED(hr) || !d->factory) goto fail;

    DXGI_SWAP_CHAIN_DESC1 scd;
    memset(&scd, 0, sizeof(scd));
    scd.Width = (UINT)init_w;
    scd.Height = (UINT)init_h;
    scd.Format = DXGI_FORMAT_B8G8R8A8_UNORM;
    scd.SampleDesc.Count = 1;
    scd.BufferUsage = DXGI_USAGE_RENDER_TARGET_OUTPUT;
    scd.BufferCount = NUI_SWAP_BUFFERS;
    scd.Scaling = DXGI_SCALING_STRETCH;
    scd.SwapEffect = DXGI_SWAP_EFFECT_FLIP_DISCARD;
    scd.AlphaMode = DXGI_ALPHA_MODE_PREMULTIPLIED;

    hr = IDXGIFactory2_CreateSwapChainForComposition(
        d->factory, (IUnknown *)d->dev, &scd, NULL, &d->swap_chain);
    if (FAILED(hr) || !d->swap_chain) {
        scd.SwapEffect = DXGI_SWAP_EFFECT_FLIP_SEQUENTIAL;
        hr = IDXGIFactory2_CreateSwapChainForComposition(
            d->factory, (IUnknown *)d->dev, &scd, NULL, &d->swap_chain);
    }
    if (FAILED(hr) || !d->swap_chain) goto fail;

    hr = g_d3d_dlls.create_dcomp(dxgi_dev, &NUI_IID_IDCompositionDevice, (void **)&d->dcomp);
    SAFE_REL(dxgi_dev);
    if (FAILED(hr) || !d->dcomp) goto fail;

    hr = d->dcomp->lpVtbl->CreateTargetForHwnd(d->dcomp, d->hwnd, FALSE, &d->dcomp_target);
    if (FAILED(hr) || !d->dcomp_target) goto fail;
    hr = d->dcomp->lpVtbl->CreateVisual(d->dcomp, &d->dcomp_visual);
    if (FAILED(hr) || !d->dcomp_visual) goto fail;
    hr = d->dcomp_visual->lpVtbl->SetContent(d->dcomp_visual, (IUnknown *)d->swap_chain);
    if (FAILED(hr)) goto fail;
    hr = d->dcomp_target->lpVtbl->SetRoot(d->dcomp_target, d->dcomp_visual);
    if (FAILED(hr)) goto fail;
    hr = d->dcomp->lpVtbl->Commit(d->dcomp);
    if (FAILED(hr)) goto fail;

    hr = IDXGISwapChain1_GetBuffer(d->swap_chain, 0, &NUI_IID_ID3D11Texture2D, (void **)&d->swap_tex);
    if (FAILED(hr) || !d->swap_tex) goto fail;
    hr = ID3D11Device_CreateRenderTargetView(d->dev, (ID3D11Resource *)d->swap_tex, NULL, &d->swap_rtv);
    if (FAILED(hr) || !d->swap_rtv) goto fail;
    d->swap_w = init_w;
    d->swap_h = init_h;
    d->swap_cap_w = init_w;
    d->swap_cap_h = init_h;

    /* Compile built-in vertex shader + input layout + plain/premul pixel shaders. */
    ID3DBlob *vs_blob = nui_compile_hlsl(NUI_HLSL_VS_SRC, strlen(NUI_HLSL_VS_SRC), "vs_4_0", "nano_vs.hlsl");
    if (!vs_blob) goto fail;
    hr = ID3D11Device_CreateVertexShader(
        d->dev, vs_blob->lpVtbl->GetBufferPointer(vs_blob),
        vs_blob->lpVtbl->GetBufferSize(vs_blob), NULL, &d->vs);
    if (SUCCEEDED(hr)) {
        static const D3D11_INPUT_ELEMENT_DESC ied[3] = {
            { "POSITION", 0, DXGI_FORMAT_R32G32_FLOAT,       0, 0,  D3D11_INPUT_PER_VERTEX_DATA, 0 },
            { "COLOR",    0, DXGI_FORMAT_R32G32B32A32_FLOAT, 0, 8,  D3D11_INPUT_PER_VERTEX_DATA, 0 },
            { "TEXCOORD", 0, DXGI_FORMAT_R32G32_FLOAT,       0, 24, D3D11_INPUT_PER_VERTEX_DATA, 0 }
        };
        hr = ID3D11Device_CreateInputLayout(
            d->dev, ied, 3,
            vs_blob->lpVtbl->GetBufferPointer(vs_blob),
            vs_blob->lpVtbl->GetBufferSize(vs_blob),
            &d->layout);
    }
    SAFE_REL(vs_blob);
    if (FAILED(hr) || !d->vs || !d->layout) goto fail;

    ID3DBlob *ps_blob = nui_compile_hlsl(NUI_HLSL_PS_PLAIN_SRC, strlen(NUI_HLSL_PS_PLAIN_SRC), "ps_4_0", "nano_ps_plain.hlsl");
    if (!ps_blob) goto fail;
    hr = ID3D11Device_CreatePixelShader(
        d->dev, ps_blob->lpVtbl->GetBufferPointer(ps_blob),
        ps_blob->lpVtbl->GetBufferSize(ps_blob), NULL, &d->ps_plain);
    SAFE_REL(ps_blob);
    if (FAILED(hr) || !d->ps_plain) goto fail;

    ID3DBlob *pm_blob = nui_compile_hlsl(NUI_HLSL_PS_PREMUL_SRC, strlen(NUI_HLSL_PS_PREMUL_SRC), "ps_4_0", "nano_ps_premul.hlsl");
    if (!pm_blob) goto fail;
    hr = ID3D11Device_CreatePixelShader(
        d->dev, pm_blob->lpVtbl->GetBufferPointer(pm_blob),
        pm_blob->lpVtbl->GetBufferSize(pm_blob), NULL, &d->ps_premul);
    SAFE_REL(pm_blob);
    if (FAILED(hr) || !d->ps_premul) goto fail;

    ID3DBlob *op_blob = nui_compile_hlsl(NUI_HLSL_PS_OPAQUE_SRC, strlen(NUI_HLSL_PS_OPAQUE_SRC), "ps_4_0", "nano_ps_opaque.hlsl");
    if (!op_blob) goto fail;
    hr = ID3D11Device_CreatePixelShader(
        d->dev, op_blob->lpVtbl->GetBufferPointer(op_blob),
        op_blob->lpVtbl->GetBufferSize(op_blob), NULL, &d->ps_opaque);
    SAFE_REL(op_blob);
    if (FAILED(hr) || !d->ps_opaque) goto fail;

    /* Sampler, rasterizer states, blend states. */
    D3D11_SAMPLER_DESC sd;
    memset(&sd, 0, sizeof(sd));
    sd.Filter = D3D11_FILTER_MIN_MAG_MIP_LINEAR;
    sd.AddressU = D3D11_TEXTURE_ADDRESS_CLAMP;
    sd.AddressV = D3D11_TEXTURE_ADDRESS_CLAMP;
    sd.AddressW = D3D11_TEXTURE_ADDRESS_CLAMP;
    sd.ComparisonFunc = D3D11_COMPARISON_NEVER;
    sd.MaxLOD = D3D11_FLOAT32_MAX;
    if (FAILED(ID3D11Device_CreateSamplerState(d->dev, &sd, &d->sampler))) goto fail;

    D3D11_RASTERIZER_DESC rd;
    memset(&rd, 0, sizeof(rd));
    rd.FillMode = D3D11_FILL_SOLID;
    rd.CullMode = D3D11_CULL_NONE;
    rd.DepthClipEnable = FALSE;
    rd.ScissorEnable = FALSE;
    if (FAILED(ID3D11Device_CreateRasterizerState(d->dev, &rd, &d->rs_noclip))) goto fail;
    rd.ScissorEnable = TRUE;
    if (FAILED(ID3D11Device_CreateRasterizerState(d->dev, &rd, &d->rs_clip))) goto fail;

    if (!nui_create_blend(d->dev, FALSE,
            D3D11_BLEND_ONE, D3D11_BLEND_ZERO, D3D11_BLEND_OP_ADD,
            D3D11_BLEND_ONE, D3D11_BLEND_ZERO, D3D11_BLEND_OP_ADD,
            &d->blends[NANO_D3D11_BLEND_NONE])) goto fail;
    if (!nui_create_blend(d->dev, TRUE,
            D3D11_BLEND_SRC_ALPHA, D3D11_BLEND_INV_SRC_ALPHA, D3D11_BLEND_OP_ADD,
            D3D11_BLEND_ONE, D3D11_BLEND_INV_SRC_ALPHA, D3D11_BLEND_OP_ADD,
            &d->blends[NANO_D3D11_BLEND_ALPHA])) goto fail;
    if (!nui_create_blend(d->dev, TRUE,
            D3D11_BLEND_ONE, D3D11_BLEND_INV_SRC_ALPHA, D3D11_BLEND_OP_ADD,
            D3D11_BLEND_ONE, D3D11_BLEND_INV_SRC_ALPHA, D3D11_BLEND_OP_ADD,
            &d->blends[NANO_D3D11_BLEND_PREMUL])) goto fail;
    if (!nui_create_blend(d->dev, TRUE,
            D3D11_BLEND_SRC_ALPHA, D3D11_BLEND_INV_SRC_ALPHA, D3D11_BLEND_OP_ADD,
            D3D11_BLEND_ONE, D3D11_BLEND_ONE, D3D11_BLEND_OP_MAX,
            &d->blends[NANO_D3D11_BLEND_TRANSPARENT_DRAW])) goto fail;

    /* 1x1 opaque white fallback texture. */
    d->white_tex = nano_ui_d3d11_create_texture(d, 1, 1, 0);
    if (!d->white_tex) goto fail;
    const uint8_t white[4] = { 255, 255, 255, 255 };
    nano_ui_d3d11_update_texture(d, d->white_tex, 0, 0, 1, 1, white, 4);

    if (!nui_create_dynamic_buffer(d->dev, D3D11_BIND_VERTEX_BUFFER, 4 * sizeof(SDL_Vertex), &d->quad_vbo)) goto fail;
    if (!nui_create_dynamic_buffer(d->dev, D3D11_BIND_CONSTANT_BUFFER, 16, &d->cb_xform)) goto fail;

    d->cur_w = init_w;
    d->cur_h = init_h;
    d->cur_blend = NANO_D3D11_BLEND_ALPHA;
    d->bound_blend = -1;
    d->bound_clip = -1;
    nano_ui_d3d11_set_target(d, NULL, NANO_D3D11_BLEND_ALPHA);
    return 1;

fail:
    SAFE_REL(adapter);
    SAFE_REL(dxgi_dev);
    nui_release_device_resources(d);
    return 0;
}

static void nui_handle_device_lost(NanoUiD3D11 *d)
{
    int w = d->swap_w > 0 ? d->swap_w : 1;
    int h = d->swap_h > 0 ? d->swap_h : 1;
    RECT cr;
    if (d->hwnd && GetClientRect(d->hwnd, &cr) && cr.right > cr.left && cr.bottom > cr.top) {
        w = cr.right - cr.left;
        h = cr.bottom - cr.top;
    }
    nui_release_device_resources(d);
    int recovered = nui_init_device_resources(d, w, h);
    SDL_Event ev;
    memset(&ev, 0, sizeof(ev));
    ev.type = recovered ? SDL_EVENT_RENDER_DEVICE_RESET : SDL_EVENT_RENDER_DEVICE_LOST;
    ev.render.windowID = d->window_id;
    SDL_PushEvent(&ev);
}

/* ---- Public window + lifecycle API ---- */

NanoUiD3D11 *nano_ui_d3d11_create_window_and_renderer(
    const char *title_utf8,
    int w,
    int h,
    SDL_WindowFlags flags,
    int transparent,
    SDL_Window **out_win)
{
    if (out_win) *out_win = NULL;
    const char *vdrv = SDL_GetCurrentVideoDriver();
    if (!vdrv || strcmp(vdrv, "windows") != 0) {
        return NULL;
    }
    nui_load_dlls();
    if (!g_d3d_dlls.create_device || !g_d3d_dlls.create_dcomp || !g_d3d_dlls.compile) {
        return NULL;
    }
    if (!nui_ensure_window_class()) {
        return NULL;
    }

    int cw = w > 0 ? w : 800;
    int ch = h > 0 ? h : 600;
    bool borderless = (flags & SDL_WINDOW_BORDERLESS) != 0;
    bool resizable = (flags & SDL_WINDOW_RESIZABLE) != 0;
    bool topmost = (flags & SDL_WINDOW_ALWAYS_ON_TOP) != 0;
    bool hidden = (flags & SDL_WINDOW_HIDDEN) != 0;
    bool fullscreen = (flags & SDL_WINDOW_FULLSCREEN) != 0;

    DWORD style = WS_CLIPSIBLINGS | WS_SYSMENU | WS_MINIMIZEBOX;
    if (borderless) {
        style |= WS_POPUP;
    } else {
        style |= WS_OVERLAPPED | WS_CAPTION;
    }
    if (resizable) {
        style |= WS_THICKFRAME | WS_MAXIMIZEBOX;
    }
    DWORD ex_style = WS_EX_NOREDIRECTIONBITMAP | WS_EX_APPWINDOW;
    if (topmost) {
        ex_style |= WS_EX_TOPMOST;
    }

    RECT adj = { 0, 0, cw, ch };
    if (!borderless) {
        if (g_d3d_dlls.adjust_rect_dpi && g_d3d_dlls.dpi_for_system) {
            UINT dpi = g_d3d_dlls.dpi_for_system();
            g_d3d_dlls.adjust_rect_dpi(&adj, style, FALSE, ex_style, dpi ? dpi : 96);
        } else {
            AdjustWindowRectEx(&adj, style, FALSE, ex_style);
        }
    }
    int outer_w = adj.right - adj.left;
    int outer_h = adj.bottom - adj.top;

    /* Center default windows on the primary monitor's usable work area. */
    int pos_x = CW_USEDEFAULT;
    int pos_y = CW_USEDEFAULT;
    POINT origin = { 0, 0 };
    HMONITOR mon = MonitorFromPoint(origin, MONITOR_DEFAULTTOPRIMARY);
    if (mon) {
        MONITORINFO mi;
        memset(&mi, 0, sizeof(mi));
        mi.cbSize = sizeof(mi);
        if (GetMonitorInfoW(mon, &mi)) {
            int work_w = mi.rcWork.right - mi.rcWork.left;
            int work_h = mi.rcWork.bottom - mi.rcWork.top;
            pos_x = mi.rcWork.left + (work_w - outer_w) / 2;
            pos_y = mi.rcWork.top + (work_h - outer_h) / 2;
        }
    }

    WCHAR title_buf[512];
    title_buf[0] = 0;
    if (title_utf8 && *title_utf8) {
        MultiByteToWideChar(CP_UTF8, 0, title_utf8, -1, title_buf, (int)(sizeof(title_buf) / sizeof(title_buf[0])));
    }

    HWND hwnd = CreateWindowExW(
        ex_style, NUI_D3D_CLASS_NAME, title_buf, style,
        pos_x, pos_y, outer_w, outer_h,
        NULL, NULL, GetModuleHandleW(NULL), NULL);
    if (!hwnd) {
        return NULL;
    }

    /* Apply Windows 10/11 dark title bar matching system theme. */
    if (g_d3d_dlls.dwm_set_attr && SDL_GetSystemTheme() == SDL_SYSTEM_THEME_DARK) {
        BOOL dark = TRUE;
        if (FAILED(g_d3d_dlls.dwm_set_attr(hwnd, 20 /* DWMWA_USE_IMMERSIVE_DARK_MODE */, &dark, sizeof(dark)))) {
            g_d3d_dlls.dwm_set_attr(hwnd, 19, &dark, sizeof(dark));
        }
    }

    SDL_PropertiesID props = SDL_CreateProperties();
    if (!props) {
        DestroyWindow(hwnd);
        return NULL;
    }
    SDL_SetPointerProperty(props, SDL_PROP_WINDOW_CREATE_WIN32_HWND_POINTER, hwnd);
    SDL_SetBooleanProperty(props, SDL_PROP_WINDOW_CREATE_HIGH_PIXEL_DENSITY_BOOLEAN, true);
    SDL_Window *win = SDL_CreateWindowWithProperties(props);
    SDL_DestroyProperties(props);
    if (!win) {
        DestroyWindow(hwnd);
        return NULL;
    }
    SetPropW(hwnd, NUI_OWNS_HWND_PROP, (HANDLE)(INT_PTR)1);
    if (topmost) {
        SDL_SetWindowAlwaysOnTop(win, true);
    }

    RECT cr;
    int actual_w = cw, actual_h = ch;
    if (GetClientRect(hwnd, &cr) && cr.right > cr.left && cr.bottom > cr.top) {
        actual_w = cr.right - cr.left;
        actual_h = cr.bottom - cr.top;
    }

    NanoUiD3D11 *d = (NanoUiD3D11 *)calloc(1, sizeof(NanoUiD3D11));
    if (!d) {
        nano_ui_d3d11_destroy_window(win);
        return NULL;
    }
    d->hwnd = hwnd;
    d->win = win;
    d->window_id = SDL_GetWindowID(win);
    d->transparent = transparent != 0;
    d->vsync = 1;
    d->scale = 1.0f;

    if (!nui_init_device_resources(d, actual_w, actual_h)) {
        free(d);
        nano_ui_d3d11_destroy_window(win);
        return NULL;
    }

    if (fullscreen) {
        SDL_SetWindowFullscreen(win, true);
    }
    if (!hidden) {
        SDL_ShowWindow(win);
    }
    if (out_win) *out_win = win;
    return d;
}

void nano_ui_d3d11_destroy(NanoUiD3D11 *d)
{
    if (!d) return;
    nui_release_device_resources(d);
    free(d);
}

void nano_ui_d3d11_destroy_window(SDL_Window *win)
{
    if (!win) return;
    SDL_PropertiesID props = SDL_GetWindowProperties(win);
    HWND hwnd = props ? (HWND)SDL_GetPointerProperty(props, SDL_PROP_WINDOW_WIN32_HWND_POINTER, NULL) : NULL;
    int owns = hwnd && GetPropW(hwnd, NUI_OWNS_HWND_PROP) != NULL;
    if (owns) {
        RemovePropW(hwnd, NUI_OWNS_HWND_PROP);
    }
    SDL_DestroyWindow(win);
    if (owns && IsWindow(hwnd)) {
        DestroyWindow(hwnd);
    }
}

int nano_ui_d3d11_has_shaders(NanoUiD3D11 *d)
{
    return (d && d->dev && g_d3d_dlls.compile) ? 1 : 0;
}

void nano_ui_d3d11_output_size(NanoUiD3D11 *d, int *out_w, int *out_h)
{
    int w = 0, h = 0;
    if (d && d->win) {
        SDL_GetWindowSizeInPixels(d->win, &w, &h);
        if (w <= 0 || h <= 0) {
            w = d->swap_w;
            h = d->swap_h;
        }
    }
    if (out_w) *out_w = w;
    if (out_h) *out_h = h;
}

void nano_ui_d3d11_swapchain_size(NanoUiD3D11 *d, int *out_w, int *out_h)
{
    int w = d ? d->swap_w : 0;
    int h = d ? d->swap_h : 0;
    if (out_w) *out_w = w;
    if (out_h) *out_h = h;
}

void nano_ui_d3d11_swapchain_capacity(NanoUiD3D11 *d, int *out_w, int *out_h)
{
    int w = d ? d->swap_cap_w : 0;
    int h = d ? d->swap_cap_h : 0;
    if (out_w) *out_w = w;
    if (out_h) *out_h = h;
}

int nano_ui_d3d11_is_oversized(NanoUiD3D11 *d)
{
    return (d && (d->swap_cap_w != d->swap_w || d->swap_cap_h != d->swap_h)) ? 1 : 0;
}

static int nui_bucket_dim(int n)
{
    int want = n + NUI_SWAP_GROW_MARGIN;
    int rounded = ((want + NUI_SWAP_BUCKET - 1) / NUI_SWAP_BUCKET) * NUI_SWAP_BUCKET;
    if (rounded < NUI_SWAP_BUCKET) rounded = NUI_SWAP_BUCKET;
    if (rounded > NUI_SWAP_MAX_DIM) rounded = n <= NUI_SWAP_MAX_DIM ? NUI_SWAP_MAX_DIM : n;
    return rounded;
}

int nano_ui_d3d11_resize_live(NanoUiD3D11 *d, int w, int h, int bucketed)
{
    if (!d || !d->dev || !d->swap_chain) return 0;
    if (w < 1) w = 1;
    if (h < 1) h = 1;

    int cap_w = w;
    int cap_h = h;
    if (bucketed) {
        if (d->swap_rtv && w <= d->swap_cap_w && h <= d->swap_cap_h) {
            d->swap_w = w;
            d->swap_h = h;
            if (!d->cur_target) {
                d->cur_w = w;
                d->cur_h = h;
                d->xform_valid = 0;
                d->bound_clip = -1;
            }
            return 1;
        }
        cap_w = nui_bucket_dim(w);
        cap_h = nui_bucket_dim(h);
        if (cap_w < d->swap_cap_w) cap_w = d->swap_cap_w;
        if (cap_h < d->swap_cap_h) cap_h = d->swap_cap_h;
    } else if (d->swap_rtv && w == d->swap_cap_w && h == d->swap_cap_h) {
        d->swap_w = w;
        d->swap_h = h;
        if (!d->cur_target) {
            d->cur_w = w;
            d->cur_h = h;
            d->xform_valid = 0;
            d->bound_clip = -1;
        }
        return 1;
    }

    ID3D11DeviceContext_OMSetRenderTargets(d->ctx, 0, NULL, NULL);
    nui_unbind_ps_srv(d);
    SAFE_REL(d->swap_rtv);
    SAFE_REL(d->swap_tex);

    HRESULT hr = IDXGISwapChain1_ResizeBuffers(
        d->swap_chain, NUI_SWAP_BUFFERS, (UINT)cap_w, (UINT)cap_h,
        DXGI_FORMAT_B8G8R8A8_UNORM, 0);
    if (hr == DXGI_ERROR_DEVICE_REMOVED || hr == DXGI_ERROR_DEVICE_RESET) {
        nui_handle_device_lost(d);
        return 0;
    }
    if (FAILED(hr)) {
        return 0;
    }

    hr = IDXGISwapChain1_GetBuffer(d->swap_chain, 0, &NUI_IID_ID3D11Texture2D, (void **)&d->swap_tex);
    if (FAILED(hr) || !d->swap_tex) return 0;
    hr = ID3D11Device_CreateRenderTargetView(d->dev, (ID3D11Resource *)d->swap_tex, NULL, &d->swap_rtv);
    if (FAILED(hr) || !d->swap_rtv) {
        SAFE_REL(d->swap_tex);
        return 0;
    }
    d->swap_cap_w = cap_w;
    d->swap_cap_h = cap_h;
    d->swap_w = w;
    d->swap_h = h;
    if (!d->cur_target) {
        d->cur_w = w;
        d->cur_h = h;
        d->xform_valid = 0;
        d->bound_clip = -1;
    }
    return 1;
}

int nano_ui_d3d11_resize(NanoUiD3D11 *d, int w, int h)
{
    return nano_ui_d3d11_resize_live(d, w, h, 0);
}

/* ---- Textures ---- */

NanoUiD3D11Tex *nano_ui_d3d11_create_texture(NanoUiD3D11 *d, int w, int h, int render_target)
{
    if (!d || !d->dev || w <= 0 || h <= 0) return NULL;
    NanoUiD3D11Tex *t = (NanoUiD3D11Tex *)calloc(1, sizeof(NanoUiD3D11Tex));
    if (!t) return NULL;

    D3D11_TEXTURE2D_DESC td;
    memset(&td, 0, sizeof(td));
    td.Width = (UINT)w;
    td.Height = (UINT)h;
    td.MipLevels = 1;
    td.ArraySize = 1;
    td.Format = DXGI_FORMAT_R8G8B8A8_UNORM;
    td.SampleDesc.Count = 1;
    td.Usage = D3D11_USAGE_DEFAULT;
    td.BindFlags = D3D11_BIND_SHADER_RESOURCE | (render_target ? D3D11_BIND_RENDER_TARGET : 0);

    if (FAILED(ID3D11Device_CreateTexture2D(d->dev, &td, NULL, &t->tex))) {
        free(t);
        return NULL;
    }
    if (FAILED(ID3D11Device_CreateShaderResourceView(d->dev, (ID3D11Resource *)t->tex, NULL, &t->srv))) {
        SAFE_REL(t->tex);
        free(t);
        return NULL;
    }
    if (render_target) {
        if (FAILED(ID3D11Device_CreateRenderTargetView(d->dev, (ID3D11Resource *)t->tex, NULL, &t->rtv))) {
            SAFE_REL(t->srv);
            SAFE_REL(t->tex);
            free(t);
            return NULL;
        }
    }
    t->w = w;
    t->h = h;
    return t;
}

void nano_ui_d3d11_destroy_texture(NanoUiD3D11Tex *tex)
{
    if (!tex) return;
    SAFE_REL(tex->rtv);
    SAFE_REL(tex->srv);
    SAFE_REL(tex->tex);
    free(tex);
}

int nano_ui_d3d11_update_texture(
    NanoUiD3D11 *d,
    NanoUiD3D11Tex *tex,
    int x,
    int y,
    int w,
    int h,
    const uint8_t *pixels,
    int pitch)
{
    if (!d || !d->ctx || !tex || !tex->tex || !pixels || w <= 0 || h <= 0) return 0;
    D3D11_BOX box;
    box.left = (UINT)x;
    box.top = (UINT)y;
    box.front = 0;
    box.right = (UINT)(x + w);
    box.bottom = (UINT)(y + h);
    box.back = 1;
    ID3D11DeviceContext_UpdateSubresource(d->ctx, (ID3D11Resource *)tex->tex, 0, &box, pixels, (UINT)pitch, 0);
    return 1;
}

/* ---- Pass state, pipelines, and drawing ---- */

static void nui_apply_clip(NanoUiD3D11 *d)
{
    int need_viewport_clip = (!d->cur_target && (d->swap_w < d->swap_cap_w || d->swap_h < d->swap_cap_h));
    if (d->has_clip || need_viewport_clip) {
        D3D11_RECT r;
        if (d->has_clip) {
            r = d->clip;
            if (need_viewport_clip) {
                if (r.left < 0) r.left = 0;
                if (r.top < 0) r.top = 0;
                if (r.right > d->swap_w) r.right = d->swap_w;
                if (r.bottom > d->swap_h) r.bottom = d->swap_h;
            }
        } else {
            r.left = 0;
            r.top = 0;
            r.right = d->swap_w;
            r.bottom = d->swap_h;
        }
        if (r.right < r.left) r.right = r.left;
        if (r.bottom < r.top) r.bottom = r.top;
        if (d->bound_clip != 1) {
            ID3D11DeviceContext_RSSetState(d->ctx, d->rs_clip);
            d->bound_clip = 1;
        }
        ID3D11DeviceContext_RSSetScissorRects(d->ctx, 1, &r);
    } else if (d->bound_clip != 0) {
        ID3D11DeviceContext_RSSetState(d->ctx, d->rs_noclip);
        d->bound_clip = 0;
    }
}

static void nui_apply_blend(NanoUiD3D11 *d, int mode)
{
    if (mode < 0 || mode > 3) mode = NANO_D3D11_BLEND_ALPHA;
    if (d->bound_blend != mode) {
        static const float factor[4] = { 0.f, 0.f, 0.f, 0.f };
        ID3D11DeviceContext_OMSetBlendState(d->ctx, d->blends[mode], factor, 0xFFFFFFFFu);
        d->bound_blend = mode;
    }
}

static void nui_bind_pipeline(NanoUiD3D11 *d)
{
    if (!d->pipeline_bound) {
        ID3D11DeviceContext_IASetInputLayout(d->ctx, d->layout);
        ID3D11DeviceContext_VSSetShader(d->ctx, d->vs, NULL, 0);
        ID3D11DeviceContext_VSSetConstantBuffers(d->ctx, 0, 1, &d->cb_xform);
        ID3D11DeviceContext_PSSetSamplers(d->ctx, 0, 1, &d->sampler);
        d->pipeline_bound = 1;
    }
}

static void nui_update_xform(NanoUiD3D11 *d, float ox, float oy, float scale)
{
    if (d->xform_valid && ox == d->xform_ox && oy == d->xform_oy &&
        scale == d->xform_scale && d->cur_w == d->xform_w && d->cur_h == d->xform_h) {
        return;
    }
    D3D11_MAPPED_SUBRESOURCE m;
    if (SUCCEEDED(ID3D11DeviceContext_Map(d->ctx, (ID3D11Resource *)d->cb_xform, 0, D3D11_MAP_WRITE_DISCARD, 0, &m))) {
        float *f = (float *)m.pData;
        float sx = 2.0f * scale / (float)d->cur_w;
        float sy = -2.0f * scale / (float)d->cur_h;
        f[0] = sx;
        f[1] = sy;
        f[2] = -ox * sx - 1.0f;
        f[3] = -oy * sy + 1.0f;
        ID3D11DeviceContext_Unmap(d->ctx, (ID3D11Resource *)d->cb_xform, 0);
        d->xform_ox = ox;
        d->xform_oy = oy;
        d->xform_scale = scale;
        d->xform_w = d->cur_w;
        d->xform_h = d->cur_h;
        d->xform_valid = 1;
    }
}

static int nui_upload_dynamic(
    NanoUiD3D11 *d,
    UINT bind_flags,
    ID3D11Buffer **buf,
    size_t *cap,
    size_t min_cap,
    const void *data,
    size_t bytes)
{
    if (bytes == 0) return 1;
    if (*cap < bytes || !*buf) {
        size_t c = *cap < min_cap ? min_cap : *cap;
        while (c < bytes && c <= SIZE_MAX / 2) c *= 2;
        if (c < bytes) c = bytes;
        if (bind_flags == D3D11_BIND_CONSTANT_BUFFER) {
            c = (c + 15u) & ~(size_t)15u;
        }
        ID3D11Buffer *nb = NULL;
        if (!nui_create_dynamic_buffer(d->dev, bind_flags, c, &nb)) {
            return 0;
        }
        SAFE_REL(*buf);
        *buf = nb;
        *cap = c;
    }
    D3D11_MAPPED_SUBRESOURCE m;
    if (FAILED(ID3D11DeviceContext_Map(d->ctx, (ID3D11Resource *)*buf, 0, D3D11_MAP_WRITE_DISCARD, 0, &m))) {
        return 0;
    }
    memcpy(m.pData, data, bytes);
    ID3D11DeviceContext_Unmap(d->ctx, (ID3D11Resource *)*buf, 0);
    return 1;
}

int nano_ui_d3d11_set_target(NanoUiD3D11 *d, NanoUiD3D11Tex *target, int blend_mode)
{
    if (!d || !d->ctx) return 0;
    nui_unbind_ps_srv(d);
    ID3D11RenderTargetView *rtv = NULL;
    int w = 0, h = 0;
    if (target) {
        if (!target->rtv) return 0;
        rtv = target->rtv;
        w = target->w;
        h = target->h;
    } else {
        if (!d->swap_rtv) return 0;
        rtv = d->swap_rtv;
        w = d->swap_w;
        h = d->swap_h;
    }
    if (w <= 0 || h <= 0) return 0;
    d->cur_target = target;
    d->cur_w = w;
    d->cur_h = h;
    d->cur_blend = blend_mode;
    d->xform_valid = 0;
    d->bound_clip = -1;
    ID3D11DeviceContext_OMSetRenderTargets(d->ctx, 1, &rtv, NULL);
    D3D11_VIEWPORT vp = { 0.f, 0.f, (float)w, (float)h, 0.f, 1.f };
    ID3D11DeviceContext_RSSetViewports(d->ctx, 1, &vp);
    return 1;
}

NanoUiD3D11Tex *nano_ui_d3d11_get_target(NanoUiD3D11 *d)
{
    return d ? d->cur_target : NULL;
}

void nano_ui_d3d11_set_blend(NanoUiD3D11 *d, int blend_mode)
{
    if (!d) return;
    d->cur_blend = blend_mode;
}

int nano_ui_d3d11_get_blend(NanoUiD3D11 *d)
{
    return d ? d->cur_blend : NANO_D3D11_BLEND_ALPHA;
}

static void nui_fill_solid_rect(NanoUiD3D11 *d, float pw, float ph, float r, float g, float b, float a)
{
    if (!d || !d->ctx || !d->ps_plain || !d->white_tex || !d->white_tex->srv || pw <= 0.f || ph <= 0.f) {
        return;
    }
    nui_bind_pipeline(d);
    nui_update_xform(d, 0.f, 0.f, 1.f);
    nui_apply_clip(d);
    nui_apply_blend(d, NANO_D3D11_BLEND_NONE);
    if (d->bound_ps != d->ps_plain) {
        ID3D11DeviceContext_PSSetShader(d->ctx, d->ps_plain, NULL, 0);
        d->bound_ps = d->ps_plain;
    }
    if (d->bound_srv != d->white_tex->srv) {
        ID3D11DeviceContext_PSSetShaderResources(d->ctx, 0, 1, &d->white_tex->srv);
        d->bound_srv = d->white_tex->srv;
    }
    const SDL_FColor col = { r, g, b, a };
    const SDL_Vertex quad[4] = {
        { { 0.f, 0.f }, col, { 0.f, 0.f } },
        { { pw,  0.f }, col, { 1.f, 0.f } },
        { { 0.f, ph  }, col, { 0.f, 1.f } },
        { { pw,  ph  }, col, { 1.f, 1.f } }
    };
    D3D11_MAPPED_SUBRESOURCE m;
    if (SUCCEEDED(ID3D11DeviceContext_Map(d->ctx, (ID3D11Resource *)d->quad_vbo, 0, D3D11_MAP_WRITE_DISCARD, 0, &m))) {
        memcpy(m.pData, quad, sizeof(quad));
        ID3D11DeviceContext_Unmap(d->ctx, (ID3D11Resource *)d->quad_vbo, 0);
        UINT stride = (UINT)sizeof(SDL_Vertex);
        UINT offset = 0;
        ID3D11DeviceContext_IASetVertexBuffers(d->ctx, 0, 1, &d->quad_vbo, &stride, &offset);
        ID3D11DeviceContext_IASetPrimitiveTopology(d->ctx, D3D11_PRIMITIVE_TOPOLOGY_TRIANGLESTRIP);
        ID3D11DeviceContext_Draw(d->ctx, 4, 0);
    }
}

void nano_ui_d3d11_clear(NanoUiD3D11 *d, uint8_t r, uint8_t g, uint8_t b, uint8_t a)
{
    if (!d || !d->ctx) return;
    ID3D11RenderTargetView *rtv = d->cur_target ? d->cur_target->rtv : d->swap_rtv;
    if (!rtv) return;
    if (d->cur_target) {
        float col[4] = {
            (float)r / 255.f,
            (float)g / 255.f,
            (float)b / 255.f,
            (float)a / 255.f
        };
        ID3D11DeviceContext_ClearRenderTargetView(d->ctx, rtv, col);
        return;
    }
    /* The DirectComposition swapchain uses DXGI_ALPHA_MODE_PREMULTIPLIED. Keep
     * opaque windows at alpha 1.0 inside the active client rect and clear any
     * bucketed excess outside (swap_w, swap_h) to transparent black (0,0,0,0). */
    float eff_a = d->transparent ? ((float)a / 255.f) : 1.0f;
    float scale_rgb = d->transparent ? eff_a : 1.0f;
    float rf = ((float)r / 255.f) * scale_rgb;
    float gf = ((float)g / 255.f) * scale_rgb;
    float bf = ((float)b / 255.f) * scale_rgb;
    if (d->swap_w < d->swap_cap_w || d->swap_h < d->swap_cap_h) {
        static const float transparent_black[4] = { 0.f, 0.f, 0.f, 0.f };
        ID3D11DeviceContext_ClearRenderTargetView(d->ctx, rtv, transparent_black);
        nui_fill_solid_rect(d, (float)d->swap_w, (float)d->swap_h, rf, gf, bf, eff_a);
    } else {
        float col[4] = { rf, gf, bf, eff_a };
        ID3D11DeviceContext_ClearRenderTargetView(d->ctx, rtv, col);
    }
}

void nano_ui_d3d11_begin_pass(NanoUiD3D11 *d, float scale, int index_total)
{
    if (!d || !d->ctx) return;
    /* DXGI_SWAP_EFFECT_FLIP_SEQUENTIAL unbinds the swapchain RTV on every
     * Present; re-bind the active render target and viewport at pass start. */
    ID3D11RenderTargetView *rtv = d->cur_target ? d->cur_target->rtv : d->swap_rtv;
    int w = d->cur_target ? d->cur_target->w : d->swap_w;
    int h = d->cur_target ? d->cur_target->h : d->swap_h;
    if (rtv && w > 0 && h > 0) {
        d->cur_w = w;
        d->cur_h = h;
        ID3D11DeviceContext_OMSetRenderTargets(d->ctx, 1, &rtv, NULL);
        D3D11_VIEWPORT vp = { 0.f, 0.f, (float)w, (float)h, 0.f, 1.f };
        ID3D11DeviceContext_RSSetViewports(d->ctx, 1, &vp);
    }
    d->scale = scale > 0.f ? scale : 1.f;
    d->origin_x = 0.f;
    d->origin_y = 0.f;
    d->index_total = index_total > 0 ? index_total : 0;
    d->uploaded_verts = NULL;
    d->uploaded_vert_count = 0;
    d->uploaded_indices = NULL;
    d->uploaded_index_count = 0;
    d->has_clip = 0;
    d->bound_ps = NULL;
    d->bound_srv = NULL;
    d->bound_blend = -1;
    d->bound_clip = -1;
    d->pipeline_bound = 0;
    d->xform_valid = 0;
    nui_apply_clip(d);
}

void nano_ui_d3d11_end_pass(NanoUiD3D11 *d)
{
    if (!d || !d->ctx) return;
    d->has_clip = 0;
    nui_apply_clip(d);
    nui_unbind_ps_srv(d);
}

void nano_ui_d3d11_set_clip(NanoUiD3D11 *d, int has_clip, int x, int y, int w, int h)
{
    if (!d || !d->ctx) return;
    d->has_clip = has_clip != 0;
    int cw = w > 0 ? w : 0;
    int ch = h > 0 ? h : 0;
    d->clip.left = x;
    d->clip.top = y;
    d->clip.right = x + cw;
    d->clip.bottom = y + ch;
    nui_apply_clip(d);
}

void nano_ui_d3d11_set_origin(NanoUiD3D11 *d, float ox, float oy)
{
    if (!d) return;
    d->origin_x = ox;
    d->origin_y = oy;
    d->xform_valid = 0;
}

static ID3D11PixelShader *nui_resolve_ps(NanoUiD3D11 *d, uint64_t hash, const uint8_t *hlsl, int hlsl_len)
{
    if (!d || !d->dev || !hlsl || hlsl_len <= 0) return NULL;
    for (int i = 0; i < d->shader_count; i++) {
        if (d->shaders[i].hash == hash) {
            return d->shaders[i].ps;
        }
    }
    if (d->shader_count == d->shader_cap) {
        int new_cap = d->shader_cap > 0 ? d->shader_cap * 2 : 16;
        NuiD3DShaderEntry *grown = (NuiD3DShaderEntry *)realloc(
            d->shaders, (size_t)new_cap * sizeof(*grown));
        if (!grown) return NULL;
        d->shaders = grown;
        d->shader_cap = new_cap;
    }
    NuiD3DShaderEntry *entry = &d->shaders[d->shader_count++];
    entry->hash = hash;
    entry->ps = NULL;

    ID3DBlob *blob = nui_compile_hlsl((const char *)hlsl, (size_t)hlsl_len, "ps_4_0", "nano_custom_ps.hlsl");
    if (!blob) {
        blob = nui_compile_hlsl((const char *)hlsl, (size_t)hlsl_len, "ps_5_0", "nano_custom_ps.hlsl");
    }
    if (!blob) return NULL;
    HRESULT hr = ID3D11Device_CreatePixelShader(
        d->dev,
        blob->lpVtbl->GetBufferPointer(blob),
        blob->lpVtbl->GetBufferSize(blob),
        NULL,
        &entry->ps);
    SAFE_REL(blob);
    if (FAILED(hr)) {
        entry->ps = NULL;
    }
    return entry->ps;
}

static int nui_draw_indexed(
    NanoUiD3D11 *d,
    ID3D11PixelShader *ps,
    NanoUiD3D11Tex *texture,
    int blend_mode,
    const uint8_t *verts,
    int vert_count,
    const uint8_t *indices,
    int index_start,
    int index_n,
    const uint8_t *uniform_bytes,
    int uniform_len)
{
    if (!d || !d->ctx || !ps || !verts || !indices || vert_count <= 0 || index_n < 3) return 0;
    if (d->cur_w <= 0 || d->cur_h <= 0) return 0;

    nui_bind_pipeline(d);
    nui_update_xform(d, d->origin_x, d->origin_y, d->scale);
    nui_apply_clip(d);
    nui_apply_blend(d, blend_mode);

    if (d->bound_ps != ps) {
        ID3D11DeviceContext_PSSetShader(d->ctx, ps, NULL, 0);
        d->bound_ps = ps;
    }
    ID3D11ShaderResourceView *srv = (texture && texture->srv) ? texture->srv : d->white_tex->srv;
    if (d->bound_srv != srv) {
        ID3D11DeviceContext_PSSetShaderResources(d->ctx, 0, 1, &srv);
        d->bound_srv = srv;
    }
    if (uniform_len > 0 && uniform_bytes) {
        size_t aligned = ((size_t)uniform_len + 15u) & ~(size_t)15u;
        if (!nui_upload_dynamic(d, D3D11_BIND_CONSTANT_BUFFER, &d->cb_user, &d->cb_user_cap,
                                aligned < 256 ? 256 : aligned, uniform_bytes, (size_t)uniform_len)) {
            return 0;
        }
        ID3D11DeviceContext_PSSetConstantBuffers(d->ctx, 0, 1, &d->cb_user);
    }

    if (d->uploaded_verts != verts || d->uploaded_vert_count != vert_count) {
        if (!nui_upload_dynamic(d, D3D11_BIND_VERTEX_BUFFER, &d->vbo, &d->vbo_cap,
                                65536, verts, (size_t)vert_count * sizeof(SDL_Vertex))) {
            return 0;
        }
        d->uploaded_verts = verts;
        d->uploaded_vert_count = vert_count;
    }

    UINT start_idx = 0;
    if (d->index_total > 0 && index_start >= 0 && index_n <= d->index_total - index_start) {
        if (d->uploaded_indices != indices || d->uploaded_index_count != d->index_total) {
            if (!nui_upload_dynamic(d, D3D11_BIND_INDEX_BUFFER, &d->ibo, &d->ibo_cap,
                                    32768, indices, (size_t)d->index_total * sizeof(int))) {
                return 0;
            }
            d->uploaded_indices = indices;
            d->uploaded_index_count = d->index_total;
        }
        start_idx = (UINT)index_start;
    } else {
        if (!nui_upload_dynamic(d, D3D11_BIND_INDEX_BUFFER, &d->ibo, &d->ibo_cap,
                                32768, (const int *)indices + index_start, (size_t)index_n * sizeof(int))) {
            return 0;
        }
        d->uploaded_indices = NULL;
        d->uploaded_index_count = 0;
        start_idx = 0;
    }

    UINT stride = (UINT)sizeof(SDL_Vertex);
    UINT offset = 0;
    ID3D11DeviceContext_IASetVertexBuffers(d->ctx, 0, 1, &d->vbo, &stride, &offset);
    ID3D11DeviceContext_IASetIndexBuffer(d->ctx, d->ibo, DXGI_FORMAT_R32_UINT, 0);
    ID3D11DeviceContext_IASetPrimitiveTopology(d->ctx, D3D11_PRIMITIVE_TOPOLOGY_TRIANGLELIST);
    ID3D11DeviceContext_DrawIndexed(d->ctx, (UINT)index_n, start_idx, 0);
    return 1;
}

void nano_ui_d3d11_draw_plain(
    NanoUiD3D11 *d,
    const uint8_t *verts,
    int vert_count,
    const uint8_t *indices,
    int index_start,
    int index_n,
    NanoUiD3D11Tex *texture)
{
    if (!d) return;
    nui_draw_indexed(d, d->ps_plain, texture, d->cur_blend,
                     verts, vert_count, indices, index_start, index_n, NULL, 0);
}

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
    int uniform_len)
{
    ID3D11PixelShader *ps = nui_resolve_ps(d, hash, hlsl, hlsl_len);
    if (!ps) return 0;
    return nui_draw_indexed(d, ps, texture, d->cur_blend,
                            verts, vert_count, indices, index_start, index_n,
                            uniform_bytes, uniform_len);
}

static void nui_draw_quad(
    NanoUiD3D11 *d,
    ID3D11PixelShader *ps,
    NanoUiD3D11Tex *src_tex,
    int blend_mode,
    float px, float py, float pw, float ph,
    float u0, float v0, float u1, float v1,
    const uint8_t *uniform_bytes,
    int uniform_len)
{
    if (!d || !d->ctx || !ps || !src_tex || !src_tex->srv) return;
    if (d->cur_w <= 0 || d->cur_h <= 0) return;

    nui_bind_pipeline(d);
    nui_update_xform(d, 0.f, 0.f, 1.f);
    nui_apply_clip(d);
    nui_apply_blend(d, blend_mode);

    if (d->bound_ps != ps) {
        ID3D11DeviceContext_PSSetShader(d->ctx, ps, NULL, 0);
        d->bound_ps = ps;
    }
    if (d->bound_srv != src_tex->srv) {
        ID3D11DeviceContext_PSSetShaderResources(d->ctx, 0, 1, &src_tex->srv);
        d->bound_srv = src_tex->srv;
    }
    if (uniform_len > 0 && uniform_bytes) {
        size_t aligned = ((size_t)uniform_len + 15u) & ~(size_t)15u;
        if (!nui_upload_dynamic(d, D3D11_BIND_CONSTANT_BUFFER, &d->cb_user, &d->cb_user_cap,
                                aligned < 256 ? 256 : aligned, uniform_bytes, (size_t)uniform_len)) {
            return;
        }
        ID3D11DeviceContext_PSSetConstantBuffers(d->ctx, 0, 1, &d->cb_user);
    }

    const SDL_FColor white = { 1.f, 1.f, 1.f, 1.f };
    const SDL_Vertex quad[4] = {
        { { px,      py      }, white, { u0, v0 } },
        { { px + pw, py      }, white, { u1, v0 } },
        { { px,      py + ph }, white, { u0, v1 } },
        { { px + pw, py + ph }, white, { u1, v1 } }
    };
    D3D11_MAPPED_SUBRESOURCE m;
    if (SUCCEEDED(ID3D11DeviceContext_Map(d->ctx, (ID3D11Resource *)d->quad_vbo, 0, D3D11_MAP_WRITE_DISCARD, 0, &m))) {
        memcpy(m.pData, quad, sizeof(quad));
        ID3D11DeviceContext_Unmap(d->ctx, (ID3D11Resource *)d->quad_vbo, 0);
        UINT stride = (UINT)sizeof(SDL_Vertex);
        UINT offset = 0;
        ID3D11DeviceContext_IASetVertexBuffers(d->ctx, 0, 1, &d->quad_vbo, &stride, &offset);
        ID3D11DeviceContext_IASetPrimitiveTopology(d->ctx, D3D11_PRIMITIVE_TOPOLOGY_TRIANGLESTRIP);
        ID3D11DeviceContext_Draw(d->ctx, 4, 0);
    }
}

int nano_ui_d3d11_composite_effect(
    NanoUiD3D11 *d,
    NanoUiD3D11Tex *src_tex,
    float px, float py, float pw, float ph,
    float u0, float v0, float u1, float v1,
    uint64_t hash,
    const uint8_t *hlsl,
    int hlsl_len,
    const uint8_t *uniform_bytes,
    int uniform_len)
{
    if (!d || !src_tex) return 0;
    ID3D11PixelShader *ps = nui_resolve_ps(d, hash, hlsl, hlsl_len);
    if (!ps) return 0;
    nui_draw_quad(d, ps, src_tex, d->cur_blend, px, py, pw, ph, u0, v0, u1, v1, uniform_bytes, uniform_len);
    return 1;
}

void nano_ui_d3d11_blit_quad_premul(
    NanoUiD3D11 *d,
    NanoUiD3D11Tex *src_tex,
    float px, float py, float pw, float ph,
    float u0, float v0, float u1, float v1)
{
    if (!d || !src_tex) return;
    nui_draw_quad(d, d->ps_plain, src_tex, NANO_D3D11_BLEND_PREMUL,
                  px, py, pw, ph, u0, v0, u1, v1, NULL, 0);
}

int nano_ui_d3d11_copy_retain_to_swapchain(
    NanoUiD3D11 *d,
    NanoUiD3D11Tex *retain,
    int src_w,
    int src_h,
    int dst_w,
    int dst_h,
    int stretch,
    int premultiply,
    int bucketed)
{
    if (!d || !retain || !retain->srv || src_w <= 0 || src_h <= 0 || dst_w <= 0 || dst_h <= 0) {
        return 0;
    }
    if (!nano_ui_d3d11_resize_live(d, dst_w, dst_h, bucketed)) {
        return 0;
    }
    if (!nano_ui_d3d11_set_target(d, NULL, NANO_D3D11_BLEND_NONE)) {
        return 0;
    }
    d->has_clip = 0;
    d->bound_clip = -1;
    d->bound_blend = -1;
    d->bound_ps = NULL;
    d->bound_srv = NULL;
    d->pipeline_bound = 0;
    d->xform_valid = 0;

    float draw_w = stretch ? (float)dst_w : (float)src_w;
    float draw_h = stretch ? (float)dst_h : (float)src_h;
    if (d->swap_w < d->swap_cap_w || d->swap_h < d->swap_cap_h ||
        (!stretch && (src_w < dst_w || src_h < dst_h))) {
        static const float clr[4] = { 0.f, 0.f, 0.f, 0.f };
        ID3D11DeviceContext_ClearRenderTargetView(d->ctx, d->swap_rtv, clr);
    }
    float u1 = (float)src_w / (float)retain->w;
    float v1 = (float)src_h / (float)retain->h;
    nui_draw_quad(d, premultiply ? d->ps_premul : d->ps_opaque, retain, NANO_D3D11_BLEND_NONE,
                  0.f, 0.f, draw_w, draw_h, 0.f, 0.f, u1, v1, NULL, 0);
    nui_unbind_ps_srv(d);
    return 1;
}

int nano_ui_d3d11_present(NanoUiD3D11 *d, int sync_interval, int immediate)
{
    if (!d || !d->swap_chain) return 0;
    UINT interval = (immediate || !d->vsync) ? 0 : (UINT)(sync_interval > 0 ? sync_interval : 0);
    HRESULT hr = IDXGISwapChain1_Present(d->swap_chain, interval, 0);
    if (hr == DXGI_ERROR_DEVICE_REMOVED || hr == DXGI_ERROR_DEVICE_RESET) {
        nui_handle_device_lost(d);
        return 0;
    }
    return SUCCEEDED(hr) ? 1 : 0;
}

int nano_ui_d3d11_read_pixels(
    NanoUiD3D11 *d,
    NanoUiD3D11Tex *tex_or_null,
    int x,
    int y,
    int w,
    int h,
    uint8_t *out_rgba)
{
    if (!d || !d->dev || !d->ctx || !out_rgba || w <= 0 || h <= 0) return 0;
    ID3D11Texture2D *src = tex_or_null ? tex_or_null->tex : d->swap_tex;
    int src_w = tex_or_null ? tex_or_null->w : d->swap_w;
    int src_h = tex_or_null ? tex_or_null->h : d->swap_h;
    DXGI_FORMAT fmt = tex_or_null ? DXGI_FORMAT_R8G8B8A8_UNORM : DXGI_FORMAT_B8G8R8A8_UNORM;
    int is_bgra = (tex_or_null == NULL);
    if (!src || x < 0 || y < 0 || x + w > src_w || y + h > src_h) return 0;

    if (!d->staging || d->staging_w < w || d->staging_h < h || d->staging_fmt != fmt) {
        SAFE_REL(d->staging);
        D3D11_TEXTURE2D_DESC td;
        memset(&td, 0, sizeof(td));
        td.Width = (UINT)w;
        td.Height = (UINT)h;
        td.MipLevels = 1;
        td.ArraySize = 1;
        td.Format = fmt;
        td.SampleDesc.Count = 1;
        td.Usage = D3D11_USAGE_STAGING;
        td.CPUAccessFlags = D3D11_CPU_ACCESS_READ;
        if (FAILED(ID3D11Device_CreateTexture2D(d->dev, &td, NULL, &d->staging))) {
            return 0;
        }
        d->staging_w = w;
        d->staging_h = h;
        d->staging_fmt = fmt;
    }

    D3D11_BOX box = { (UINT)x, (UINT)y, 0, (UINT)(x + w), (UINT)(y + h), 1 };
    ID3D11DeviceContext_CopySubresourceRegion(
        d->ctx, (ID3D11Resource *)d->staging, 0, 0, 0, 0,
        (ID3D11Resource *)src, 0, &box);

    D3D11_MAPPED_SUBRESOURCE m;
    if (FAILED(ID3D11DeviceContext_Map(d->ctx, (ID3D11Resource *)d->staging, 0, D3D11_MAP_READ, 0, &m))) {
        return 0;
    }
    const size_t row_bytes = (size_t)w * 4;
    for (int row = 0; row < h; row++) {
        const uint8_t *srow = (const uint8_t *)m.pData + (size_t)row * (size_t)m.RowPitch;
        uint8_t *drow = out_rgba + (size_t)row * row_bytes;
        if (!is_bgra) {
            memcpy(drow, srow, row_bytes);
        } else {
            for (int col = 0; col < w; col++) {
                drow[col * 4 + 0] = srow[col * 4 + 2];
                drow[col * 4 + 1] = srow[col * 4 + 1];
                drow[col * 4 + 2] = srow[col * 4 + 0];
                drow[col * 4 + 3] = srow[col * 4 + 3];
            }
        }
    }
    ID3D11DeviceContext_Unmap(d->ctx, (ID3D11Resource *)d->staging, 0);
    return 1;
}

void nano_ui_d3d11_set_vsync(NanoUiD3D11 *d, int vsync)
{
    if (d) d->vsync = vsync != 0;
}

int nano_ui_d3d11_get_vsync(NanoUiD3D11 *d)
{
    return (d && d->vsync) ? 1 : 0;
}

#else

/* Non-Windows stubs so nano-ui-sdl compiles uniformly across platforms. */
NanoUiD3D11 *nano_ui_d3d11_create_window_and_renderer(
    const char *title_utf8, int w, int h, SDL_WindowFlags flags, int transparent, SDL_Window **out_win)
{ (void)title_utf8; (void)w; (void)h; (void)flags; (void)transparent; if (out_win) *out_win = NULL; return NULL; }
void nano_ui_d3d11_destroy(NanoUiD3D11 *d) { (void)d; }
void nano_ui_d3d11_destroy_window(SDL_Window *win) { if (win) SDL_DestroyWindow(win); }
int nano_ui_d3d11_has_shaders(NanoUiD3D11 *d) { (void)d; return 0; }
void nano_ui_d3d11_output_size(NanoUiD3D11 *d, int *out_w, int *out_h) { (void)d; if (out_w) *out_w = 0; if (out_h) *out_h = 0; }
void nano_ui_d3d11_swapchain_size(NanoUiD3D11 *d, int *out_w, int *out_h) { (void)d; if (out_w) *out_w = 0; if (out_h) *out_h = 0; }
void nano_ui_d3d11_swapchain_capacity(NanoUiD3D11 *d, int *out_w, int *out_h) { (void)d; if (out_w) *out_w = 0; if (out_h) *out_h = 0; }
int nano_ui_d3d11_is_oversized(NanoUiD3D11 *d) { (void)d; return 0; }
int nano_ui_d3d11_resize(NanoUiD3D11 *d, int w, int h) { (void)d; (void)w; (void)h; return 0; }
int nano_ui_d3d11_resize_live(NanoUiD3D11 *d, int w, int h, int b) { (void)d; (void)w; (void)h; (void)b; return 0; }
NanoUiD3D11Tex *nano_ui_d3d11_create_texture(NanoUiD3D11 *d, int w, int h, int rt) { (void)d; (void)w; (void)h; (void)rt; return NULL; }
void nano_ui_d3d11_destroy_texture(NanoUiD3D11Tex *tex) { (void)tex; }
int nano_ui_d3d11_update_texture(NanoUiD3D11 *d, NanoUiD3D11Tex *tex, int x, int y, int w, int h, const uint8_t *px, int p)
{ (void)d; (void)tex; (void)x; (void)y; (void)w; (void)h; (void)px; (void)p; return 0; }
int nano_ui_d3d11_set_target(NanoUiD3D11 *d, NanoUiD3D11Tex *t, int b) { (void)d; (void)t; (void)b; return 0; }
NanoUiD3D11Tex *nano_ui_d3d11_get_target(NanoUiD3D11 *d) { (void)d; return NULL; }
void nano_ui_d3d11_set_blend(NanoUiD3D11 *d, int b) { (void)d; (void)b; }
int nano_ui_d3d11_get_blend(NanoUiD3D11 *d) { (void)d; return NANO_D3D11_BLEND_ALPHA; }
void nano_ui_d3d11_clear(NanoUiD3D11 *d, uint8_t r, uint8_t g, uint8_t b, uint8_t a) { (void)d; (void)r; (void)g; (void)b; (void)a; }
void nano_ui_d3d11_begin_pass(NanoUiD3D11 *d, float s, int n) { (void)d; (void)s; (void)n; }
void nano_ui_d3d11_end_pass(NanoUiD3D11 *d) { (void)d; }
void nano_ui_d3d11_set_clip(NanoUiD3D11 *d, int hc, int x, int y, int w, int h) { (void)d; (void)hc; (void)x; (void)y; (void)w; (void)h; }
void nano_ui_d3d11_set_origin(NanoUiD3D11 *d, float ox, float oy) { (void)d; (void)ox; (void)oy; }
void nano_ui_d3d11_draw_plain(NanoUiD3D11 *d, const uint8_t *v, int vc, const uint8_t *i, int is, int in, NanoUiD3D11Tex *t)
{ (void)d; (void)v; (void)vc; (void)i; (void)is; (void)in; (void)t; }
int nano_ui_d3d11_draw_shader(NanoUiD3D11 *d, const uint8_t *v, int vc, const uint8_t *i, int is, int in, NanoUiD3D11Tex *t, uint64_t h, const uint8_t *s, int sl, const uint8_t *u, int ul)
{ (void)d; (void)v; (void)vc; (void)i; (void)is; (void)in; (void)t; (void)h; (void)s; (void)sl; (void)u; (void)ul; return 0; }
int nano_ui_d3d11_composite_effect(NanoUiD3D11 *d, NanoUiD3D11Tex *t, float px, float py, float pw, float ph, float u0, float v0, float u1, float v1, uint64_t h, const uint8_t *s, int sl, const uint8_t *u, int ul)
{ (void)d; (void)t; (void)px; (void)py; (void)pw; (void)ph; (void)u0; (void)v0; (void)u1; (void)v1; (void)h; (void)s; (void)sl; (void)u; (void)ul; return 0; }
void nano_ui_d3d11_blit_quad_premul(NanoUiD3D11 *d, NanoUiD3D11Tex *t, float px, float py, float pw, float ph, float u0, float v0, float u1, float v1)
{ (void)d; (void)t; (void)px; (void)py; (void)pw; (void)ph; (void)u0; (void)v0; (void)u1; (void)v1; }
int nano_ui_d3d11_copy_retain_to_swapchain(NanoUiD3D11 *d, NanoUiD3D11Tex *r, int sw, int sh, int dw, int dh, int st, int pm, int bk)
{ (void)d; (void)r; (void)sw; (void)sh; (void)dw; (void)dh; (void)st; (void)pm; (void)bk; return 0; }
int nano_ui_d3d11_present(NanoUiD3D11 *d, int si, int imm) { (void)d; (void)si; (void)imm; return 0; }
int nano_ui_d3d11_read_pixels(NanoUiD3D11 *d, NanoUiD3D11Tex *t, int x, int y, int w, int h, uint8_t *o)
{ (void)d; (void)t; (void)x; (void)y; (void)w; (void)h; (void)o; return 0; }
void nano_ui_d3d11_set_vsync(NanoUiD3D11 *d, int v) { (void)d; (void)v; }
int nano_ui_d3d11_get_vsync(NanoUiD3D11 *d) { (void)d; return 0; }

#endif
