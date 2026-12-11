/* Native window-frame helpers for windows that draw their own chrome.
 *
 * Windows (_WIN32):
 *   Every Windows window installs a Win32 subclass so WM_WINDOWPOSCHANGING
 *   sets SWP_NOCOPYBITS on size changes (stopping Windows from BitBlt-shifting
 *   stale client pixels to the new top-left corner during border drags),
 *   WM_ERASEBKGND suppresses GDI background flashes, and WM_ENTERSIZEMOVE /
 *   WM_EXITSIZEMOVE track active modal resize drags so retained textures do
 *   not shrink mid-drag.
 *
 *   When DecorationsFrame is enabled on a borderless resizable window, the
 *   same procedure answers WM_NCCALCSIZE with the sizing frame left outside
 *   the client area, restoring the invisible outer resize border and DWM drop
 *   shadow without shrinking the client area (the outer window rectangle is
 *   expanded instead).
 *
 *   The window procedure is here rather than in Haskell because Windows calls
 *   it from inside SetWindowPos, DefWindowProc and the modal loop a border
 *   drag runs in, and a Haskell callback reached that way re-enters the
 *   runtime from a foreign call that is already running.
 *
 * macOS (__APPLE__):
 *   SDL_WINDOW_BORDERLESS strips NSWindowStyleMaskTitled and
 *   NSWindowStyleMaskClosable, which makes AppKit report AXSubrole=AXUnknown
 *   and omit AXFullScreenButton, so tiling window managers such as AeroSpace
 *   classify the window as an unmanaged popup or floating dialog. For
 *   DecorationsFrame, macOS instead keeps a titled NSWindow, adds
 *   NSWindowStyleMaskFullSizeContentView, makes the title bar transparent,
 *   visually hides the title, traffic-light buttons, title-bar container, and
 *   border highlight layer while leaving the buttons enabled in Accessibility,
 *   and suppresses AppKit's rounded window corner mask for DecorationsFrame
 *   windows so the window keeps square corners like on Windows.
 *   nano_ui_apply_macos_defaults also registers volatile NSUserDefaults for
 *   held-key repeat and trackpad scroll momentum after SDL_Init.
 *
 * Scroll source metadata (Windows and macOS):
 *   SDL_MouseWheelEvent does not carry whether a scroll came from a mouse
 *   wheel or a trackpad, nor macOS NSEvent gesture phases. An SDL event watch
 *   installed for the session captures native scroll metadata synchronously
 *   inside SDL_PushEvent (Win32 GetCurrentInputMessageSource and raw
 *   WM_MOUSEWHEEL delta on Windows; AppKit hasPreciseScrollingDeltas, phase,
 *   and momentumPhase on macOS) into a bounded lock-protected ring buffer
 *   keyed by (timestamp, windowID), consumed when decoding the SDL event.
 */

#include <SDL3/SDL.h>
#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

#define NANO_SCROLL_SRC_UNKNOWN  0
#define NANO_SCROLL_SRC_MOUSE    1
#define NANO_SCROLL_SRC_TRACKPAD 2

#define NANO_SCROLL_PHASE_NONE     0
#define NANO_SCROLL_PHASE_BEGAN    1
#define NANO_SCROLL_PHASE_CHANGED  2
#define NANO_SCROLL_PHASE_ENDED    3
#define NANO_SCROLL_PHASE_MOMENTUM 4

#if defined(_WIN32) || defined(__APPLE__)

#define NANO_SCROLL_RING_CAP 64
#define NANO_SCROLL_MAX_AGE_NS 5000000000ULL

typedef struct {
    Uint64 timestamp;
    Uint32 window_id;
    Uint32 x_bits;
    Uint32 y_bits;
    Uint8 source;
    Uint8 phase;
    Uint8 used;
} nano_ui_scroll_meta;

static SDL_SpinLock s_scroll_lock = 0;
static nano_ui_scroll_meta s_scroll_ring[NANO_SCROLL_RING_CAP];
static int s_scroll_write = 0;
static int s_scroll_count = 0;
static int s_scroll_watch_refs = 0;

static Uint32 nano_ui_float_bits(float v)
{
    Uint32 bits = 0;
    memcpy(&bits, &v, sizeof(bits));
    return bits;
}

static void nano_ui_push_scroll_meta(
    Uint64 ts,
    Uint32 win_id,
    float x,
    float y,
    Uint8 source,
    Uint8 phase)
{
    Uint32 xb = nano_ui_float_bits(x);
    Uint32 yb = nano_ui_float_bits(y);
    SDL_LockSpinlock(&s_scroll_lock);
    if (!s_scroll_ring[s_scroll_write].used) {
        s_scroll_count++;
    }
    s_scroll_ring[s_scroll_write].timestamp = ts;
    s_scroll_ring[s_scroll_write].window_id = win_id;
    s_scroll_ring[s_scroll_write].x_bits = xb;
    s_scroll_ring[s_scroll_write].y_bits = yb;
    s_scroll_ring[s_scroll_write].source = source;
    s_scroll_ring[s_scroll_write].phase = phase;
    s_scroll_ring[s_scroll_write].used = 1;
    s_scroll_write = (s_scroll_write + 1) % NANO_SCROLL_RING_CAP;
    SDL_UnlockSpinlock(&s_scroll_lock);
}

static void nano_ui_clear_scroll_meta(void)
{
    SDL_LockSpinlock(&s_scroll_lock);
    for (int i = 0; i < NANO_SCROLL_RING_CAP; i++) {
        s_scroll_ring[i].used = 0;
    }
    s_scroll_write = 0;
    s_scroll_count = 0;
    SDL_UnlockSpinlock(&s_scroll_lock);
}

/* Pop the oldest matching native metadata entry for an SDL_EVENT_MOUSE_WHEEL
 * event, keying on (timestamp, windowID, raw x bits, raw y bits) so same-tick
 * diagonal wheel pairs cannot steal each other's entry. Also expires stale
 * entries from dropped or flushed events. */
int nano_ui_take_scroll_meta(
    Uint64 ts,
    Uint32 win_id,
    float x,
    float y,
    int *out_source,
    int *out_phase)
{
    int found = 0;
    Uint32 xb = nano_ui_float_bits(x);
    Uint32 yb = nano_ui_float_bits(y);
    SDL_LockSpinlock(&s_scroll_lock);
    if (s_scroll_count > 0) {
        for (int i = 0; i < NANO_SCROLL_RING_CAP; i++) {
            int idx = (s_scroll_write + i) % NANO_SCROLL_RING_CAP;
            if (!s_scroll_ring[idx].used) {
                continue;
            }
            if (!found
                && s_scroll_ring[idx].timestamp == ts
                && s_scroll_ring[idx].window_id == win_id
                && s_scroll_ring[idx].x_bits == xb
                && s_scroll_ring[idx].y_bits == yb) {
                if (out_source) {
                    *out_source = (int)s_scroll_ring[idx].source;
                }
                if (out_phase) {
                    *out_phase = (int)s_scroll_ring[idx].phase;
                }
                s_scroll_ring[idx].used = 0;
                s_scroll_count--;
                found = 1;
                break;
            }
            if (ts > s_scroll_ring[idx].timestamp
                && (ts - s_scroll_ring[idx].timestamp) > NANO_SCROLL_MAX_AGE_NS) {
                s_scroll_ring[idx].used = 0;
                s_scroll_count--;
            }
        }
    }
    SDL_UnlockSpinlock(&s_scroll_lock);
    return found;
}

#endif

#ifdef _WIN32

#include <windows.h>

#ifndef WM_MOUSEHWHEEL
#define WM_MOUSEHWHEEL 0x020E
#endif
#ifndef WM_DPICHANGED
#define WM_DPICHANGED 0x02E0
#endif
#ifndef WHEEL_DELTA
#define WHEEL_DELTA 120
#endif
#ifndef WS_EX_NOREDIRECTIONBITMAP
#define WS_EX_NOREDIRECTIONBITMAP 0x00200000L
#endif

/* Private posted message fired by the on-demand DwmFlush pacer thread once per
 * DWM vblank while Win32's modal size/move loop is active. */
#define WM_NANO_VBLANK (WM_APP + 0x4E)

/* Properties stored on each subclassed HWND so multiple windows work
 * independently: the previous WndProc, whether DecorationsFrame WM_NCCALCSIZE
 * is active, whether Win32's modal size/move loop is currently running,
 * whether RegisterTouchpadCapableWindow succeeded on this HWND, and an
 * optional vblank-paced live-resize controller for Direct3D 11 +
 * DirectComposition. */
static const WCHAR *NANO_UI_OLD_PROC = L"NanoUIOldWndProc";
static const WCHAR *NANO_UI_NATIVE_FRAME = L"NanoUINativeFrame";
static const WCHAR *NANO_UI_IN_SIZEMOVE = L"NanoUIInSizeMove";
static const WCHAR *NANO_UI_TOUCHPAD_CAPABLE = L"NanoUITouchpadCapable";
static const WCHAR *NANO_UI_LIVE_RESIZE = L"NanoUILiveResize";

typedef void (*nano_ui_live_resize_cb)(int in_drag);
typedef HRESULT (WINAPI *nano_dwm_flush_fn)(void);

typedef struct {
    HWND hwnd;
    nano_ui_live_resize_cb cb;
    HANDLE wake_event;
    HANDLE thread;
    volatile LONG active;
    volatile LONG shutdown;
    volatile LONG size_dirty;
    volatile LONG vblank_posted;
    LONGLONG qpc_freq;
    volatile LONG64 vblank_ticks;
    LONGLONG last_draw_qpc;
    int last_drawn_w;
    int last_drawn_h;
    int in_callback;
} NuiLiveResizeState;

static nano_dwm_flush_fn s_dwm_flush = NULL;
static int s_dwm_flush_loaded = 0;

static nano_dwm_flush_fn nui_get_dwm_flush(void)
{
    if (!s_dwm_flush_loaded) {
        HMODULE dwm = GetModuleHandleW(L"dwmapi.dll");
        if (!dwm) {
            dwm = LoadLibraryW(L"dwmapi.dll");
        }
        if (dwm) {
            s_dwm_flush = (nano_dwm_flush_fn)(void *)GetProcAddress(dwm, "DwmFlush");
        }
        s_dwm_flush_loaded = 1;
    }
    return s_dwm_flush;
}

/* On-demand DWM vblank pacer thread. Sleeps indefinitely on wake_event when no
 * modal size/move loop is active (0% idle CPU); while dragging, wakes on each
 * DwmFlush vblank and posts a coalesced WM_NANO_VBLANK whenever the window
 * size changed since the last presented frame. */
static DWORD WINAPI nui_vblank_pacer_thread(LPVOID param)
{
    NuiLiveResizeState *st = (NuiLiveResizeState *)param;
    nano_dwm_flush_fn dwm_flush = nui_get_dwm_flush();
    for (;;) {
        if (InterlockedCompareExchange(&st->shutdown, 0, 0) != 0) {
            break;
        }
        if (InterlockedCompareExchange(&st->active, 0, 0) == 0) {
            WaitForSingleObject(st->wake_event, INFINITE);
            continue;
        }
        LARGE_INTEGER t0, t1;
        QueryPerformanceCounter(&t0);
        HRESULT hr = dwm_flush ? dwm_flush() : E_FAIL;
        QueryPerformanceCounter(&t1);
        LONGLONG dt = t1.QuadPart - t0.QuadPart;
        LONGLONG one_ms = st->qpc_freq > 0 ? st->qpc_freq / 1000 : 1;
        LONGLONG max_period = st->qpc_freq > 0 ? (st->qpc_freq * 35) / 1000 : 35;
        if (FAILED(hr) || dt < one_ms) {
            Sleep(8);
        } else if (dt <= max_period) {
            InterlockedExchange64(&st->vblank_ticks, dt);
        }
        if (InterlockedCompareExchange(&st->shutdown, 0, 0) != 0
            || InterlockedCompareExchange(&st->active, 0, 0) == 0) {
            continue;
        }
        if (InterlockedCompareExchange(&st->size_dirty, 0, 0) != 0
            && InterlockedExchange(&st->vblank_posted, 1) == 0) {
            if (!PostMessageW(st->hwnd, WM_NANO_VBLANK, 0, 0)) {
                InterlockedExchange(&st->vblank_posted, 0);
            }
        }
    }
    return 0;
}

static void nui_invoke_live_resize(NuiLiveResizeState *st, int in_drag)
{
    if (!st || !st->cb || st->in_callback) {
        return;
    }
    RECT cr;
    if (!GetClientRect(st->hwnd, &cr)) {
        return;
    }
    int nw = cr.right - cr.left;
    int nh = cr.bottom - cr.top;
    if (nw <= 0 || nh <= 0) {
        return;
    }
    st->in_callback = 1;
    st->cb(in_drag);
    st->in_callback = 0;
    st->last_drawn_w = nw;
    st->last_drawn_h = nh;
    LARGE_INTEGER now;
    QueryPerformanceCounter(&now);
    st->last_draw_qpc = now.QuadPart;
}

static void nui_destroy_live_resize(HWND hwnd)
{
    NuiLiveResizeState *st = (NuiLiveResizeState *)GetPropW(hwnd, NANO_UI_LIVE_RESIZE);
    if (!st) {
        return;
    }
    RemovePropW(hwnd, NANO_UI_LIVE_RESIZE);
    InterlockedExchange(&st->active, 0);
    InterlockedExchange(&st->shutdown, 1);
    if (st->wake_event) {
        SetEvent(st->wake_event);
    }
    int joined = 1;
    if (st->thread) {
        joined = (WaitForSingleObject(st->thread, 2000) == WAIT_OBJECT_0);
        CloseHandle(st->thread);
        st->thread = NULL;
    }
    if (joined) {
        if (st->wake_event) {
            CloseHandle(st->wake_event);
            st->wake_event = NULL;
        }
        free(st);
    }
}

typedef struct {
    DWORD deviceType;
    DWORD originId;
} NANO_INPUT_MESSAGE_SOURCE;

static const DWORD NANO_IMDT_MOUSE    = 0x00000002UL;
static const DWORD NANO_IMDT_TOUCHPAD = 0x00000010UL;
static const DWORD NANO_IMO_HARDWARE  = 0x00000001UL;

typedef BOOL (WINAPI *nano_get_input_source_fn)(NANO_INPUT_MESSAGE_SOURCE *);
typedef BOOL (WINAPI *nano_register_touchpad_win_fn)(HWND, BOOL);

static nano_get_input_source_fn s_get_input_source = NULL;
static nano_register_touchpad_win_fn s_register_touchpad_win = NULL;
static int s_scroll_apis_loaded = 0;

/* Scoped Win32 scroll classification active while CallWindowProcW dispatches
 * WM_MOUSEWHEEL / WM_MOUSEHWHEEL into SDL's window procedure on the UI thread. */
static Uint8 s_win32_wheel_source = NANO_SCROLL_SRC_UNKNOWN;
static DWORD s_win32_wheel_thread = 0;

static void nano_ui_load_scroll_apis(void)
{
    if (!s_scroll_apis_loaded) {
        HMODULE user32 = GetModuleHandleW(L"user32.dll");
        if (user32) {
            s_get_input_source = (nano_get_input_source_fn)(void *)GetProcAddress(
                user32, "GetCurrentInputMessageSource");
            s_register_touchpad_win = (nano_register_touchpad_win_fn)(void *)GetProcAddress(
                user32, "RegisterTouchpadCapableWindow");
        }
        s_scroll_apis_loaded = 1;
    }
}

static bool SDLCALL nano_ui_scroll_watch(void *userdata, SDL_Event *event)
{
    (void)userdata;
    if (!event || event->type != SDL_EVENT_MOUSE_WHEEL) {
        return true;
    }
    if (s_win32_wheel_source != NANO_SCROLL_SRC_UNKNOWN
        && GetCurrentThreadId() == s_win32_wheel_thread) {
        nano_ui_push_scroll_meta(
            event->wheel.timestamp,
            event->wheel.windowID,
            event->wheel.x,
            event->wheel.y,
            s_win32_wheel_source,
            NANO_SCROLL_PHASE_NONE);
    }
    return true;
}

void nano_ui_install_scroll_hook(void)
{
    if (s_scroll_watch_refs == 0) {
        if (!SDL_AddEventWatch(nano_ui_scroll_watch, NULL)) {
            return;
        }
    }
    s_scroll_watch_refs++;
}

void nano_ui_remove_scroll_hook(void)
{
    if (s_scroll_watch_refs <= 0) {
        return;
    }
    s_scroll_watch_refs--;
    if (s_scroll_watch_refs == 0) {
        SDL_RemoveEventWatch(nano_ui_scroll_watch, NULL);
        nano_ui_clear_scroll_meta();
    }
}

/* How far the frame reaches beyond the window you can see, across and down.
 * The per-monitor calls are Windows 10 and later, so they are looked up
 * rather than linked against; the desktop-wide ones stand in for them. */
static void nano_ui_frame_metrics(HWND hwnd, int *across, int *down)
{
    typedef UINT(WINAPI * dpi_for_window_fn)(HWND);
    typedef int(WINAPI * metrics_for_dpi_fn)(int, UINT);
    static dpi_for_window_fn dpi_for_window = NULL;
    static metrics_for_dpi_fn metrics_for_dpi = NULL;
    static int looked_up = 0;

    if (!looked_up) {
        HMODULE user32 = GetModuleHandleW(L"user32.dll");
        if (user32) {
            dpi_for_window = (dpi_for_window_fn)(void *)GetProcAddress(user32, "GetDpiForWindow");
            metrics_for_dpi = (metrics_for_dpi_fn)(void *)GetProcAddress(user32, "GetSystemMetricsForDpi");
        }
        looked_up = 1;
    }

    if (dpi_for_window && metrics_for_dpi) {
        UINT dpi = dpi_for_window(hwnd);
        if (dpi == 0) {
            dpi = 96;
        }
        *across = metrics_for_dpi(SM_CXFRAME, dpi) + metrics_for_dpi(SM_CXPADDEDBORDER, dpi);
        *down = metrics_for_dpi(SM_CYFRAME, dpi) + metrics_for_dpi(SM_CXPADDEDBORDER, dpi);
    } else {
        *across = GetSystemMetrics(SM_CXFRAME) + GetSystemMetrics(SM_CXPADDEDBORDER);
        *down = GetSystemMetrics(SM_CYFRAME) + GetSystemMetrics(SM_CXPADDEDBORDER);
    }
}

/* Whether the window has a sizing frame at all. SDL gives a borderless
 * window WS_THICKFRAME only while it is resizable and not fullscreen, so
 * fullscreen windows skip the custom WM_NCCALCSIZE adjustment and cover the
 * entire screen. */
static int nano_ui_has_sizing_frame(HWND hwnd)
{
    return (GetWindowLongPtrW(hwnd, GWL_STYLE) & WS_THICKFRAME) != 0;
}

static LRESULT CALLBACK nano_ui_frame_proc(HWND hwnd, UINT msg, WPARAM wparam, LPARAM lparam)
{
    WNDPROC old = (WNDPROC)GetPropW(hwnd, NANO_UI_OLD_PROC);

    /* Suppress GDI background erasure during resizes and exposes: nano-ui
     * paints the entire client area itself. */
    if (msg == WM_ERASEBKGND) {
        return 1;
    }

    if (msg == WM_ENTERSIZEMOVE) {
        SetPropW(hwnd, NANO_UI_IN_SIZEMOVE, (HANDLE)(INT_PTR)1);
        NuiLiveResizeState *st = (NuiLiveResizeState *)GetPropW(hwnd, NANO_UI_LIVE_RESIZE);
        if (st && st->cb) {
            RECT cr;
            if (GetClientRect(hwnd, &cr)) {
                st->last_drawn_w = cr.right - cr.left;
                st->last_drawn_h = cr.bottom - cr.top;
            }
            st->last_draw_qpc = 0;
            InterlockedExchange(&st->size_dirty, 0);
            InterlockedExchange(&st->vblank_posted, 0);
            InterlockedExchange(&st->active, 1);
            if (!st->thread && st->wake_event) {
                st->thread = CreateThread(NULL, 0, nui_vblank_pacer_thread, st, 0, NULL);
            }
            if (st->wake_event) {
                SetEvent(st->wake_event);
            }
        }
    } else if (msg == WM_EXITSIZEMOVE) {
        NuiLiveResizeState *st = (NuiLiveResizeState *)GetPropW(hwnd, NANO_UI_LIVE_RESIZE);
        if (st) {
            InterlockedExchange(&st->active, 0);
            InterlockedExchange(&st->size_dirty, 0);
            InterlockedExchange(&st->vblank_posted, 0);
        }
        RemovePropW(hwnd, NANO_UI_IN_SIZEMOVE);
        LRESULT res = old ? CallWindowProcW(old, hwnd, msg, wparam, lparam)
                          : DefWindowProcW(hwnd, msg, wparam, lparam);
        st = (NuiLiveResizeState *)GetPropW(hwnd, NANO_UI_LIVE_RESIZE);
        if (st && st->cb) {
            nui_invoke_live_resize(st, 0);
        }
        return res;
    }

    if (msg == WM_NANO_VBLANK) {
        NuiLiveResizeState *st = (NuiLiveResizeState *)GetPropW(hwnd, NANO_UI_LIVE_RESIZE);
        if (st && st->cb) {
            InterlockedExchange(&st->vblank_posted, 0);
            if (InterlockedCompareExchange(&st->active, 0, 0) != 0
                && InterlockedExchange(&st->size_dirty, 0) != 0) {
                nui_invoke_live_resize(st, 1);
                ValidateRect(hwnd, NULL);
            }
        }
        return 0;
    }

    if (msg == WM_PAINT) {
        NuiLiveResizeState *st = (NuiLiveResizeState *)GetPropW(hwnd, NANO_UI_LIVE_RESIZE);
        if (st && st->cb && InterlockedCompareExchange(&st->active, 0, 0) != 0) {
            if (InterlockedCompareExchange(&st->size_dirty, 0, 0) != 0) {
                LARGE_INTEGER now;
                QueryPerformanceCounter(&now);
                LONGLONG half_vblank = InterlockedCompareExchange64(&st->vblank_ticks, 0, 0) / 2;
                if (st->last_draw_qpc == 0 || (now.QuadPart - st->last_draw_qpc) >= half_vblank) {
                    InterlockedExchange(&st->size_dirty, 0);
                    nui_invoke_live_resize(st, 1);
                }
            }
            ValidateRect(hwnd, NULL);
            return 0;
        }
    }

    if (msg == WM_WINDOWPOSCHANGED || msg == WM_DPICHANGED) {
        LRESULT res = old ? CallWindowProcW(old, hwnd, msg, wparam, lparam)
                          : DefWindowProcW(hwnd, msg, wparam, lparam);
        NuiLiveResizeState *st = (NuiLiveResizeState *)GetPropW(hwnd, NANO_UI_LIVE_RESIZE);
        if (st && st->cb && InterlockedCompareExchange(&st->active, 0, 0) != 0) {
            RECT cr;
            if (GetClientRect(hwnd, &cr)) {
                int nw = cr.right - cr.left;
                int nh = cr.bottom - cr.top;
                if (msg == WM_DPICHANGED || (nw > 0 && nh > 0 && (nw != st->last_drawn_w || nh != st->last_drawn_h))) {
                    InterlockedExchange(&st->size_dirty, 1);
                }
            }
        }
        return res;
    }

    /* Stop Windows from BitBlt-copying stale client bits on GDI-redirected
     * windows when a resize also moves the window origin (dragging the left or
     * top edge). DirectComposition windows use WS_EX_NOREDIRECTIONBITMAP and
     * have no redirection bitmap to BitBlt. */
    if (msg == WM_WINDOWPOSCHANGING && lparam) {
        LRESULT res = old ? CallWindowProcW(old, hwnd, msg, wparam, lparam)
                          : DefWindowProcW(hwnd, msg, wparam, lparam);
        if ((GetWindowLongPtrW(hwnd, GWL_EXSTYLE) & WS_EX_NOREDIRECTIONBITMAP) == 0) {
            WINDOWPOS *wp = (WINDOWPOS *)lparam;
            if (!(wp->flags & SWP_NOSIZE) && !(wp->flags & SWP_NOMOVE)) {
                RECT cur;
                if (!GetWindowRect(hwnd, &cur) || wp->x != cur.left || wp->y != cur.top) {
                    wp->flags |= SWP_NOCOPYBITS;
                }
            }
        }
        return res;
    }

    /* Inset the client area by the sizing frame on the left, right, and bottom
     * only when DecorationsFrame is active. The default handler also insets
     * the top by the caption height, and Windows paints that top strip even
     * when the window has no title bar; SDL's borderless handler instead makes
     * the client area cover the entire window rectangle, leaving no outer
     * resize border. Leaving the top edge at the top of the window rectangle
     * gives the top strip to the client area while keeping native resize
     * borders on the other three sides.
     *
     * A maximized window positions its sizing frame outside the monitor bounds,
     * so in that case the top must also be inset by the frame height to keep
     * the client area on screen. */
    if (msg == WM_NCCALCSIZE && wparam == TRUE && lparam) {
        if (GetPropW(hwnd, NANO_UI_NATIVE_FRAME) && nano_ui_has_sizing_frame(hwnd)) {
            NCCALCSIZE_PARAMS *params = (NCCALCSIZE_PARAMS *)lparam;
            int across = 0;
            int down = 0;
            nano_ui_frame_metrics(hwnd, &across, &down);
            params->rgrc[0].left += across;
            params->rgrc[0].right -= across;
            params->rgrc[0].bottom -= down;
            if (IsZoomed(hwnd)) {
                params->rgrc[0].top += down;
            }
            return 0;
        }
        return old ? CallWindowProcW(old, hwnd, msg, wparam, lparam)
                   : DefWindowProcW(hwnd, msg, wparam, lparam);
    }

    /* Classify WM_MOUSEWHEEL / WM_MOUSEHWHEEL before forwarding to SDL's
     * window procedure so the synchronous SDL_EVENT_MOUSE_WHEEL event watch
     * receives Win32's device-source metadata. */
    if (msg == WM_MOUSEWHEEL || msg == WM_MOUSEHWHEEL) {
        Uint8 src = NANO_SCROLL_SRC_UNKNOWN;
        short raw_delta = (short)HIWORD(wparam);
        if (s_get_input_source) {
            NANO_INPUT_MESSAGE_SOURCE ims;
            ims.deviceType = 0;
            ims.originId = 0;
            if (s_get_input_source(&ims)) {
                if (ims.deviceType == NANO_IMDT_TOUCHPAD) {
                    src = NANO_SCROLL_SRC_TRACKPAD;
                } else if (ims.deviceType == NANO_IMDT_MOUSE
                    && GetPropW(hwnd, NANO_UI_TOUCHPAD_CAPABLE) != NULL
                    && ims.originId == NANO_IMO_HARDWARE
                    && raw_delta != 0
                    && (raw_delta % WHEEL_DELTA) == 0) {
                    src = NANO_SCROLL_SRC_MOUSE;
                }
            }
        }
        if (src == NANO_SCROLL_SRC_UNKNOWN && raw_delta != 0 && (raw_delta % WHEEL_DELTA) != 0) {
            src = NANO_SCROLL_SRC_TRACKPAD;
        }
        Uint8 prev_src = s_win32_wheel_source;
        DWORD prev_tid = s_win32_wheel_thread;
        s_win32_wheel_source = src;
        s_win32_wheel_thread = GetCurrentThreadId();
        LRESULT res = old ? CallWindowProcW(old, hwnd, msg, wparam, lparam)
                          : DefWindowProcW(hwnd, msg, wparam, lparam);
        s_win32_wheel_source = prev_src;
        s_win32_wheel_thread = prev_tid;
        return res;
    }

    /* Restore the previous window procedure and remove window properties
     * before destruction. */
    if (msg == WM_NCDESTROY && old) {
        nui_destroy_live_resize(hwnd);
        if (GetPropW(hwnd, NANO_UI_TOUCHPAD_CAPABLE)) {
            if (s_register_touchpad_win) {
                s_register_touchpad_win(hwnd, FALSE);
            }
            RemovePropW(hwnd, NANO_UI_TOUCHPAD_CAPABLE);
        }
        SetWindowLongPtrW(hwnd, GWLP_WNDPROC, (LONG_PTR)old);
        RemovePropW(hwnd, NANO_UI_OLD_PROC);
        RemovePropW(hwnd, NANO_UI_NATIVE_FRAME);
        RemovePropW(hwnd, NANO_UI_IN_SIZEMOVE);
    }

    if (old) {
        return CallWindowProcW(old, hwnd, msg, wparam, lparam);
    }
    return DefWindowProcW(hwnd, msg, wparam, lparam);
}

static int nano_ui_ensure_subclass(HWND hwnd)
{
    if (!hwnd) {
        return 0;
    }
    if (GetPropW(hwnd, NANO_UI_OLD_PROC)) {
        return 1;
    }
    WNDPROC old = (WNDPROC)(LONG_PTR)SetWindowLongPtrW(hwnd, GWLP_WNDPROC, (LONG_PTR)nano_ui_frame_proc);
    if (!old) {
        return 0;
    }
    SetPropW(hwnd, NANO_UI_OLD_PROC, (HANDLE)old);
    nano_ui_load_scroll_apis();
    if (s_register_touchpad_win && s_register_touchpad_win(hwnd, TRUE)) {
        SetPropW(hwnd, NANO_UI_TOUCHPAD_CAPABLE, (HANDLE)(INT_PTR)1);
    }
    return 1;
}

void nano_ui_install_win32_resize_hook(void *window)
{
    nano_ui_ensure_subclass((HWND)window);
}

void nano_ui_set_win32_live_resize_cb(void *window, nano_ui_live_resize_cb cb)
{
    HWND hwnd = (HWND)window;
    if (!hwnd) {
        return;
    }
    nui_destroy_live_resize(hwnd);
    if (!cb) {
        return;
    }
    if (!nano_ui_ensure_subclass(hwnd)) {
        return;
    }
    NuiLiveResizeState *st = (NuiLiveResizeState *)calloc(1, sizeof(NuiLiveResizeState));
    if (!st) {
        return;
    }
    st->hwnd = hwnd;
    st->cb = cb;
    st->wake_event = CreateEventW(NULL, FALSE, FALSE, NULL);
    LARGE_INTEGER freq;
    QueryPerformanceFrequency(&freq);
    st->qpc_freq = freq.QuadPart > 0 ? freq.QuadPart : 10000000LL;
    /* Default half-vblank throttle assumes 120 Hz until DwmFlush measures the
     * active monitor's real refresh interval. */
    st->vblank_ticks = st->qpc_freq / 120;
    if (!st->wake_event) {
        free(st);
        return;
    }
    SetPropW(hwnd, NANO_UI_LIVE_RESIZE, (HANDLE)st);
}

int nano_ui_window_in_sizemove(void *window)
{
    HWND hwnd = (HWND)window;
    return (hwnd && GetPropW(hwnd, NANO_UI_IN_SIZEMOVE) != NULL) ? 1 : 0;
}

/* Expand or shrink the outer window rectangle by the frame thickness and
 * trigger a frame recalculation via SWP_FRAMECHANGED. */
static void nano_ui_refit(HWND hwnd, int sign)
{
    RECT r;
    int across = 0;
    int down = 0;
    if (!GetWindowRect(hwnd, &r)) {
        return;
    }
    if (nano_ui_has_sizing_frame(hwnd) && !IsZoomed(hwnd)) {
        nano_ui_frame_metrics(hwnd, &across, &down);
    }
    SetWindowPos(
        hwnd,
        NULL,
        0,
        0,
        (r.right - r.left) + sign * 2 * across,
        (r.bottom - r.top) + sign * down,
        SWP_NOMOVE | SWP_NOZORDER | SWP_NOACTIVATE | SWP_FRAMECHANGED);
}

void nano_ui_set_native_frame(void *window, int on)
{
    HWND hwnd = (HWND)window;
    int was_on;
    if (!hwnd) {
        return;
    }
    was_on = GetPropW(hwnd, NANO_UI_NATIVE_FRAME) != NULL;
    if (on && !was_on) {
        if (!nano_ui_ensure_subclass(hwnd)) {
            return;
        }
        SetPropW(hwnd, NANO_UI_NATIVE_FRAME, (HANDLE)(INT_PTR)1);
        nano_ui_refit(hwnd, 1);
    } else if (!on && was_on) {
        RemovePropW(hwnd, NANO_UI_NATIVE_FRAME);
        nano_ui_refit(hwnd, -1);
    }
}

/* How much larger than its view the frame makes the window right now, in
 * window coordinates: the frame twice across and once down, or nothing for a
 * window without it, or one maximized or fullscreen, where it is off the
 * screen or not there. SDL sizes a borderless window as though its client
 * area were the whole of it, so whatever asks SDL for a size adds this. */
void nano_ui_native_frame_outset(void *window, int *across, int *down)
{
    HWND hwnd = (HWND)window;
    *across = 0;
    *down = 0;
    if (!hwnd || !GetPropW(hwnd, NANO_UI_NATIVE_FRAME) || !nano_ui_has_sizing_frame(hwnd) || IsZoomed(hwnd)) {
        return;
    }
    nano_ui_frame_metrics(hwnd, across, down);
    *across *= 2;
}

#elif defined(__APPLE__)

#include <objc/message.h>
#include <objc/objc.h>
#include <objc/runtime.h>
#include <pthread.h>

/* AppKit constants from <AppKit/NSWindow.h>. Keeping this file plain C avoids
 * Objective-C compiler driver quirks in Cabal/GHC while calling AppKit through
 * the Objective-C runtime. Every objc_msgSend call below returns a scalar or
 * pointer (never a struct), so the calling convention matches on both arm64
 * and x86_64. */
static const unsigned long NANO_NS_STYLE_FULL_SCREEN            = 1UL << 14;
static const unsigned long NANO_NS_STYLE_FULL_SIZE_CONTENT_VIEW = 1UL << 15;
static const long          NANO_NS_TITLE_VISIBLE                = 0;
static const long          NANO_NS_TITLE_HIDDEN                 = 1;
static const unsigned long NANO_NS_BUTTON_CLOSE                 = 0;
static const unsigned long NANO_NS_BUTTON_MINIATURIZE           = 1;
static const unsigned long NANO_NS_BUTTON_ZOOM                  = 2;

static char kNanoUiMacNativeFrameKey;

static id nano_ui_msg_id(id obj, const char *sel)
{
    return ((id (*)(id, SEL))objc_msgSend)(obj, sel_registerName(sel));
}

static void nano_ui_msg_void(id obj, const char *sel)
{
    ((void (*)(id, SEL))objc_msgSend)(obj, sel_registerName(sel));
}

static BOOL nano_ui_msg_bool(id obj, const char *sel)
{
    return ((BOOL (*)(id, SEL))objc_msgSend)(obj, sel_registerName(sel));
}

static unsigned long nano_ui_msg_ulong(id obj, const char *sel)
{
    return ((unsigned long (*)(id, SEL))objc_msgSend)(obj, sel_registerName(sel));
}

static long nano_ui_msg_long(id obj, const char *sel)
{
    return ((long (*)(id, SEL))objc_msgSend)(obj, sel_registerName(sel));
}

static void nano_ui_msg_void_id(id obj, const char *sel, id arg)
{
    ((void (*)(id, SEL, id))objc_msgSend)(obj, sel_registerName(sel), arg);
}

static void nano_ui_msg_void_bool(id obj, const char *sel, BOOL arg)
{
    ((void (*)(id, SEL, BOOL))objc_msgSend)(obj, sel_registerName(sel), arg);
}

static void nano_ui_msg_void_ulong(id obj, const char *sel, unsigned long arg)
{
    ((void (*)(id, SEL, unsigned long))objc_msgSend)(obj, sel_registerName(sel), arg);
}

static void nano_ui_msg_void_long(id obj, const char *sel, long arg)
{
    ((void (*)(id, SEL, long))objc_msgSend)(obj, sel_registerName(sel), arg);
}

static void nano_ui_msg_void_double(id obj, const char *sel, double arg)
{
    ((void (*)(id, SEL, double))objc_msgSend)(obj, sel_registerName(sel), arg);
}

static id nano_ui_msg_id_ulong(id obj, const char *sel, unsigned long arg)
{
    return ((id (*)(id, SEL, unsigned long))objc_msgSend)(obj, sel_registerName(sel), arg);
}

static BOOL nano_ui_responds(id obj, const char *sel_name)
{
    if (!obj) {
        return NO;
    }
    return ((BOOL (*)(id, SEL, SEL))objc_msgSend)(
        obj,
        sel_registerName("respondsToSelector:"),
        sel_registerName(sel_name));
}

/* Whether nswindow currently has DecorationsFrame active (and is not in
 * native fullscreen, where AppKit already squares the window). */
static bool nano_ui_has_square_corners(id nswindow)
{
    if (!nswindow || !objc_getAssociatedObject(nswindow, &kNanoUiMacNativeFrameKey)) {
        return false;
    }
    unsigned long style = nano_ui_msg_ulong(nswindow, "styleMask");
    return (style & NANO_NS_STYLE_FULL_SCREEN) == 0;
}

static bool nano_ui_is_framed_view(id view)
{
    if (!view) {
        return false;
    }
    return nano_ui_has_square_corners(nano_ui_msg_id(view, "window"));
}

static id nano_ui_window_for_cgs(id cgs_window)
{
    if (!cgs_window || !nano_ui_responds(cgs_window, "windowID")) {
        return (id)NULL;
    }
    unsigned int win_id = ((unsigned int (*)(id, SEL))objc_msgSend)(
        cgs_window, sel_registerName("windowID"));
    if (win_id == 0) {
        return (id)NULL;
    }
    Class app_cls = objc_getClass("NSApplication");
    if (!app_cls) {
        return (id)NULL;
    }
    id app = ((id (*)(Class, SEL))objc_msgSend)(app_cls, sel_registerName("sharedApplication"));
    if (!app) {
        return (id)NULL;
    }
    return ((id (*)(id, SEL, long))objc_msgSend)(
        app, sel_registerName("windowWithWindowNumber:"), (long)win_id);
}

/* Autoreleased NSViewCornerRadii with all four corners zeroed (macOS 27+). */
static id nano_ui_zero_corner_radii(void)
{
    Class radii_cls = objc_getClass("NSViewCornerRadii");
    Class number_cls = objc_getClass("NSNumber");
    Class str_cls = objc_getClass("NSString");
    if (!radii_cls || !number_cls || !str_cls) {
        return (id)NULL;
    }
    id alloced = ((id (*)(Class, SEL))objc_msgSend)(radii_cls, sel_registerName("alloc"));
    id obj = alloced ? nano_ui_msg_id(alloced, "init") : (id)NULL;
    if (!obj) {
        return (id)NULL;
    }
    id zero = ((id (*)(Class, SEL, double))objc_msgSend)(
        number_cls, sel_registerName("numberWithDouble:"), 0.0);
    if (zero) {
        static const char *keys[4] = { "topLeft", "topRight", "bottomLeft", "bottomRight" };
        SEL set_val_sel = sel_registerName("setValue:forKey:");
        SEL str_sel = sel_registerName("stringWithUTF8String:");
        for (int i = 0; i < 4; i++) {
            id key = ((id (*)(Class, SEL, const char *))objc_msgSend)(str_cls, str_sel, keys[i]);
            if (key) {
                ((void (*)(id, SEL, id, id))objc_msgSend)(obj, set_val_sel, zero, key);
            }
        }
    }
    return nano_ui_msg_id(obj, "autorelease");
}

/* Replace an instance method on cls only when it exists and matches the
 * expected argument count and return-type encoding, avoiding ABI mismatches
 * across macOS releases. */
static void nano_ui_swizzle(
    Class cls,
    const char *sel_name,
    IMP replacement,
    IMP *orig_out,
    unsigned int expected_args,
    const char *expected_ret_chars)
{
    if (!cls || !orig_out) {
        return;
    }
    SEL sel = sel_registerName(sel_name);
    Method m = class_getInstanceMethod(cls, sel);
    if (!m || method_getNumberOfArguments(m) != expected_args) {
        return;
    }
    const char *types = method_getTypeEncoding(m);
    if (!types || types[0] == '\0' || !strchr(expected_ret_chars, types[0])) {
        return;
    }
    IMP orig = method_getImplementation(m);
    if (orig == replacement) {
        return;
    }
    /* Publish the original IMP before exposing the replacement method. */
    *orig_out = orig;
    if (!class_addMethod(cls, sel, replacement, types)) {
        method_setImplementation(m, replacement);
    }
}

/* Per-window square-corner hooks for titled DecorationsFrame windows.
 * Windows without kNanoUiMacNativeFrameKey (DecorationsFull, child windows,
 * system panels) pass straight through to the original AppKit implementation. */
static IMP s_orig_win_corner_mask = (IMP)NULL;
static IMP s_orig_frame_corner_mask = (IMP)NULL;
static IMP s_orig_frame_top_rounded = (IMP)NULL;
static IMP s_orig_frame_bottom_rounded = (IMP)NULL;
static IMP s_orig_frame_corner_radii = (IMP)NULL;
static IMP s_orig_cgs_set_corner_mask = (IMP)NULL;

#define NANO_UI_DEFINE_ZERO_DOUBLE_HOOK(name, orig_var, pred)          \
    static IMP orig_var = (IMP)NULL;                                   \
    static double name(id self, SEL _cmd)                              \
    {                                                                  \
        if (pred(self)) {                                              \
            return 0.0;                                                \
        }                                                              \
        return ((double (*)(id, SEL))orig_var)(self, _cmd);            \
    }

NANO_UI_DEFINE_ZERO_DOUBLE_HOOK(nano_ui_hook_win_corner_radius, s_orig_win_corner_radius, nano_ui_has_square_corners)
NANO_UI_DEFINE_ZERO_DOUBLE_HOOK(nano_ui_hook_win_eff_corner_radius, s_orig_win_eff_corner_radius, nano_ui_has_square_corners)
NANO_UI_DEFINE_ZERO_DOUBLE_HOOK(nano_ui_hook_win_top_corner_radius, s_orig_win_top_corner_radius, nano_ui_has_square_corners)
NANO_UI_DEFINE_ZERO_DOUBLE_HOOK(nano_ui_hook_win_bottom_corner_radius, s_orig_win_bottom_corner_radius, nano_ui_has_square_corners)
NANO_UI_DEFINE_ZERO_DOUBLE_HOOK(nano_ui_hook_frame_corner_radius, s_orig_frame_corner_radius, nano_ui_is_framed_view)
NANO_UI_DEFINE_ZERO_DOUBLE_HOOK(nano_ui_hook_frame_cached_radius, s_orig_frame_cached_radius, nano_ui_is_framed_view)
NANO_UI_DEFINE_ZERO_DOUBLE_HOOK(nano_ui_hook_frame_cached_default_radius, s_orig_frame_cached_default_radius, nano_ui_is_framed_view)

#undef NANO_UI_DEFINE_ZERO_DOUBLE_HOOK

static id nano_ui_hook_win_corner_mask(id self, SEL _cmd)
{
    if (nano_ui_has_square_corners(self)) {
        return (id)NULL;
    }
    return ((id (*)(id, SEL))s_orig_win_corner_mask)(self, _cmd);
}

static id nano_ui_hook_frame_corner_mask(id self, SEL _cmd)
{
    if (nano_ui_is_framed_view(self)) {
        return (id)NULL;
    }
    return ((id (*)(id, SEL))s_orig_frame_corner_mask)(self, _cmd);
}

static BOOL nano_ui_hook_frame_top_rounded(id self, SEL _cmd)
{
    if (nano_ui_is_framed_view(self)) {
        return NO;
    }
    return ((BOOL (*)(id, SEL))s_orig_frame_top_rounded)(self, _cmd);
}

static BOOL nano_ui_hook_frame_bottom_rounded(id self, SEL _cmd)
{
    if (nano_ui_is_framed_view(self)) {
        return NO;
    }
    return ((BOOL (*)(id, SEL))s_orig_frame_bottom_rounded)(self, _cmd);
}

static id nano_ui_hook_frame_corner_radii(id self, SEL _cmd)
{
    if (nano_ui_is_framed_view(self)) {
        id zero = nano_ui_zero_corner_radii();
        if (zero) {
            return zero;
        }
    }
    return ((id (*)(id, SEL))s_orig_frame_corner_radii)(self, _cmd);
}

static void nano_ui_hook_cgs_set_corner_mask(id self, SEL _cmd, id mask)
{
    if (nano_ui_has_square_corners(nano_ui_window_for_cgs(self))) {
        ((void (*)(id, SEL, id))s_orig_cgs_set_corner_mask)(self, _cmd, (id)NULL);
        return;
    }
    ((void (*)(id, SEL, id))s_orig_cgs_set_corner_mask)(self, _cmd, mask);
}

static pthread_once_t s_corner_hooks_once = PTHREAD_ONCE_INIT;

static void nano_ui_install_corner_hooks(void)
{
    Class win_cls = objc_getClass("NSWindow");
    Class frame_cls = objc_getClass("NSThemeFrame");
    Class cgs_cls = objc_getClass("NSCGSWindow");

    nano_ui_swizzle(win_cls, "_cornerMask", (IMP)nano_ui_hook_win_corner_mask, &s_orig_win_corner_mask, 2, "@");
    nano_ui_swizzle(win_cls, "_cornerRadius", (IMP)nano_ui_hook_win_corner_radius, &s_orig_win_corner_radius, 2, "d");
    nano_ui_swizzle(win_cls, "_effectiveCornerRadius", (IMP)nano_ui_hook_win_eff_corner_radius, &s_orig_win_eff_corner_radius, 2, "d");
    nano_ui_swizzle(win_cls, "_topCornerRadius", (IMP)nano_ui_hook_win_top_corner_radius, &s_orig_win_top_corner_radius, 2, "d");
    nano_ui_swizzle(win_cls, "_bottomCornerRadius", (IMP)nano_ui_hook_win_bottom_corner_radius, &s_orig_win_bottom_corner_radius, 2, "d");

    nano_ui_swizzle(frame_cls, "_cornerMask", (IMP)nano_ui_hook_frame_corner_mask, &s_orig_frame_corner_mask, 2, "@");
    nano_ui_swizzle(frame_cls, "topCornerRounded", (IMP)nano_ui_hook_frame_top_rounded, &s_orig_frame_top_rounded, 2, "Bc");
    nano_ui_swizzle(frame_cls, "bottomCornerRounded", (IMP)nano_ui_hook_frame_bottom_rounded, &s_orig_frame_bottom_rounded, 2, "Bc");
    nano_ui_swizzle(frame_cls, "_cornerRadius", (IMP)nano_ui_hook_frame_corner_radius, &s_orig_frame_corner_radius, 2, "d");
    nano_ui_swizzle(frame_cls, "_getCachedWindowCornerRadius", (IMP)nano_ui_hook_frame_cached_radius, &s_orig_frame_cached_radius, 2, "d");
    nano_ui_swizzle(frame_cls, "_getCachedDefaultWindowCornerRadius", (IMP)nano_ui_hook_frame_cached_default_radius, &s_orig_frame_cached_default_radius, 2, "d");
    if (objc_getClass("NSViewCornerRadii")) {
        nano_ui_swizzle(frame_cls, "_getCachedWindowCornerRadii", (IMP)nano_ui_hook_frame_corner_radii, &s_orig_frame_corner_radii, 2, "@");
    }

    nano_ui_swizzle(cgs_cls, "setCornerMask:", (IMP)nano_ui_hook_cgs_set_corner_mask, &s_orig_cgs_set_corner_mask, 3, "v");
}

static void nano_ui_ensure_corner_hooks(void)
{
    pthread_once(&s_corner_hooks_once, nano_ui_install_corner_hooks);
}

/* Hide AppKit's CUIWindowBorderLayer highlight (macOS 26+) inside NSThemeFrame
 * so it does not paint a bright rounded rim over the view's own border. */
static void nano_ui_set_border_layer_hidden(id layer, id skip_layer, BOOL hidden, int depth)
{
    if (!layer || layer == skip_layer || depth > 8) {
        return;
    }
    id name = nano_ui_msg_id(layer, "name");
    if (name) {
        const char *utf8 = ((const char *(*)(id, SEL))objc_msgSend)(name, sel_registerName("UTF8String"));
        if (utf8 && strcmp(utf8, "CUIWindowBorderLayer") == 0) {
            if (nano_ui_msg_bool(layer, "isHidden") != hidden) {
                nano_ui_msg_void_bool(layer, "setHidden:", hidden);
            }
            return;
        }
    }
    id sublayers = nano_ui_msg_id(layer, "sublayers");
    if (!sublayers) {
        return;
    }
    unsigned long count = nano_ui_msg_ulong(sublayers, "count");
    SEL obj_at_idx = sel_registerName("objectAtIndex:");
    for (unsigned long i = 0; i < count; i++) {
        id child = ((id (*)(id, SEL, unsigned long))objc_msgSend)(sublayers, obj_at_idx, i);
        nano_ui_set_border_layer_hidden(child, skip_layer, hidden, depth + 1);
    }
}

static void nano_ui_refresh_corner_mask(id nswindow, BOOL square)
{
    id content_view = nano_ui_msg_id(nswindow, "contentView");
    id theme_frame = content_view ? nano_ui_msg_id(content_view, "superview") : (id)NULL;
    if (theme_frame) {
        if (nano_ui_responds(theme_frame, "_invalidateCornerConfiguration")) {
            nano_ui_msg_void(theme_frame, "_invalidateCornerConfiguration");
        }
        if (square && nano_ui_responds(theme_frame, "layer")) {
            id layer = nano_ui_msg_id(theme_frame, "layer");
            if (layer && nano_ui_responds(layer, "setCornerRadius:")) {
                nano_ui_msg_void_double(layer, "setCornerRadius:", 0.0);
            }
        }
    }
    if (nano_ui_responds(nswindow, "_cornerMaskChanged")) {
        nano_ui_msg_void(nswindow, "_cornerMaskChanged");
    } else if (nano_ui_responds(nswindow, "_updateCornerMask")) {
        nano_ui_msg_void(nswindow, "_updateCornerMask");
    }
    nano_ui_msg_void(nswindow, "invalidateShadow");
}

static id nano_ui_push_pool(void)
{
    Class cls = objc_getClass("NSAutoreleasePool");
    if (!cls) {
        return (id)NULL;
    }
    id alloced = ((id (*)(Class, SEL))objc_msgSend)(cls, sel_registerName("alloc"));
    return alloced ? nano_ui_msg_id(alloced, "init") : (id)NULL;
}

static void nano_ui_pop_pool(id pool)
{
    if (pool) {
        nano_ui_msg_void(pool, "drain");
    }
}

static id nano_ui_cocoa_window(SDL_Window *window)
{
    if (!window) {
        return (id)NULL;
    }
    SDL_PropertiesID props = SDL_GetWindowProperties(window);
    if (!props) {
        return (id)NULL;
    }
    return (id)SDL_GetPointerProperty(props, SDL_PROP_WINDOW_COCOA_WINDOW_POINTER, NULL);
}

/* Matches SDL's SetWindowStyle() in SDL_cocoawindow.m: -[NSWindow setStyleMask:]
 * disrupts contentView.nextResponder (SDL's SDL3Cocoa_WindowListener) and
 * clears the window title, so preserve and restore both. */
static void nano_ui_set_style_mask(SDL_Window *window, id nswindow, unsigned long style)
{
    id content_view = nano_ui_msg_id(nswindow, "contentView");
    id next_responder = content_view ? nano_ui_msg_id(content_view, "nextResponder") : (id)NULL;
    if (next_responder) {
        (void)nano_ui_msg_id(next_responder, "retain");
        nano_ui_msg_void_id(content_view, "setNextResponder:", (id)NULL);
    }

    nano_ui_msg_void_ulong(nswindow, "setStyleMask:", style);

    if (content_view && next_responder) {
        if (nano_ui_msg_id(content_view, "nextResponder") != next_responder) {
            nano_ui_msg_void_id(content_view, "setNextResponder:", next_responder);
        }
        nano_ui_msg_void(next_responder, "release");
    }

    /* SDL_SetWindowTitle short-circuits when the string matches window->title,
     * so restore the title directly on the NSWindow. */
    const char *title = SDL_GetWindowTitle(window);
    if (title) {
        Class nsstring_cls = objc_getClass("NSString");
        if (nsstring_cls) {
            id alloced = ((id (*)(Class, SEL))objc_msgSend)(nsstring_cls, sel_registerName("alloc"));
            id nsstr = alloced
                ? ((id (*)(id, SEL, const char *))objc_msgSend)(alloced, sel_registerName("initWithUTF8String:"), title)
                : (id)NULL;
            if (nsstr) {
                nano_ui_msg_void_id(nswindow, "setTitle:", nsstr);
                nano_ui_msg_void(nsstr, "release");
            }
        }
    }
}

/* Walk up from the standard close button to AppKit's NSTitlebarContainerView,
 * stopping before NSThemeFrame (contentView.superview) so we never hide the
 * root frame view even if AppKit changes intermediate nesting. */
static id nano_ui_titlebar_container(id nswindow)
{
    id close_btn = nano_ui_msg_id_ulong(nswindow, "standardWindowButton:", NANO_NS_BUTTON_CLOSE);
    if (!close_btn) {
        return (id)NULL;
    }
    id content_view = nano_ui_msg_id(nswindow, "contentView");
    id theme_frame = content_view ? nano_ui_msg_id(content_view, "superview") : (id)NULL;
    id view = nano_ui_msg_id(close_btn, "superview");
    while (view && view != theme_frame) {
        const char *cls_name = object_getClassName(view);
        if (cls_name && strcmp(cls_name, "NSTitlebarContainerView") == 0) {
            return view;
        }
        view = nano_ui_msg_id(view, "superview");
    }
    return (id)NULL;
}

static void nano_ui_apply_titlebar_hidden(id nswindow, BOOL hidden)
{
    static const unsigned long buttons[3] = {
        NANO_NS_BUTTON_CLOSE,
        NANO_NS_BUTTON_MINIATURIZE,
        NANO_NS_BUTTON_ZOOM,
    };

    if (nano_ui_msg_bool(nswindow, "titlebarAppearsTransparent") != hidden) {
        nano_ui_msg_void_bool(nswindow, "setTitlebarAppearsTransparent:", hidden);
    }
    long want_vis = hidden ? NANO_NS_TITLE_HIDDEN : NANO_NS_TITLE_VISIBLE;
    if (nano_ui_msg_long(nswindow, "titleVisibility") != want_vis) {
        nano_ui_msg_void_long(nswindow, "setTitleVisibility:", want_vis);
    }
    /* Hide the traffic-light buttons visually without disabling them: keeping
     * AXFullScreenButton enabled lets macOS tiling window managers (such as
     * AeroSpace) classify the window as a regular tileable window instead of a
     * floating dialog. */
    for (int i = 0; i < 3; i++) {
        id btn = nano_ui_msg_id_ulong(nswindow, "standardWindowButton:", buttons[i]);
        if (btn && nano_ui_msg_bool(btn, "isHidden") != hidden) {
            nano_ui_msg_void_bool(btn, "setHidden:", hidden);
        }
    }
    /* Hide NSTitlebarContainerView so the invisible 28 pt title bar strip does
     * not intercept clicks or drags aimed at the view's own title bar. */
    id container = nano_ui_titlebar_container(nswindow);
    if (container && nano_ui_msg_bool(container, "isHidden") != hidden) {
        nano_ui_msg_void_bool(container, "setHidden:", hidden);
    }
    id content_view = nano_ui_msg_id(nswindow, "contentView");
    id theme_frame = content_view ? nano_ui_msg_id(content_view, "superview") : (id)NULL;
    if (theme_frame && nano_ui_responds(theme_frame, "layer")) {
        id frame_layer = nano_ui_msg_id(theme_frame, "layer");
        id content_layer = (content_view && nano_ui_responds(content_view, "layer"))
            ? nano_ui_msg_id(content_view, "layer")
            : (id)NULL;
        nano_ui_set_border_layer_hidden(frame_layer, content_layer, hidden, 0);
    }
}

void nano_ui_set_macos_frame(SDL_Window *window, int on)
{
    id nswindow = nano_ui_cocoa_window(window);
    if (!nswindow) {
        return;
    }
    id pool = nano_ui_push_pool();

    int was_on = objc_getAssociatedObject(nswindow, &kNanoUiMacNativeFrameKey) != (id)NULL;
    if (on) {
        nano_ui_ensure_corner_hooks();
        objc_setAssociatedObject(nswindow, &kNanoUiMacNativeFrameKey, nswindow, OBJC_ASSOCIATION_ASSIGN);
        SDL_WindowFlags flags = SDL_GetWindowFlags(window);
        unsigned long style = nano_ui_msg_ulong(nswindow, "styleMask");
        if (!(flags & SDL_WINDOW_FULLSCREEN) && !(style & NANO_NS_STYLE_FULL_SCREEN)) {
            int w = 0;
            int h = 0;
            bool have_size = !(flags & SDL_WINDOW_MAXIMIZED) && SDL_GetWindowSize(window, &w, &h) && w > 0 && h > 0;
            if (!(style & NANO_NS_STYLE_FULL_SIZE_CONTENT_VIEW)) {
                nano_ui_set_style_mask(window, nswindow, style | NANO_NS_STYLE_FULL_SIZE_CONTENT_VIEW);
                if (have_size) {
                    SDL_SetWindowSize(window, w, h);
                }
            }
            nano_ui_apply_titlebar_hidden(nswindow, YES);
            nano_ui_refresh_corner_mask(nswindow, YES);
        }
    } else if (was_on) {
        objc_setAssociatedObject(nswindow, &kNanoUiMacNativeFrameKey, (id)NULL, OBJC_ASSOCIATION_ASSIGN);
        SDL_WindowFlags flags = SDL_GetWindowFlags(window);
        unsigned long style = nano_ui_msg_ulong(nswindow, "styleMask");
        if (!(flags & SDL_WINDOW_FULLSCREEN) && !(style & NANO_NS_STYLE_FULL_SCREEN)) {
            int w = 0;
            int h = 0;
            bool have_size = !(flags & SDL_WINDOW_MAXIMIZED) && SDL_GetWindowSize(window, &w, &h) && w > 0 && h > 0;
            if (style & NANO_NS_STYLE_FULL_SIZE_CONTENT_VIEW) {
                nano_ui_set_style_mask(window, nswindow, style & ~NANO_NS_STYLE_FULL_SIZE_CONTENT_VIEW);
                if (have_size) {
                    SDL_SetWindowSize(window, w, h);
                }
            }
        }
        nano_ui_apply_titlebar_hidden(nswindow, NO);
        nano_ui_refresh_corner_mask(nswindow, NO);
    }

    nano_ui_pop_pool(pool);
}

/* Re-assert the hidden-titlebar state when DecorationsFrame is active: on
 * macOS 15+, updating -[NSWindow setTitle:] can unhide the native title bar,
 * and leaving fullscreen lets SDL rebuild the styleMask without
 * NSWindowStyleMaskFullSizeContentView. Fast no-op when already applied. */
void nano_ui_refresh_macos_frame(SDL_Window *window)
{
    id nswindow = nano_ui_cocoa_window(window);
    if (!nswindow || !objc_getAssociatedObject(nswindow, &kNanoUiMacNativeFrameKey)) {
        return;
    }
    SDL_WindowFlags flags = SDL_GetWindowFlags(window);
    if (flags & SDL_WINDOW_FULLSCREEN) {
        return;
    }
    id pool = nano_ui_push_pool();
    unsigned long style = nano_ui_msg_ulong(nswindow, "styleMask");
    if (!(style & NANO_NS_STYLE_FULL_SCREEN)) {
        bool style_restored = false;
        if (!(style & NANO_NS_STYLE_FULL_SIZE_CONTENT_VIEW)) {
            int w = 0;
            int h = 0;
            bool have_size = !(flags & SDL_WINDOW_MAXIMIZED) && SDL_GetWindowSize(window, &w, &h) && w > 0 && h > 0;
            nano_ui_set_style_mask(window, nswindow, style | NANO_NS_STYLE_FULL_SIZE_CONTENT_VIEW);
            if (have_size) {
                SDL_SetWindowSize(window, w, h);
            }
            style_restored = true;
        }
        nano_ui_apply_titlebar_hidden(nswindow, YES);
        if (style_restored) {
            nano_ui_refresh_corner_mask(nswindow, YES);
        }
    }
    nano_ui_pop_pool(pool);
}

/* Register volatile NSUserDefaults for macOS key repeat and trackpad scroll
 * momentum after SDL_Init. SDL 3.2/3.3 hardcodes ApplePressAndHoldEnabled=YES,
 * and SDL's Cocoa_RegisterApp can skip registerUserDefaults on non-nib binaries
 * where [NSApp finishLaunching] runs before setDelegate:. Reading the SDL hints
 * lets SDL_MAC_PRESS_AND_HOLD=1 / SDL_MAC_SCROLL_MOMENTUM=0 still override. */
void nano_ui_apply_macos_defaults(void)
{
    bool press_and_hold = SDL_GetHintBoolean("SDL_MAC_PRESS_AND_HOLD", false);
    bool scroll_momentum = SDL_GetHintBoolean("SDL_MAC_SCROLL_MOMENTUM", true);
    Class defaults_cls = objc_getClass("NSUserDefaults");
    Class dict_cls = objc_getClass("NSMutableDictionary");
    Class num_cls = objc_getClass("NSNumber");
    Class str_cls = objc_getClass("NSString");
    if (!defaults_cls || !dict_cls || !num_cls || !str_cls) {
        return;
    }
    id pool = nano_ui_push_pool();
    id defaults = ((id (*)(Class, SEL))objc_msgSend)(
        defaults_cls, sel_registerName("standardUserDefaults"));
    id dict = ((id (*)(Class, SEL, unsigned long))objc_msgSend)(
        dict_cls, sel_registerName("dictionaryWithCapacity:"), 2UL);
    if (defaults && dict) {
        SEL num_bool_sel = sel_registerName("numberWithBool:");
        SEL str_sel = sel_registerName("stringWithUTF8String:");
        SEL set_obj_sel = sel_registerName("setObject:forKey:");
        id k_pah = ((id (*)(Class, SEL, const char *))objc_msgSend)(
            str_cls, str_sel, "ApplePressAndHoldEnabled");
        id v_pah = ((id (*)(Class, SEL, BOOL))objc_msgSend)(
            num_cls, num_bool_sel, press_and_hold ? YES : NO);
        id k_mom = ((id (*)(Class, SEL, const char *))objc_msgSend)(
            str_cls, str_sel, "AppleMomentumScrollSupported");
        id v_mom = ((id (*)(Class, SEL, BOOL))objc_msgSend)(
            num_cls, num_bool_sel, scroll_momentum ? YES : NO);
        if (k_pah && v_pah) {
            ((void (*)(id, SEL, id, id))objc_msgSend)(dict, set_obj_sel, v_pah, k_pah);
        }
        if (k_mom && v_mom) {
            ((void (*)(id, SEL, id, id))objc_msgSend)(dict, set_obj_sel, v_mom, k_mom);
        }
        nano_ui_msg_void_id(defaults, "registerDefaults:", dict);
    }
    nano_ui_pop_pool(pool);
}

/* Scope AppKit NSEvent scroll metadata strictly to active
 * -[SDL3Cocoa_WindowListener scrollWheel:] dispatch so synthetic SDL_PushEvent
 * calls never inherit a stale [NSApp currentEvent] and non-Cocoa drivers
 * (such as dummy/offscreen in headless tests) never touch AppKit. */
static IMP s_orig_scroll_wheel = (IMP)NULL;
static id s_cocoa_scroll_event = (id)NULL;
static pthread_once_t s_scroll_swizzle_once = PTHREAD_ONCE_INIT;

static void nano_ui_hook_scroll_wheel(id self, SEL _cmd, id event)
{
    id prev = s_cocoa_scroll_event;
    s_cocoa_scroll_event = event;
    ((void (*)(id, SEL, id))s_orig_scroll_wheel)(self, _cmd, event);
    s_cocoa_scroll_event = prev;
}

static void nano_ui_install_cocoa_scroll_swizzle(void)
{
    Class listener_cls = objc_getClass("SDL3Cocoa_WindowListener");
    nano_ui_swizzle(
        listener_cls,
        "scrollWheel:",
        (IMP)nano_ui_hook_scroll_wheel,
        &s_orig_scroll_wheel,
        3,
        "v");
}

static bool SDLCALL nano_ui_scroll_watch(void *userdata, SDL_Event *event)
{
    (void)userdata;
    if (!event || event->type != SDL_EVENT_MOUSE_WHEEL || !pthread_main_np()) {
        return true;
    }
    id ev = s_cocoa_scroll_event;
    if (!ev) {
        return true;
    }
    BOOL precise = nano_ui_responds(ev, "hasPreciseScrollingDeltas")
        ? nano_ui_msg_bool(ev, "hasPreciseScrollingDeltas")
        : NO;
    unsigned long phase = nano_ui_responds(ev, "phase")
        ? nano_ui_msg_ulong(ev, "phase")
        : 0UL;
    unsigned long mom = nano_ui_responds(ev, "momentumPhase")
        ? nano_ui_msg_ulong(ev, "momentumPhase")
        : 0UL;
    Uint8 src = precise ? NANO_SCROLL_SRC_TRACKPAD : NANO_SCROLL_SRC_MOUSE;
    Uint8 ph = NANO_SCROLL_PHASE_NONE;
    if (mom != 0UL) {
        ph = NANO_SCROLL_PHASE_MOMENTUM;
    } else if ((phase & (1UL | 32UL)) != 0UL) {
        ph = NANO_SCROLL_PHASE_BEGAN;
    } else if ((phase & (4UL | 2UL)) != 0UL) {
        ph = NANO_SCROLL_PHASE_CHANGED;
    } else if ((phase & (8UL | 16UL)) != 0UL) {
        ph = NANO_SCROLL_PHASE_ENDED;
    }
    nano_ui_push_scroll_meta(
        event->wheel.timestamp,
        event->wheel.windowID,
        event->wheel.x,
        event->wheel.y,
        src,
        ph);
    return true;
}

void nano_ui_install_scroll_hook(void)
{
    if (s_scroll_watch_refs == 0) {
        const char *driver = SDL_GetCurrentVideoDriver();
        if (!driver || strcmp(driver, "cocoa") != 0) {
            return;
        }
        pthread_once(&s_scroll_swizzle_once, nano_ui_install_cocoa_scroll_swizzle);
        if (!s_orig_scroll_wheel) {
            return;
        }
        if (!SDL_AddEventWatch(nano_ui_scroll_watch, NULL)) {
            return;
        }
    }
    s_scroll_watch_refs++;
}

void nano_ui_remove_scroll_hook(void)
{
    if (s_scroll_watch_refs <= 0) {
        return;
    }
    s_scroll_watch_refs--;
    if (s_scroll_watch_refs == 0) {
        SDL_RemoveEventWatch(nano_ui_scroll_watch, NULL);
        nano_ui_clear_scroll_meta();
    }
}

#else

void nano_ui_install_scroll_hook(void)
{
}

void nano_ui_remove_scroll_hook(void)
{
}

int nano_ui_take_scroll_meta(
    Uint64 ts,
    Uint32 win_id,
    float x,
    float y,
    int *out_source,
    int *out_phase)
{
    (void)ts;
    (void)win_id;
    (void)x;
    (void)y;
    (void)out_source;
    (void)out_phase;
    return 0;
}

#endif
