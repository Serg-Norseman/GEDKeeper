/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using Android.Graphics;
using Android.Views;
using GKCore;
using GKCore.Design;
using Microsoft.Maui.ApplicationModel;
using Microsoft.Maui.Controls;
using AView = Android.Views.View;
using AViewGroup = Android.Views.ViewGroup;

namespace GKUI.Platform
{
    /// <summary>
    /// The global progress indicator: a thin filling line along the bottom edge
    /// of the screen.
    ///
    /// The line is a SurfaceView hosted directly in the DecorView of the
    /// topmost application window, so it stays visible above any navigation,
    /// the flyout and pushed modal pages, without blinking on transitions. Its
    /// buffer is redrawn right from the worker thread of
    /// AppHost.ExecuteWork(), so the progress stays live even though the UI
    /// thread is blocked by Join() for the duration of the work (this blocking
    /// is intentional: it keeps the screen de-facto blocked, as the modal
    /// progress dialog does on desktop).
    /// </summary>
    internal static class XFProgressOverlay
    {
        private const int LineHeightDp = 4;
        // switch to GravityFlags.Top to run the line along the top edge
        private const GravityFlags LineGravity = GravityFlags.Bottom;

        private static readonly object fLock = new object();

        private static ProgressLineView fLineView;
        private static int fMaximum = 1;
        private static int fValue;
        private static bool fActive;
        private static bool fPageHooked;

        private static Paint fTrackPaint;
        private static Paint fFillPaint;

        /// <summary>
        /// Subscribes re-attachment of the line to the window of every
        /// appearing page (covers navigation, the flyout and pushed modals).
        /// Idempotent; must be called once on the UI thread at startup.
        /// </summary>
        public static void HookPageEvents()
        {
            var app = Application.Current;
            if (app == null || fPageHooked) return;

            fPageHooked = true;
            app.PageAppearing += (sender, page) => EnsureAttached(page);
        }

        /// <summary>
        /// Places the line into the window that hosts the given page (normally
        /// the topmost one). Safe to call repeatedly; does nothing when the
        /// line is already in place. Must be called on the UI thread at idle
        /// time: the surface becomes live only after a normal layout pass.
        /// </summary>
        public static void EnsureAttached(Page page)
        {
            try {
                var root = FindWindowRoot(page) ?? GetActivityDecor();
                if (root == null) return;

                lock (fLock) {
                    if (fLineView == null) {
                        fLineView = new ProgressLineView(root.Context);
                    }

                    if (fLineView.Parent == root) return;

                    if (fLineView.Parent is AViewGroup oldParent) {
                        oldParent.RemoveView(fLineView);
                    }

                    var lp = new Android.Widget.FrameLayout.LayoutParams(
                        AViewGroup.LayoutParams.MatchParent, DpToPx(root, LineHeightDp), LineGravity);
                    lp.BottomMargin = GetBottomInset(root);
                    root.AddView(fLineView, lp);
                }
            } catch (Exception ex) {
                Logger.WriteError("XFProgressOverlay.EnsureAttached()", ex);
            }
        }

        /// <summary>
        /// Clears the line after a completed work. Called on the UI thread from
        /// ExecuteWork(): guarantees the line is hidden even when the work
        /// returned without End() or died on an exception.
        /// </summary>
        public static void Reset()
        {
            lock (fLock) {
                fActive = false;
                fValue = 0;
                Draw();
            }
        }

        internal static void Begin(int maximum)
        {
            lock (fLock) {
                fMaximum = (maximum > 0) ? maximum : 1;
                fValue = 0;
                fActive = true;
                Draw();
            }
        }

        internal static void StepTo(int value)
        {
            lock (fLock) {
                fValue = value;
                Draw();
            }
        }

        internal static void Increment(int value)
        {
            lock (fLock) {
                fValue += value;
                Draw();
            }
        }

        internal static void End()
        {
            lock (fLock) {
                fActive = false;
                Draw();
            }
        }

        internal static void RedrawSurface()
        {
            lock (fLock) {
                Draw();
            }
        }

        // must be called under fLock
        private static void Draw()
        {
            var lineView = fLineView;
            if (lineView == null) return;

            var holder = lineView.Holder;
            if (holder == null) return;

            var surface = holder.Surface;
            if (surface == null || !surface.IsValid) return;

            var canvas = holder.LockCanvas();
            if (canvas == null) return;

            try {
                // clear to fully transparent, so an inactive strip is invisible
#pragma warning disable 618 // drawColor(Color, PorterDuff.Mode), API 29 deprecation only
                canvas.DrawColor(Color.Transparent, PorterDuff.Mode.Clear);
#pragma warning restore 618

                if (fActive) {
                    if (fTrackPaint == null) {
                        fTrackPaint = new Paint() { AntiAlias = false, Color = Color.Argb(0x1E, 0x00, 0x00, 0x00) };
                        fFillPaint = new Paint() { AntiAlias = false, Color = Color.Argb(0xFF, 0x21, 0x96, 0xF3) };
                    }

                    canvas.DrawRect(0, 0, canvas.Width, canvas.Height, fTrackPaint);

                    double frac = Math.Min(1.0, Math.Max(0.0, (double)fValue / fMaximum));
                    canvas.DrawRect(0, 0, (float)(canvas.Width * frac), canvas.Height, fFillPaint);
                }
            } finally {
                holder.UnlockCanvasAndPost(canvas);
            }
        }

        /// <summary>
        /// The DecorView of the window that hosts the given page. MAUI shows
        /// pushed modal pages in separate native windows, so the walk up the
        /// native parents from the page's platform view lands exactly in the
        /// window which is on top right now.
        /// </summary>
        private static AViewGroup FindWindowRoot(Page page)
        {
            if (page?.Handler?.PlatformView is AView view) {
                // DecorView.Parent is ViewRootImpl, which is not a View
                while (view.Parent is AView parent) {
                    view = parent;
                }
                return view as AViewGroup;
            }
            return null;
        }

        private static AViewGroup GetActivityDecor()
        {
            return Microsoft.Maui.ApplicationModel.Platform.CurrentActivity?.Window?.DecorView as AViewGroup;
        }

        private static int DpToPx(AViewGroup root, int dp)
        {
            return (int)Math.Ceiling(dp * root.Context.Resources.DisplayMetrics.Density);
        }

        private static int GetBottomInset(AViewGroup root)
        {
            try {
                // RootWindowInsets is available since API 23; on older devices
                // the window itself ends above the navigation bar
                if (Android.OS.Build.VERSION.SdkInt >= Android.OS.BuildVersionCodes.M) {
                    var insets = root.RootWindowInsets;
                    if (insets != null) {
#pragma warning disable 618, CA1422 // SystemWindowInsetBottom is the only portable accessor here
                        return insets.SystemWindowInsetBottom;
#pragma warning restore 618, CA1422
                    }
                }
            } catch {
                // unexpected insets state, the line just sits flush
            }
            return 0;
        }
    }


    /// <summary>
    /// The transparent strip whose surface buffer is filled with the progress
    /// line. The surface is kept alive for the whole session; an inactive
    /// strip is simply cleared and stays invisible.
    /// </summary>
    internal sealed class ProgressLineView : SurfaceView, ISurfaceHolderCallback
    {
        public ProgressLineView(Android.Content.Context context) : base(context)
        {
            // the surface must composite above the window content and support
            // alpha, otherwise the strip punches a black band into the screen
            SetZOrderOnTop(true);
            Holder.SetFormat(Format.Rgba8888);
            Holder.AddCallback(this);
        }

        public void SurfaceCreated(ISurfaceHolder holder)
        {
            XFProgressOverlay.RedrawSurface();
        }

        public void SurfaceChanged(ISurfaceHolder holder, Format format, int width, int height)
        {
            XFProgressOverlay.RedrawSurface();
        }

        public void SurfaceDestroyed(ISurfaceHolder holder)
        {
        }
    }


    /// <summary>
    /// The progress controller passed to the works of AppHost.ExecuteWork().
    /// All calls come from the worker thread, the line is redrawn immediately.
    /// </summary>
    internal sealed class XFProgressController : IProgressController
    {
        public static readonly XFProgressController Instance = new XFProgressController();

        public bool IsCanceled
        {
            get { return false; }
        }

        public void Begin(int maximum, bool cancelable)
        {
            XFProgressOverlay.Begin(maximum);
        }

        public void Begin(string title, int maximum, bool cancelable = false)
        {
            // the thin line has no room for a title
            XFProgressOverlay.Begin(maximum);
        }

        public void End()
        {
            XFProgressOverlay.End();
        }

        public void End(ThreadError threadError)
        {
            XFProgressOverlay.End();
        }

        public void SetText(string text)
        {
            // the thin line has no room for text
        }

        public void StepTo(int value)
        {
            XFProgressOverlay.StepTo(value);
        }

        public void Increment(int value = 1)
        {
            XFProgressOverlay.Increment(value);
        }

        public void InvokeEx(Action action)
        {
            MainThread.BeginInvokeOnMainThread(action);
        }
    }
}
