// GEDKeeper. Licensed under GPL v3. See LICENSE in the project root.
//
// Verification stubs for the SkipAndroidHost build mode:
//   dotnet build -f net9.0-android -p:CheckEolWorkloads=false
//                -p:SkipAndroidHost=true -p:OutputType=Library
// The Android-only progress overlay (XFProgressOverlay.cs) is excluded by the
// csproj in this mode and replaced with these no-op implementations, so the
// rest of the code, including XamlC, gets a full semantic check on PCs where
// the Android workload is unusable (see GKvX/AGENTS.md). Compiled only when
// SkipAndroidHost=true; never included in real application builds.

using System;
using GKCore.Design;
using Microsoft.Maui.Controls;

namespace GKUI.Platform
{
    internal static class XFProgressOverlay
    {
        public static void HookPageEvents()
        {
        }

        public static void EnsureAttached(Page page)
        {
        }

        public static void Reset()
        {
        }
    }


    internal sealed class XFProgressController : IProgressController
    {
        public static readonly XFProgressController Instance = new XFProgressController();

        private XFProgressController()
        {
        }

        public bool IsCanceled
        {
            get { return false; }
        }

        public void Begin(int maximum, bool cancelable)
        {
        }

        public void Begin(string title, int maximum, bool cancelable = false)
        {
        }

        public void End()
        {
        }

        public void End(ThreadError threadError)
        {
        }

        public void SetText(string text)
        {
        }

        public void StepTo(int value)
        {
        }

        public void Increment(int value = 1)
        {
        }

        public void InvokeEx(Action action)
        {
            action();
        }
    }
}
