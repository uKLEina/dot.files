// wfocus: WSLからWindowsのウィンドウを前に出すための小さいツール。
//
// WSLg（Wayland）ではアプリから最小化を解いたり前に出したりできないので、
// Windows側からWin32 APIでWSLgのウィンドウ（msrdc.exe）を操作する。
//
// 使い方:
//   wfocus.exe save                 今前にいるウィンドウのハンドルを出力する
//   wfocus.exe raise-title <文字列> タイトルに<文字列>を含むWSLgのウィンドウを前に出す
//   wfocus.exe restore <ハンドル>   saveで出力したウィンドウを前に出す
//
// 終了コード: 0 成功 / 1 ウィンドウが無い・前に出せなかった / 2 使い方の誤り
//
// ビルド: build-wfocus.sh（Windowsに最初から入っているC# 5のコンパイラを使うので、
// 文字列補間などC# 6以降の書き方は使わない）

using System;
using System.Diagnostics;
using System.Runtime.InteropServices;
using System.Text;

static class WFocus
{
    delegate bool EnumWindowsProc(IntPtr hWnd, IntPtr lParam);

    [DllImport("user32.dll")]
    static extern bool EnumWindows(EnumWindowsProc lpEnumFunc, IntPtr lParam);

    [DllImport("user32.dll", CharSet = CharSet.Unicode)]
    static extern int GetWindowText(IntPtr hWnd, StringBuilder lpString, int nMaxCount);

    [DllImport("user32.dll")]
    static extern int GetWindowTextLength(IntPtr hWnd);

    [DllImport("user32.dll")]
    static extern uint GetWindowThreadProcessId(IntPtr hWnd, out uint lpdwProcessId);

    [DllImport("user32.dll")]
    static extern bool IsWindow(IntPtr hWnd);

    [DllImport("user32.dll")]
    static extern bool IsWindowVisible(IntPtr hWnd);

    [DllImport("user32.dll")]
    static extern bool IsIconic(IntPtr hWnd);

    [DllImport("user32.dll")]
    static extern bool ShowWindow(IntPtr hWnd, int nCmdShow);

    [DllImport("user32.dll")]
    static extern bool SetForegroundWindow(IntPtr hWnd);

    [DllImport("user32.dll")]
    static extern IntPtr GetForegroundWindow();

    const int SW_RESTORE = 9;

    static int Main(string[] args)
    {
        if (args.Length == 1 && args[0] == "save")
        {
            Console.WriteLine(GetForegroundWindow().ToInt64());
            return 0;
        }
        if (args.Length == 2 && args[0] == "raise-title")
        {
            IntPtr hWnd = FindWslgWindow(args[1]);
            if (hWnd == IntPtr.Zero)
            {
                Console.Error.WriteLine("wfocus: no WSLg window title contains: " + args[1]);
                return 1;
            }
            return Raise(hWnd);
        }
        if (args.Length == 2 && args[0] == "restore")
        {
            long handle;
            if (!long.TryParse(args[1], out handle))
            {
                return Usage();
            }
            IntPtr hWnd = new IntPtr(handle);
            if (!IsWindow(hWnd))
            {
                Console.Error.WriteLine("wfocus: window no longer exists: " + args[1]);
                return 1;
            }
            return Raise(hWnd);
        }
        return Usage();
    }

    static int Usage()
    {
        Console.Error.WriteLine("usage: wfocus.exe save | raise-title <text> | restore <handle>");
        return 2;
    }

    // タイトルにtextを含む、表示中のWSLgのウィンドウを探す。最小化中のウィンドウも対象。
    static IntPtr FindWslgWindow(string text)
    {
        IntPtr found = IntPtr.Zero;
        EnumWindows(delegate(IntPtr hWnd, IntPtr lParam)
        {
            if (!IsWindowVisible(hWnd)) return true;
            string title = GetTitle(hWnd);
            if (title.IndexOf(text, StringComparison.Ordinal) < 0) return true;
            if (!IsWslgWindow(hWnd)) return true;
            found = hWnd;
            return false;
        }, IntPtr.Zero);
        return found;
    }

    static string GetTitle(IntPtr hWnd)
    {
        int length = GetWindowTextLength(hWnd);
        if (length == 0) return "";
        StringBuilder sb = new StringBuilder(length + 1);
        GetWindowText(hWnd, sb, sb.Capacity);
        return sb.ToString();
    }

    static bool IsWslgWindow(IntPtr hWnd)
    {
        uint pid;
        GetWindowThreadProcessId(hWnd, out pid);
        try
        {
            using (Process p = Process.GetProcessById((int)pid))
            {
                return string.Equals(p.ProcessName, "msrdc", StringComparison.OrdinalIgnoreCase);
            }
        }
        catch (ArgumentException)
        {
            return false;
        }
    }

    // 最小化されていれば元に戻し、前に出す。前に出せたかは、前にいるウィンドウで確かめる。
    static int Raise(IntPtr hWnd)
    {
        if (IsIconic(hWnd))
        {
            ShowWindow(hWnd, SW_RESTORE);
        }
        SetForegroundWindow(hWnd);
        if (GetForegroundWindow() != hWnd)
        {
            Console.Error.WriteLine("wfocus: could not bring the window to the foreground");
            return 1;
        }
        return 0;
    }
}
