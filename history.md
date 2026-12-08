# 開發對話紀錄

---

## 2026-12-08 - v0.21 修正肥／全的全形問號

### 修正與版號

- 肥／全按 `Shift+/` 會出 `¿`。`Form1.cs` 自 2019-12-15 首次簽入（`3e40647`）就缺少這筆符號對應，虛擬鍵碼 `191` 因此直接轉成 `U+00BF`。
- 補上肥／全的 Shift 符號對應，將 `/` 鍵轉成 `?` 後交給既有全形轉換，輸出 `？`。
- 在 `3waAI/0.21` 更新主程式版號為 `0.21`，組件與檔案版本為 `0.21.0.0`。README 下載區指向已公開的 v0.20 發行檔。

### 驗證紀錄

- 比對實際 EXE 鍵盤回呼送入佇列的文字。修正前重現 `U+00BF`，v0.21 的肥／全 `Shift+/` 輸出 `U+FF1F`，單按 `/` 輸出 `U+FF0F`。肥／半、Ctrl 組合鍵、英／全與 `,,,` 命令追蹤檢查均通過。
- 135 項核心測試與 .NET Framework 4.5.2 Release 建置通過。隔離輸出的 EXE 中，組件與檔案版本皆為 `0.21.0.0`，產品版本為 `0.21`。
- 本機 `bin\Debug\uclliu.exe` 供試打的是較早建置的 `0.20` 修正版。v0.21 在 `artifacts\verify-v0.21\Release\` 驗證。

---

## 2026-11-01 - v0.20 發版前相容性複查與版號整理

### 發版前檢查

- 使用者驗收 YouTube、全形與短版切簡中後，授權檢查剩餘問題、更新版號、打包並建立 GitHub Release。
- 獨立複查發現三項需先修的回歸：一般字表的 `ji,`／`ji.` 被當成 fcitx 前綴而覆寫 `i,`／`i.`；現行 fcitx 字表的含逗號／句點合法字根被過度刪除；英／全轉換 keyup 提早返回，導致 `,,,` 指令緩衝無法累積。

### 修正與版號

- fcitx 舊前綴依平假名／片假名分別辨識；匯入先保留完整字表，再以來源快照修補確定的相容根。JSON 載入保護既有 Unicode 候選，只修補 missing／私用區及舊前綴中間碼，並避免重新載入污染。
- 英／全 keyup 改在追蹤字根指令後才攔截，不再清空每個已轉換鍵的命令緩衝。
- 主程式顯示版本為 `0.20`，AssemblyVersion／FileVersion 為 `0.20.0.0`；README、下載連結、CHANGELOG 與版本測試同步更新，保留歷史版本說明。
- 沿用 `3waAI/0.20` 與現有 `v*` tag 發行流程，不擅自合併 master；封包排除使用者字碼表、設定、個人詞庫與授權未確認的 wav。

### 驗證紀錄

- 七項日文字表相容回歸先觀察 runtime RED，再全部 GREEN；完整核心 suite 通過。
- 官方 fcitx 全表的 30,916 字根與全部候選順序，在轉換與 JSON 載入後均與通用轉換基準一致；測試使用記憶體資料，不把外部表或本機私有字表納入 Git。
- 新增 `tools/Test-KeyboardCommandTracking.ps1`，以 Windows PowerShell 呼叫真 EXE callback，確認英／全被接管的 keyup 仍會累積 `,,,versio` 指令前綴並回傳攔截值；不安裝 hook、不建立 tray、不送鍵或開啟關於視窗。舊 EXE 正確 RED，修正後隔離 Release GREEN；CI 在主程式建置後也會執行此測試。
- v0.20 Release 建置與封包內 EXE 的命令追蹤測試均通過；載入本機字表後，22,779 個字根及候選順序完整保留。
- 本機封包檢查恰含 14 個允許的 runtime／資料／授權檔，ZIP 內 EXE、單檔 EXE 的 SHA-256 與 Release 輸出一致，版本為 `0.20.0.0`／`0.20`；未封入使用者字碼表、設定、詞庫或 wav。

---

## 2026-11-01 - 短版切換簡中時的 FixedSize 排版 crash

### 問題觀察

- 使用者回報 `,,,s` 進入短版後輸入 `,,,c` 會 crash，懷疑缺少「簡」顯示區。
- Windows Application log 的 .NET Runtime 1026 記錄顯示 `ArgumentException`，呼叫鏈為 `TableLayout.AssignRowsAndColumns → Control.SetVisibleCore → run_extra → LowLevelKeyboardProc`。
- 短版正體的 X 按鈕跨佔剩餘欄位；`,,,c` 原本先設定 `btn_simple.Visible = true`，下一行才 `update_UI()`，因此 Visible setter 立即觸發排版時，單列 FixedSize 表格還沒有騰出「簡」的欄位。元件與新版面計算本身均已存在。

### 實作紀錄

- 在既有 `TableLayoutModeTransition` 新增簡繁顯示交易：先暫停 LP layout，再設定顯示狀態並更新版面，最後於 `finally` 恢復排版。
- `,,,c` 與 `,,,t` 均透過同一流程切換；不新增欄位、不修改短版欄位規劃或簡繁轉換規則。
- 與上一輪 Ctrl＋Space／英全修正一併交付；字碼表、個人設定及建置產物仍不納入提交。

### 驗證紀錄

- 新增三組真 WinForms 控制項測試：短版 type／word 四種可見狀態、反覆簡繁切換、長版原有欄位位置。
- 原本的顯示順序先在兩組測試重現相同 FixedSize `ArgumentException`；修正後完整核心測試全部通過。
- 隔離輸出 `artifacts\verify-short-simple-20261101\` 的 .NET Framework 4.5.2 Debug Rebuild 通過；另用 Windows PowerShell 載入該 EXE，在實際 .NET Framework WinForms 下驗證四種文字區組合及簡→繁→簡，全部通過。
- `cmd /c build.bat Debug` 成功，已更新實際 `bin\Debug\uclliu.exe`；僅保留既有未使用欄位及 TSF DLL 已載入的清理 warning。
- 使用者實機驗收短版切換簡中已不會當機，並授權將三項修正一併提交及推送。

### 未驗證邊界

- 自動化測試在未顯示的表格控制項執行；短版切換簡中的全域 hook 操作已由使用者驗收通過，簡中字詞轉換結果未另行逐項回報。

---

## 2026-11-01 - Ctrl＋Space 事件配對與英／全出字修正

### 問題觀察

- 使用者回報在 YouTube 播放器有焦點時，Ctrl＋Space 切換肥／英會連帶暫停影片。原 hook 已攔截符合快捷鍵的 Space keydown，但沒有接管對應 keyup；Ctrl 先放後仍按住 Space 時的 repeat 也可能穿透，持續按住 Ctrl 時則會重複切換。
- 「英／全」原本兩個轉換分支都使用 `ea < 112 && ea > 123` 排除功能鍵，條件永遠不成立，空白、字母、數字與符號因而未轉為全形；舊有 Shift 符號映射也有缺漏。

### 實作紀錄

- `CtrlSpaceShortcutState` 記錄左右 Ctrl 與本次 Space 是否已由切換功能接管；首次按下切換一次，後續 repeat／keyup 都攔截，不依賴 Ctrl 放開順序。未啟用快捷鍵、遊戲模式及排除程式不會開始接管，已接管的 Space 則完成放開配對。
- `FullWidthKeyConverter` 明確映射既有台灣／US 鍵盤可列印 VK：Space 為 U+3000，英文字母遵循 Shift XOR CapsLock，主鍵數字、OEM 符號與小鍵盤分別轉換；不以數值範圍把功能鍵或方向鍵誤當字元。
- 英／全仍沿用 `queue_senddata()` 出字，並攔截已轉換按鍵的原始 keyup，避免殘留的 ASCII 事件送入前景應用程式。Ctrl、Alt、Win 快捷鍵維持原生處理，既有自身 injected output 放行順序不變。
- CapsLock 改讀 toggle bit；Alt／Win 保護只查詢其他已按住修飾鍵的非同步狀態，不使用正在改變狀態的目前按鍵做判斷。

### 驗證紀錄

- Ctrl＋Space 與轉換按鍵配對先確認 7 組回歸測試 runtime 失敗，再補實作使其通過，覆蓋兩種放開順序、repeat、左右 Ctrl、停用／模式切換及一般按鍵放行。
- 全形映射以獨立 runner 確認 stub 時 5 組可列印測試失敗，完成後 6 組全部通過；完整核心測試已整合並通過，涵蓋所有字母 Shift／CapsLock 組合、數字、OEM、小鍵盤與非列印鍵邊界。
- `artifacts\verify-keyboard-20261101\` 的 .NET Framework 4.5.2 Debug Rebuild 成功，僅有既有 `Form1.lParam` 未使用 warning。
- `cmd /c build.bat Debug` 成功，已更新 `bin\Debug\uclliu.exe`；有既有 TSF x64／x86 DLL 已載入而無法清理的 warning，沒有強制關閉其他桌面應用程式。
- 以 reflection 對實際 Debug EXE 的全形映射與 Ctrl 先放開序列做無桌面副作用的 smoke test，並確認 EXE 與 `obj\Debug`、輸出字表與根目錄 `liu.json` 的 SHA-256 分別一致。
- 使用者實機驗收 YouTube 下 Ctrl＋Space 切換及全形出字均正常。

### 未驗證邊界

- 自動化測試驗證狀態機及映射；YouTube 不再暫停與實際英／全出字已由使用者驗收通過。
- 字元映射沿用既有台灣／US 鍵盤語意；沒有新增其他實體鍵盤配置的轉譯或 VK_SEPARATOR 支援。

---

## 2026-10-09 - tray 左鍵選單外點無法關閉

### 問題觀察

- 使用者回報左鍵開啟 system tray 選單後，點其他應用程式或再點 tray icon 都沒有消失，必須執行選單項目才能關閉。
- 右鍵走 `NotifyIcon.ContextMenu` 原生流程；左鍵則直接呼叫 `ContextMenu.Show(this, ...)`，漏掉 Windows tray popup 要求的前景 owner 與結束通知。

### 實作紀錄

- 新增 `TrayMenuPopup`，在顯示前對同一個 owner 呼叫 `SetForegroundWindow`；在 `finally` 中送出 `WM_NULL`，補齊 Windows 原生取消與再次開啟的生命週期。
- `Form1.show_tray_menu_at_cursor()` 使用上述流程；保留既有右鍵、選單重建及子選單，不新增 `Deactivate` 強制關閉或無條件切回舊視窗的行為。

### 驗證紀錄

- 新增兩個核心回歸測試：確認前景 owner → 顯示 → 結束的順序、owner handle 一致，以及選單動作丟出例外時仍會完成結束通知並保留原例外。先確認兩個測試失敗，再補上實作使其通過。
- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 全部通過。
- 隔離輸出 `artifacts\verify-tray-menu\` 的 .NET Framework 4.5.2 Debug Rebuild 通過；`cmd /c build.bat Debug` 同樣成功，已更新實際使用的 `bin\Debug\uclliu.exe`。
- 保留既有 `Form1.lParam` 未使用 warning；實際輸出重建另有已載入的 TSF x64／x86 DLL 無法清理 warning，沒有修改或強制關閉載入 DLL 的其他應用程式。
- 使用者回報「驗收通過，這樣比較方便」，並授權提交及推送此修正。

### 未驗證邊界

- 核心測試驗證 popup 呼叫順序，不會操作真人桌面；tray 選單原問題已由使用者驗收通過。Esc 與子選單操作未另行逐項回報。

---

## 2026-09-20 - fcitx 日文假名字根相容

### 問題觀察

- 對照 Python 版 `D:\mytools\UCL_LIU\uclliu.pyw`，日文假名正確的相容字根是 `a,`，不是 `,a`；逗號對應平假名、句點對應片假名。
- Python 版匯入 `fcitx_boshiamy.txt` 時會移除舊的非 `j` 日文字碼，並把安全的 `ja,` / `ja.` 另建成 `a,` / `a.`。C# 原本的通用 fcitx 轉檔沒有這段處理，重新產生字表後可能保留異體或私用字元。
- 實機截圖顯示 `A,` 已進入 composition、但候選區空白；確認 `bin\Debug\liu.json` 是 2026-05 的 610 KB 舊表，沒有 `a,`／`a.`，而專案根目錄的本機 1.2 MB 表才含正確假名。主專案沒有把該本機字碼表同步至開發輸出。

### 實作紀錄

- `LiuTableConverter` 新增 fcitx 專用轉檔：保留 `j` 開頭正確日文字碼、移除舊碼，並建立去掉 `j` 的相容字根；例如 `ja, → a,`、`jka. → ka.`。
- `LiuJsonTable` 載入既有 `liu.json` 時同樣套用覆蓋，讓舊版已產生的表不必先刪檔重建。
- `uclliu.csproj` 在本機有 `liu.json` 時才將它設為 `Always` 輸出內容；字碼表仍不會納入 Git 或 release，CI 沒有該檔時也不會失敗。
- README / CHANGELOG 補上日文輸入規則與 fcitx 匯入行為。

### 驗證紀錄

- 先新增核心測試，確認舊版缺少 fcitx 日文轉檔 API 而無法建置。
- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過，覆蓋 `a,` / `a.`、`ka,` / `ka.` 與既有錯誤 `liu.json` 載入覆蓋。
- 以隔離輸出 `artifacts\verify-japanese\` 完成 .NET Framework 4.5.2 Debug Rebuild；僅保留既有 `Form1.lParam` 未使用 warning。
- `cmd /c build.bat Debug` 成功，確認 `bin\Debug\liu.json` 的 SHA-256 已與專案根目錄表一致，並可讀出 `a, = あ／ぁ`、`a. = ア／ァ`、`ka, = か`、`ka. = カ`；另有既有 TSF x64 DLL 被其他桌面程序鎖定的清理 warning，未影響輸出同步或建置成功。

### 未驗證邊界

- 尚未以真人桌面目標程式驗收全域 hook 的選字流程；使用時先輸入字根（例如 `a,`），再以既有 Space / 數字選字流程送出。

---

## 2026-09-15 - v0.19 chrome 拖移改由按鈕本體攔截 Click

### 問題觀察

- 使用者實機回報上一輪拖移肥／英、半／全、模式或 X 後放開仍會觸發 Click。
- 上一輪的 suppression 雖會保留到 Click，但仍是在外部 `MouseUp` handler 才設定；按鈕本體可能已在同一輪訊息處理中先送出 Click，因此設定時機仍然太晚。

### 實作紀錄

- 將一次性的抑制旗標移入既有 `ChromeButton`：`OnClick()` 在通知外部 Click handler 前先消費被武裝的拖移 Click。
- `Form1` 只在游標首次越過 4px 拖移門檻時武裝該按鈕；`MouseUp` 不再重新武裝。
- 下一次真實左鍵 `MouseDown` 會清除尚未消費的旗標，純點擊與後續正常點擊維持原行為。

### 驗證紀錄

- 先加入 `ChromeButton.SuppressNextClickFromDrag()` 回歸測試並確認紅燈，因方法尚不存在。
- 核心測試覆蓋：拖移武裝的第一次 Click 不進 handler、下一次 Click 正常進入、未消費旗標會在下一次 pointer down 清除。

### 未驗證邊界

- 尚待使用者以實機再次拖移四個 chrome 按鈕驗收；本輪環境仍沒有可控制的 native app surface。

---

## 2026-09-15 - v0.19 拖移放開仍觸發 chrome Click 修正

### 問題觀察

- 使用者實機回報拖移後放開仍會變動肥／英、半／全或觸發 X。
- 原本 `Form1.suppress_drag_click()` 在 `MouseUp` 後立即以 `BeginInvoke` 清空抑制來源；WinForms 實機事件時序會讓 callback 先於按鈕 Click 執行，因此 Click 看不到抑制狀態。

### 實作紀錄

- `WindowDragGesture.cs` 新增 `ChromeDragClickSuppression`，拖移後保留來源控制項，直到同一控制項的 Click 消費它。
- 下一次左鍵 `MouseDown` 會清掉未被消費的舊狀態，避免沒有產生 Click 的拖移讓下一次正常點擊遭誤吞。
- `Form1` 移除 `BeginInvoke` 清除邏輯，改由共用 suppression lifecycle 處理。

### 驗證紀錄

- 先新增測試並確認紅燈：`ChromeDragClickSuppression` 尚不存在。
- 核心測試覆蓋不同控制項不應消費、原控制項下一個 Click 必須被消費，以及下一次 pointer down 清除舊狀態。

### 未驗證邊界

- 尚待使用者以實機再確認拖肥／半／模式／X 後放開皆不會觸發原 Click。

---

## 2026-09-15 - v0.19 短版 chrome 拖移與注音第 0 候選

### 問題觀察

- 使用者希望短版 `,,,s` 時，肥／英、半／全、短版切換、模式與 X 都可以拖移視窗；拖曳 X 不可誤觸退出。
- `pinyi.txt` 的 `l 凹 ㄠ 坳 柪` 本來就有 `ㄠ`，但 C# `PhoneCodeTable.Parse()` 為避免將注音 token 混入一般漢字候選，會在同列有漢字時濾掉 `ㄠ`；因此不是來源資料遺漏。
- 使用者選擇肥米的規則 A：單一合法注音符號固定排第 0 候選，完整讀音不額外加入原注音字串。

### 實作紀錄

- 新增 `WindowDragGesture`，以 4px 門檻區分純點擊與拖曳，保留原始 pointer offset；拖曳結束後抑制同一 chrome 控制項隨後的 Click。
- `Form1` 將肥／英、半／全、短版切換、正常／遊戲模式與 X 接入共用拖移流程；純點擊仍保留原本切換／退出功能，拖移後才儲存視窗位置。
- `PhoneCodeTable.FindCandidatesByPhoneCode()` 在有效單一注音查詢時先補入該符號，再合併既有漢字候選；解析時原本的注音 token 過濾與完整讀音順序不變。
- 版本資訊更新為 `0.19` / `0.19.0.0`，README、CHANGELOG、GOALS 同步補上行為與驗收方式。

### 驗證紀錄

- 先新增核心測試，確認舊行為紅燈：`ㄠ` 只有兩個漢字候選，且沒有 `WindowDragGesture`；版本測試也先確認期待 `0.19` 時仍顯示 `0.18`。
- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過，包含單一注音第 0 候選、完整讀音不注入、拖移門檻／位移／Click 抑制及既有全部核心測試。
- `cmd /c build.bat Debug artifacts\verify-v019\` 通過，輸出 `artifacts\verify-v019\uclliu.exe`；只有既有 `Form1.lParam` 未使用 warning。
- 隔離 exe metadata：`FileVersion=0.19.0.0`、`ProductVersion=0.19`。

### 未驗證邊界

- 尚未做真人桌面拖移與注音選字驗收；本輪電腦自動化環境沒有可控制的 native app surface，故未假稱 UI 實機通過。

---

## 2026-08-28 - 注音輸入分級置換補回

### 問題觀察

- 使用者指出 Python 版曾針對注音模式做「優先置換」設計：聲母如 `ㄅㄆㄇ`、介音如 `ㄧㄨㄩ`、韻母如 `ㄛ` 分層處理，同層重打不是追加，而是置換。
- 對照 `D:\mytools\UCL_LIU\python3\uclliu.pyw` 後確認，Python 版 issue 166 區塊會將聲母固定在最前、介音放在韻母前，並對同層符號做替換。
- C# 版 `handle_phone_key()` 只做長度與聲調結尾防呆，其他注音鍵直接 append，因此會出現 `ㄅㄆㄇ...`、`ㄨㄩ`、`ㄛㄜ` 這類連續追加。

### 實作紀錄

- 新增 `PhoneInputComposer` 與 `PhoneInputComposeResult`，集中處理注音字串分級規則。
- `handle_phone_key()` 改用 `PhoneInputComposer.Apply()` 更新 `play_ucl_label`，同層重打時置換，介音晚補時插到第一個韻母前。
- 有效注音變更時同步清掉既有候選頁狀態，避免沿用上一個注音查詢結果。
- `build.bat` 關閉執行中 `uclliu.exe` 時改用 `ping` 等待，避免非互動 shell 的 `timeout` input redirection 錯誤；若權限不足無法關閉，會提早停止並提示關閉 tray 程式或用管理員重跑。
- README / CHANGELOG / GOALS 補上注音分級置換行為。

### 驗證紀錄

- 先新增核心測試並確認紅燈：缺少 `PhoneInputComposer` / `PhoneInputComposeResult`。
- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過，新增覆蓋聲母、介音、韻母同層置換、前層插入與重複/聲調結尾拒絕。
- `cmd /c build.bat` 在目前環境提早停止，因已執行的 `uclliu.exe (21620)` 權限較高，`taskkill /f /pid 21620 /t` 回報 `Access is denied`；這次驗證了新提示路徑。
- 改用隔離輸出 `artifacts\verify-Debug\` 執行 MSBuild Debug rebuild 通過，僅保留既有 `Form1.lParam` 未使用警告。

### 未驗證邊界

- 尚未做真人 Notepad++ / browser 實機輸入測試；本次先以核心狀態機測試與隔離輸出建置驗證。
- 由於目前 `bin\Debug\uclliu.exe` 被較高權限程序鎖住，尚未覆蓋標準 `bin\Debug\uclliu.exe`。

---

## 2026-08-28 - Notepad++ 非 TSF 卡頓追蹤工項

### 決策紀錄

- 使用者回報 Notepad++ 若不是 TSF 模式，打字似乎會卡頓。
- 目前本機未找到 UCLLIU / Notepad++ crash 或 errorlog；既有檔案型 slow log 已移除，需用 `run_debug.bat` 觀察 console 的 `PERF slow keyboard hook`。
- 已知 Notepad++ auto-completion 可能干擾 Scintilla；目前使用者設定檔曾觀察到 `autoCAction=3`、`triggerFromNbChar=1`。
- `GOALS.md` 新增後續小工項：先比較 TSF / 非 TSF、關閉 Notepad++ auto-completion、關閉固定候選字，再決定是否讓 `notepad++.exe` 自動優先 TSF。

### 未驗證邊界

- 尚未進行真人 Notepad++ 重現測試，也尚未確認關閉 auto-completion 或固定候選字是否改善。

---

## 2026-07-21 - build.bat 回到 bin Debug 輸出

### 實作紀錄

- 依使用者偏好，`build.bat` 未指定輸出目錄時改回 `bin\%CONFIGURATION%\`，預設等同 `build.bat Debug bin\Debug\`。
- `build.bat` 在 MSBuild 前會偵測 `uclliu.exe`，先嘗試正常關閉；若 1 秒後仍存在，再用 `taskkill /f` 強制關閉，避免 `bin\Debug\uclliu.exe` 鎖住輸出檔。
- `run_debug.bat` 改回相對啟動 `bin\Debug\uclliu.exe --debug`。
- README / CHANGELOG 同步移除 `artifacts\build-Debug` 作為預設 build 位置的說明。

### 驗證紀錄

- `cmd /c build.bat` 通過，輸出 `bin\Debug\uclliu.exe`。
- 保留既有 `Form1.lParam` 未使用 warning；`bin\Debug\tsf_bridge\x64\x86` DLL 仍可能被瀏覽器、Explorer、Teams、波斯菊等已載入 TSF 的程序鎖住，但不影響本次主程式 exe 建置。

---

## 2026-07-21 - v0.17 固定候選字補併

### 實作紀錄

- 對照 `C:\Users\johnho\Desktop\新增資料夾`，確認家裡版有 `SmartCandidate*`、`candidate.txt` 與 `,,,game` / `,,,normal`，但缺少目前 master 的 `build.bat`、`run_debug.bat`、`--debug` 與 PTT/BBS `Shift+Insert` 修正，因此只補併固定候選字相關變更。
- 新增 `SmartCandidateTable.cs`、`SmartCandidateSession.cs`、`SmartCandidateMemory.cs`，並將 `candidate.txt` 納入主專案輸出與核心測試專案。
- v0.17 先採固定表策略：只讀 `candidate.txt`，不讀寫個人學習記憶、不自動下載；`SmartCandidateMemory` 保持靜態 stub。
- 右下角選單新增 `12. 候選字相關`，缺少資料時開啟專案 GitHub；有資料時可切換候選總開關與連續出字。
- 候選操作對齊家裡版需求：`Shift+1`～`Shift+5` 選字、`Shift+Space` 在有下一頁時翻頁，Esc / Enter / 新字根等情境會結束候選上下文。
- 將 `,,,lock` / `,,,unlock` 改名為 `,,,game` / `,,,normal`，避免 `,,,l` 先於 `,,,lock` 觸發。
- 補上 `THIRD_PARTY_CANDIDATE_DATA.md` 與 `LICENSES/LGPL-2.1-or-later.txt`；`candidate.txt` SHA-256 為 `98DAB302D1CAA1504EA7240161C6F8BB5A7C97CB93B8C4314CD935CF77C77765`。
- `tools/package-release.ps1` 改為封入 `candidate.txt`、候選資料聲明與 LGPL 授權全文；單檔 `uclliu.exe` 仍不含資料檔。
- README 與 CHANGELOG 補上固定候選字、候選資料授權、`,,,game` / `,,,normal` 與 v0.17 打包內容。

### 驗證紀錄

- 先新增核心測試確認紅燈：`SmartCandidateTable`、`SmartCandidateSession`、`SmartCandidateMemory`、`SmartCandidateKeyRules` 與 `CandidateMenuModel` 尚不存在。
- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過，涵蓋候選表解析、重複過濾、分頁、按鍵規則、tray menu 與既有 PTT/BBS 測試。
- `cmd /c build.bat` 通過，輸出 `artifacts\build-Debug\uclliu.exe`；保留既有 `Form1.lParam` 未使用警告，並確認 `artifacts\build-Debug\candidate.txt` 已複製。
- `candidate.txt` 與 `artifacts\build-Debug\candidate.txt` SHA-256 皆為 `98DAB302D1CAA1504EA7240161C6F8BB5A7C97CB93B8C4314CD935CF77C77765`。
- `cmd /c build.bat Release bin\Release\` 通過，輸出 `bin\Release\uclliu.exe`；保留同一個既有 warning。
- `tools\package-release.ps1 -Version v0.17 -Configuration Release -OutputDirectory .\artifacts\package-smoke` 通過；zip 內容包含 `candidate.txt`、`THIRD_PARTY_CANDIDATE_DATA.md`、`LICENSES/LGPL-2.1-or-later.txt`、`pinyi.txt`、`tsf_bridge`、README 與 LICENSE。

---

## 2026-07-21 - v0.17 版號與 release meta

### 實作紀錄

- `UclLiuAppInfo.Version` 更新為 `0.17`，關於視窗與 `,,,VERSION` 會顯示新版本。
- `AssemblyVersion`、`AssemblyFileVersion` 更新為 `0.17.0.0`，`AssemblyInformationalVersion` 繼續共用 `UclLiuAppInfo.Version`。
- README 發行下載、打包/tag 範例與 CHANGELOG 更新為 v0.17，記錄 PTT/BBS `Shift+Insert` 與 build/debug 腳本。
- `uclliu.csproj` 的 ClickOnce `ApplicationVersion=1.0.0.*` 是舊專案 metadata；該檔目前另有 Visual Studio 自動改動，這次 release 不納入。

### 驗證紀錄

- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。
- `cmd /c build.bat` 通過，輸出 `artifacts\build-Debug\uclliu.exe`；保留既有 `Form1.lParam` 未使用警告。
- 檢查 `artifacts\build-Debug\uclliu.exe` version meta：`FileVersion=0.17.0.0`、`ProductVersion=0.17`、`Comments=Authors: FeatherMountain (https://3wa.tw), Benson9954029`。

---

## 2026-07-21 - 新增 --debug 啟動參數

### 實作紀錄

- 新增 `UclLiuCommandLine.IsDebugMode()`，命令列包含 `--debug` 時啟用既有 `is_DEBUG_mode`。
- `Form1` 啟動時偵測 `--debug`，呼叫既有 `AllocConsole()` 並讓 `debug_print` 可輸出到 console。
- 新增 `run_debug.bat`，使用相對路徑啟動 `artifacts\build-Debug\uclliu.exe --debug`。
- README 補上 `run_debug.bat` 與 `artifacts\build-Debug\uclliu.exe --debug` 用法。
- CHANGELOG 補上本輪 build/debug/PTT-BBS 相容更新。

### 驗證紀錄

- 先新增核心測試確認紅燈：`UclLiuCommandLine` 尚不存在。
- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。
- `cmd /c build.bat` 第一次遇到 `obj\Debug\uclliu.exe.manifest` 暫時鎖定，重跑通過並輸出 `artifacts\build-Debug\uclliu.exe`；保留既有 `Form1.lParam` 未使用警告。

---

## 2026-07-21 - BBS/PTT 瀏覽器標題強制貼上

### 問題觀察

- 使用者回報不走 TSF 時，在 bbs 裡打字無法成功出字。
- 對照 `D:\mytools\UCL_LIU\uclliu.pyw`，Python 版對 PTT / term.ptt.cc 視窗是強制 paste，不是 Big5；Big5 仍只在 `f_big5_arr` / `BIG5` 模式。
- C# 版已有 `批踢踢實業坊`、`term.ptt.cc`、`ws.ptt.cc` 標題規則，但 `BBS - Google Chrome` / `bbs - Brave` 類標題沒有命中，會落回 Unicode `SendInput`。
- 再次對照 Python 版 `send_data`：PTT / `ws.ptt.cc` 標題命中 `f_arr` paste 分支，該分支先放 Unicode clipboard；除 `oxygennotincluded.exe` / `iedit_.exe` 例外走 `^v` 外，一般 paste 使用 `+{INSERT}`。
- Python 版 `f_arr = list(set(f_arr))` 會讓 PTT 命中時的 `k` 順序不穩，C# 版改採明確規則：PTT / BBS 一律 `PasteShiftInsert`。

### 實作紀錄

- `TextOutputRouter` 的 PTT 視窗判斷補上 title 包含 `bbs`。
- 依使用者確認，PTT / BBS 瀏覽器標題命中後應走 `PasteShiftInsert`，不是 `PasteCtrlV`。
- README 內建相容規則補上 `bbs` 標題。

### 驗證紀錄

- 先新增核心測試確認紅燈：`BBS - Google Chrome` 原本未命中 PTT 規則而得到 `UnicodeSendInput`。
- 再將 PTT / BBS 測試改為期待 `PasteShiftInsert`，確認原 `PasteCtrlV` 行為紅燈。
- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。
- `cmd /c build.bat` 通過，輸出 `artifacts\build-Debug\uclliu.exe`；保留既有 `Form1.lParam` 未使用警告。

---

## 2026-07-21 - 新增主程式 build.bat

### 實作紀錄

- 新增 `build.bat`，自動尋找 Visual Studio 2026 / 2022 / 2019 或 Build Tools 的 MSBuild。
- `build.bat` 預設執行 `uclliu.csproj` Debug rebuild 並輸出到 `artifacts\build-Debug\`，也支援 `build.bat Release` 與第二參數自訂輸出目錄。
- 修正第二參數自動補尾端反斜線的 batch substring 判斷；未帶輸出目錄時原寫法會讓 `cmd.exe` 直接回報「命令語法不正確」。
- 未指定第二參數時改用 `artifacts\build-<Configuration>\`，避免目前執行中的 `bin\Debug\uclliu.exe` 鎖住預設 build。
- README build 小節改用 `build.bat`，專案檔案表補上此腳本。

### 驗證紀錄

- 實作前執行 `cmd /c build.bat Debug` 確認紅燈：`build.bat` 尚不存在。
- 初次執行 `cmd /c build.bat Debug` 可找到 MSBuild 並開始編譯，但 `bin\Debug\uclliu.exe` 正被執行中的肥米鎖住，輸出覆蓋失敗。
- `OutDir` 參數一開始使用 `/p:OutDir="artifacts\debug-run\"`，尾端反斜線讓 MSBuild 把後續 `/nr:false /m` 誤吃進路徑；改成不包引號的 `/p:OutDir=...`。
- `cmd /c build.bat Debug artifacts\debug-run\` 通過，輸出 `artifacts\debug-run\uclliu.exe`；保留既有 `Form1.lParam` 未使用警告。
- `cmd /c build.bat Release artifacts\release-run\` 通過，輸出 `artifacts\release-run\uclliu.exe`；保留既有 `Form1.lParam` 未使用警告。
- 使用者回報直接執行 `build.bat` 會顯示「命令語法不正確」；重現後改用 delayed expansion 判斷輸出目錄尾端字元。
- `cmd /c build.bat` 通過，輸出 `artifacts\build-Debug\uclliu.exe`；保留既有 `Form1.lParam` 未使用警告。
- `cmd /c build.bat Release` 通過，輸出 `artifacts\build-Release\uclliu.exe`；保留既有 `Form1.lParam` 未使用警告。

---

## 2026-07-07 - v0.16 版號與 Benson9954029 作者名單

### 實作紀錄

- `UclLiuAppInfo.Version`、`AssemblyVersion`、`AssemblyFileVersion` 更新為 `0.16` / `0.16.0.0`。
- 「關於肥米輸入法」、exe 說明註解、README 作者名單補上 Benson9954029。
- README 發行資訊、打包/tag 範例與 CHANGELOG 新增 v0.16，記錄 Benson9954029 協助修正的大 bug。

### 驗證紀錄

- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。

---

## 2026-06-04 - Shift+Space 半全形切換修正

### 問題觀察

- 使用者回報 C# 版肥米 `Shift+Space` 切換半形 / 全形好像沒有成功。
- 檢查 `UCLLIU.ini` 與 `bin\Debug\UCLLIU.ini` 後確認 `ENABLE_HALF_FULL=1`，不是設定被關閉。
- `Form1.LowLevelKeyboardProc` 既有分支有進入 `Shift+Space` 判斷，但切換動作是透過 `btn_HALF.PerformClick()` 間接觸發。

### 根因判斷

- 全域 keyboard hook 熱路徑不應依賴 UI button click 事件作為核心狀態切換入口；控制項焦點、可選狀態或訊息時機不穩時，快捷鍵可能沒有可靠落到 `toggle_hf()`。
- `Shift+Space` 切完半全形後若清掉 `flag_is_shift_down`，使用者按住 Shift 不放再連按 Space 時，後續 Space 就不會再進半全形切換分支。
- 半全形切換本身已集中在 `uclliu.toggle_hf()`，快捷鍵應直接呼叫這個邏輯。

### 實作紀錄

- 新增 `HalfFullShortcutRules.EvaluateShiftSpace()`，固定 `ENABLE_HALF_FULL`、Shift 狀態與切換後是否保留 Shift 的快捷鍵決策。
- `Form1` 的 `Shift+Space` 分支改為直接呼叫 `ucl.toggle_hf()`，不再透過 `btn_HALF.PerformClick()`。
- 半全形切換後保留 `flag_is_shift_down`，讓按住 Shift 連按 Space 可以連續切換半/全；Shift keyup 仍會正常清掉狀態。
- 保留注音候選情境下 `Shift+Space` 優先換頁的既有行為。

### 驗證紀錄

- 先新增核心測試並確認紅燈：缺少 `HalfFullShortcutRules`。
- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。
- 一般 `bin\Debug` rebuild 因 `tsf_bridge\UclTsfBridge.dll` 正被 Codex、瀏覽器、Explorer、Notepad++ 等程序載入而無法覆蓋 DLL；改用 `artifacts\debug-run` 臨時輸出目錄建置通過。
- 已啟動 `artifacts\debug-run\uclliu.exe` 供實機測試。

---

## 2026-05-28 - 0.14 管理員重啟與 TSF 啟用導引

### 問題觀察

- Python 版在非系統管理員權限時，右下角選單會提供「以系統管理員身分執行肥米」；C# 版雖已有 TSF Bridge 狀態與註冊選單，但缺少同等的重啟導引。
- C# 版原本選 `TSF出字模式` 會直接把 `DEFAULT_OUTPUT_TYPE` 切成 `TSF`，沒有先檢查 DLL、註冊狀態與目前權限。

### 實作紀錄

- 新增 `TsfBridgeActivationPolicy`，集中判斷 TSF 是否可啟用：缺 DLL、非管理員、未註冊、可使用。
- 新增 `ElevatedRestartRequestBuilder`，固定 `runas` 重啟參數與命令列 quoting。
- 右下角主選單在非管理員時顯示「★以系統管理員身分重新啟動肥米」。
- `TSF出字模式`、註冊與解除註冊流程在非管理員或未註冊時會提示下一步，不再默默切換。
- 版本資訊、README 與 CHANGELOG 更新為 v0.14。

### 驗證紀錄

- 先新增核心測試並確認紅燈：缺少管理員重啟選單文字、TSF 啟用決策與重啟參數 builder。
- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。
- 依使用者偏好先停止正在執行的 `uclliu.exe`，再用 Visual Studio 18 MSBuild 重建 Debug 通過；保留既有 `Form1.lParam` 未使用警告，另有 Edge WebView2 鎖住 Debug 輸出中的 `tsf_bridge\x64\UclTsfBridge.dll` clean 警告。
- 重建後已重新啟動 `bin\Debug\uclliu.exe`。

---

## 2026-05-28 - 忽略本機字碼表輸出檔

### 決策紀錄

- `liu.cin` / `liu.json` 屬於本機產生或使用者自備的字碼表輸出，不應隨一般功能修正一起進入版本庫。
- `.gitignore` 新增 `/liu.cin` 與 `/liu.json`，保留原始資料表與程式碼變更的 commit 邊界。

---

## 2026-05-28 - C# 注音查詢保留單獨注音符號候選

### 問題觀察

- 使用者回報 Python 版輸入 `';a` 後按空白，會出現 `ㄇ` 候選；C# 版只顯示輸入區 `ㄇ`，候選區沒有反應。
- 重新追 Python 流程後確認：空白不是追加聲調碼，而是觸發目前注音 `ㄇ` 的查詢。
- C# 版 `PhoneCodeTable.Parse()` 原本會過濾所有注音符號 token。`pinyi.txt` 的 `a ㄇ` 這類只有注音符號本身的列，會因此變成沒有候選。

### 實作紀錄

- `PhoneCodeTable.Parse()` 改為：同列有真正漢字候選時，仍過濾注音標籤；若整列只有注音符號候選，保留該注音符號。
- 測試補上 `a ㄇ` 應可由 `FindCandidatesByPhoneCode("ㄇ")` 查到，同時保留 `u ㄧ 一 壹 衣` 不把 `ㄧ` 混入候選。

### 驗證紀錄

- 先新增核心測試並確認紅燈：`FindCandidatesByPhoneCode("ㄇ")` 預期 1 個候選但得到 0。
- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。

---

## 2026-05-28 - C# 注音候選空白出字與 Shift+Space 換頁

### 問題觀察

- 對照 Python 版後確認，注音查詢 `';zo6` 顯示候選後，空白應出第一候選，`Shift+Space` 應在有下一頁時先換頁。
- C# 版原本在 `Form1` 前段先把空白交給 `handle_phone_key(" ")`，導致已有候選時仍被當成一聲輸入處理，沒有走外層空白出字分支。
- C# 版 `Shift+Space` 分支只做半全形切換，沒有先檢查注音候選是否有下一頁；而且注音查詢只保存當頁候選，無法翻到下一頁。

### 實作紀錄

- 新增 `PhoneCandidateKeyRules`，固定注音候選空白與 `Shift+Space` 的鍵盤決策。
- `handle_phone_key(" ")` 在注音候選已出現時回傳 `false`，讓既有外層空白分支送出第一候選並清掉注音狀態。
- 注音查詢保存完整候選清單 `phone_candidate_page_source`，新增 `try_page_next_phone_candidates()` 供 `Shift+Space` 翻到下一頁。
- `Form1` 的 `Shift+Space` 分支在切半全形前先處理注音候選換頁；成功換頁時保留 Shift 狀態，方便連續按空白翻頁。

### 驗證紀錄

- 先新增核心測試並確認紅燈：缺少 `PhoneCandidateKeyRules`。
- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。
- `MSBuild.exe uclliu.sln /t:Rebuild /p:Configuration=Debug /p:Platform="Any CPU"` 不在 PATH；改用 Visual Studio 2022 MSBuild 絕對路徑搭配臨時 `OutDir` 建置通過，僅保留既有 `Form1.lParam` 未使用警告。

---

## 2026-05-28 - 同音 / 注音查詢候選鍵盤行為對照

### 研究紀錄

- 對照 Python 版 `D:\GD\UCL_LIU\uclliu.pyw` 與 C# 版 `Form1.cs` / `uclliu.cs`。
- Python 同音查詢 `'<root>`：空白先進入同音候選，後續空白會呼叫 `use_pinyi()` 換同音候選頁；數字鍵可選候選；`v/r/s/f` 不是同音候選選字鍵；`Shift+Space` 分頁分支依賴 `ucl_find_data_orin_arr`，同音查詢未更新此來源，不能視為可靠支援。
- Python 注音查詢 `';zo6`：數字鍵可選候選；空白在已有候選時會出第一候選，在未出候選時作為一聲查詢；`v/r/s/f` 是注音鍵或被候選狀態吞掉，不是候選選字鍵；`Shift+Space` 透過 `ucl_find_data_orin_arr` 換頁。
- C# 目前同音查詢大致保留空白換頁與數字選字，但缺少 `Shift+Space` 換頁分支，`v/r/s/f` 仍會走一般字根後綴而不是同音候選選字。
- C# 目前注音查詢數字鍵可選候選，但空白先被 `handle_phone_key(" ")` 吃掉，已有候選時不會出第一候選；`Shift+Space` 只切半全形，沒有候選換頁；`v/r/s/f` 不支援候選選字。

### 後續判斷

- 若要對齊 Python，優先補 C# 注音候選的空白出第一候選與 `Shift+Space` 換頁。
- 同音查詢的 `Shift+Space` 與 `v/r/s/f` 若要支援，會比 Python 版多一步規格決策，不能直接說是既有 Python 行為。

---

## 2026-05-27 - 短版 chrome 文字垂直置中

### 問題觀察

- 使用者回報短版 `肥`、`半`、`X` 看起來偏低，長版反而比較舒服。

### 根因判斷

- 短版把 `肥` / `半` 放大到 20pt 並塞進 40x40 flat button，WinForms/Button 對中文字型 fallback 的 baseline 會讓實際黑色像素中心偏下。
- 實測 `DrawToBitmap` 後，`肥` / `半` 在 0 padding 時文字中心約低 2.5px，`X` 約低 1.5px。

### 實作紀錄

- 新增 `ChromeButtonTextAlignment`，集中管理短版 chrome 的文字 padding。
- 短版 `肥` / `半` 使用 bottom padding 5px，`X` 使用 bottom padding 2px；長版維持 `Padding.Empty`。
- 新增測試固定短版 chrome padding 規則，避免後續字級調整時回退。

### 驗證紀錄

- 先新增測試確認缺少 helper 時紅燈。
- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。

---

## 2026-05-27 - 短版切回長版崩潰修正

### 問題觀察

- 使用者回報按 `,,,l` 會直接 crash。
- Windows Event Log 顯示例外為 `System.ArgumentException`，堆疊落在 `System.Windows.Forms.TableLayout`，呼叫端是 `uclliu.run_long()`。

### 根因判斷

- 短版模式會把 `X` 按鈕往前打包並跨多欄，例如空短版時 `X` 會在第 2 欄跨到第 6 欄。
- `run_long()` 原本先把 `btn_gamemode.Visible = true`，但此時 `X` 還沒有收回第 6 欄，`GrowStyle.FixedSize` 的 `TableLayoutPanel` 會判定格子重疊而拋出例外。

### 實作紀錄

- 新增 `TableLayoutModeTransition.RestoreLongModeColumns()`，切回長版時先把 `X` 的 span 收回 1，再移回第 6 欄，接著復原 type/word/simple/gamemode 欄位。
- `run_long()` 不再提前顯示 gamemode，改由 `update_UI()` 在欄位復原後顯示長版控制項。
- 新增 WinForms TableLayout 測試，先重現短版跨欄狀態下直接顯示 gamemode 會丟 `ArgumentException`，再驗證安全復原流程。

### 驗證紀錄

- 先執行測試確認缺少 transition helper 時紅燈。
- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。

---

## 2026-05-27 - 短版模式 chrome 字級微調

### 問題觀察

- 使用者回報短版最左側 `肥` 的寬高感覺偏小。

### 根因判斷

- Python 版 `肥` / `半` 使用較大的 `GUI_FONT_22` 搭配 40x40 按鈕；C# 版短版仍使用 `GUI_FONT_16`，視覺上會顯得 chrome 偏小。
- C# WinForms Button 內部可用空間比純文字框小，實測 22pt 在目前 fallback 字型下偏擠，因此採用 20pt 作為 C# 視覺等價值。

### 實作紀錄

- 短版 `肥` / `半` 改用 `GUI_FONT_20`，長版仍維持 `GUI_FONT_16`。
- 短版 `X` 改用 Python 版比例較接近的 `GUI_FONT_14`，簡繁按鈕短版維持 `GUI_FONT_16`。

### 驗證紀錄

- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。
- `MSBuild.exe uclliu.sln /t:Rebuild /p:Configuration=Debug /p:Platform="Any CPU"` 通過。
- 實機截圖確認短版 `肥 半 X` chrome 比例較飽滿。

---

## 2026-05-27 - 短版模式候選寬度與字型量測修正

### 問題觀察

- 使用者回報短版模式輸入三碼時只顯示兩碼，候選字欄在短版下看不清楚。
- 對照 Python 版截圖，短版應能清楚顯示 `ucl 0肥`、`pns 0你 1條` 等狀態。

### 根因判斷

- C# 版短版候選欄沿用 Python GTK 的每字寬估算，`0肥` 只配置 24px，但 WinForms 實測 `roman` 18 bold 約需 39px。
- `new Font("roman", ...)` 在目前 Windows 環境實際落到 `Microsoft Sans Serif`，與 Python/Pango 的 fallback 字型鏈不同，不能只靠字數估寬。

### 實作紀錄

- 短版欄寬改為取「Python 估算寬」與「`TextRenderer.MeasureText` 實測寬 + padding」兩者較大值。
- 短版 type/word label 改為置中顯示，長版仍維持靠左。
- 新增測試覆蓋 `ucl`、`WWW`、`0肥`、`0你 1條` 等短版寬度案例。

### 驗證紀錄

- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。
- `MSBuild.exe uclliu.sln /t:Rebuild /p:Configuration=Debug /p:Platform="Any CPU"` 通過。
- 量測 probe 確認 `ucl 0肥`、`pns 0你 1條` 可完整顯示，空短版仍維持 `肥 半 X`。

---

## 2026-05-27 - 短版模式間距壓縮

### 問題觀察

- 使用者截圖顯示短版模式在 `肥 半 ㄥ 0 X` 狀態下，`0` 與 `X` 之間仍有多條空白分隔線，整體間距鬆散。

### 根因判斷

- C# 版短版仍沿用 7 欄 `TableLayoutPanel`，simple/gamemode 等隱藏欄雖然寬度設為 0，但 `CellBorderStyle.Inset` 仍會畫出零寬欄位的格線。
- `ColumnSpan` 可以縮短總寬，但無法可靠消掉 TableLayout 的內部格線殘影。

### 實作紀錄

- 新增短版 packed layout plan，讓 type、word、簡繁與 X 依可見順序往前打包，避免 X 固定卡在第 6 欄。
- 短版改由控制項自己的 1px border 顯示框線，`TableLayoutPanel` 不再畫格線；長版仍維持原本 Inset 格線。
- 加入測試覆蓋短版 hidden column 不再插在候選與 X 中間。

### 驗證紀錄

- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。
- `MSBuild.exe uclliu.sln /t:Rebuild /p:Configuration=Debug /p:Platform="Any CPU"` 通過。
- 實機截圖確認空短版狀態已壓成 `肥 半 X`，不再殘留尾端 hidden column 格線。

---

## 2026-05-27 - 短版模式提示殘留與 layout 熱路徑修正

### 問題觀察

- 使用者截圖顯示短版模式出字後出現 `0覺,音:ㄐㄩㄝˊ或...`，代表舊候選 label 被拿來組合注音提示。
- 使用者回報打字時 CPU loading 仍偏高，短版 UI 更新卡卡。

### 根因判斷

- `show_phone_to_label()` 直接讀取 `f.word_label.Text`，但 C# 版已把 UI label 更新延後到 `BeginInvoke`，因此可能讀到上一輪候選字文字。
- 短版 label 文字更新即使欄寬與顯示狀態沒有變化，仍會進入 TableLayout 重排，對高頻打字路徑不划算。

### 實作紀錄

- 新增 `OutputHintComposer`，出字提示改用邏輯狀態組合「簡根」與「音」，不再讀 UI label 文字。
- `prepare_senddata_text()` 與短/長版切換時重置提示 composer，避免跨次出字殘留。
- 新增 `ShortModeColumnState` 與 layout diff 判斷；短版只有欄寬或可見狀態真的改變時才 `SuspendLayout` / `ResumeLayout`。

### 驗證紀錄

- 新增測試覆蓋「注音提示不能吃到舊候選 label」與「短版同欄寬更新不要求 layout」。
- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。

---

## 2026-05-27 - 短版模式 UI 修整

### 問題觀察

- 使用者回報 `,,,s` 短版模式在重新計算縮放空間後顯示異常，loading 很重，打字候選與已輸入字根展開得不自然。
- 對照 Python 版後發現短版模式會把空的 type/word label 隱藏，並用較緊湊的寬度比例：type label 約 18px/字、簡根提示約 15px/字、候選列表約 12px/字，有分頁時約 13px/字。

### 根因判斷

- C# 版 `,,,s` 先排入非同步 label 清空，接著同步 `update_UI()`，短版欄寬可能拿到舊的 `,,,s` 或候選文字來重算。
- `type_label` 與 `word_label` 各自 `BeginInvoke` 更新，每次都呼叫 `update_short_mode_columns()`，等於一鍵可能重排兩次 TableLayout。
- 短版欄寬原本統一用 28px/字，遠寬於 Python 版，造成候選與簡根提示被展得很開。

### 實作紀錄

- 新增 `ShortModeLabelLayout` / `ShortModeWordLayoutKind`，將短版 type、候選、簡根提示寬度規則集中到 `UiLayoutCalculator`。
- 新增 `UiLabelUpdateBatcher`，同一輪 type/word label 更新合併成一次 UI flush，避免每鍵重複 layout。
- `run_short()` / `run_long()` 切換時先同步清空 label 狀態，再做 layout，避免使用舊文字重算短版寬度。
- 短版空 label 會收成 0 寬並隱藏；label `AutoSize` 關閉，改由 TableLayout 欄寬控制。

### 驗證紀錄

- 先新增短版 layout 與 UI label batcher 核心測試並確認紅燈。
- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。

---

## 2026-05-27 - 瀏覽器輸入崩潰修正

### 問題觀察

- 使用者回報在瀏覽器標題/輸入框打字時，一頓一頓後肥米當掉。
- `UCLLIU_performance.log` 顯示 Brave 期間有 slow keyboard hook 紀錄。
- Windows Event Log 顯示根因是 `System.FormatException`，發生在 `Form1.LowLevelKeyboardProc()`。

### 根因判斷

- 候選字存在時，舊程式用 `Convert.ToInt32(Convert.ToString((char)ea))` 把 virtual-key code 轉候選索引。
- 上排數字鍵可碰巧轉成 `"0"`~`"9"`，但 numpad 數字鍵 virtual-key code 96~105 轉成字元會變成非數字，例如 `98 -> 'b'`，因此拋出 `FormatException`。
- 例外發生在 low-level keyboard hook callback 內，未被局部處理時會造成 WinForms 程式崩潰。

### 實作紀錄

- 新增 `KeyboardCandidateSelection.TryGetCandidateIndex()`，只接受上排 `0-9` 與 numpad `0-9`。
- `Form1.LowLevelKeyboardProc()` 候選快選改用該 helper，不再直接對 virtual-key char 做 `Convert.ToInt32()`。
- 新增核心測試覆蓋上排數字、numpad 數字與非數字 virtual-key。

### 驗證紀錄

- 先新增核心測試並確認紅燈：缺少 `KeyboardCandidateSelection`。
- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。
- `MSBuild.exe uclliu.sln /t:Rebuild /p:Configuration=Debug /p:Platform="Any CPU"` 通過；`tsf_bridge\x64\UclTsfBridge.dll` 因目前 TSF 已被 Brave/Notepad++ 等程序載入而鎖住，未覆蓋該 DLL，但主程式 `uclliu.exe` 已更新。

---

## 2026-05-27 - v0.12 版號與主線整理

### 任務目標

1. TSF Bridge 實機確認穩定後，將 C# 版版本升到 v0.12。
2. 更新 README/CHANGELOG 反映 v0.12 與 Notepad++ 自動完成實測結果。
3. 合回主線並推送。

### 實作紀錄

- `UclLiuAppInfo.Version`、`AssemblyVersion`、`AssemblyFileVersion` 更新為 `0.12`。
- README 成熟度評分與發行資訊更新到 v0.12。
- CHANGELOG 將本輪 TSF Bridge 外掛 fallback 整理為 v0.12。
- 產出 `RELEASE/0.12/uclliu.exe` 與包含 `tsf_bridge` 外掛的 `RELEASE/0.12/uclliu.zip`。
- README 補上 v0.12 Microsoft WDSI 病毒碼掃描提交連結。

### 驗證紀錄

- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。
- `MSBuild.exe uclliu.sln /t:Rebuild /p:Configuration=Debug /p:Platform="Any CPU"` 通過，僅保留既有 `Form1.lParam` 未使用警告。

---

## 2026-05-27 - TSF Bridge 外掛式 fallback 移植

### 任務目標

1. 參考 Python 版 TSF Bridge，但 C# 版先採外掛式 fallback，不把 TSF 打進預設核心出字流程。
2. 補右下角 TSF Bridge 狀態檢查、註冊、解除註冊與管理員權限導引。
3. 讓 C# 版可自行攜帶 TSF Bridge DLL 與腳本，build 後複製到 `bin\Debug\tsf_bridge`。

### 實作紀錄

- 新增 `TsfBridge.cs`，集中處理 `tsf_bridge` assets 定位、CLSID 註冊狀態、UAC 腳本啟動、named pipe protocol 與 `commit_text` fallback。
- 新增手動 `TSF出字模式`；只有使用者切到 TSF 模式時才嘗試 pipe，失敗後退回 Unicode `SendInput`。
- 右下角選單新增「TSF Bridge 管理」，可檢查狀態、註冊、解除註冊、解除 DLL 封鎖與開啟 Windows 輸入法設定。
- 加入 Python 版 `UclTsfBridge.dll`、x64/x86 DLL 與註冊/解除註冊腳本，作為 C# 版可選外掛。
- README/CHANGELOG/GOALS 更新目前狀態：主程式仍無 NuGet 與 DLL 合併，TSF Bridge 是選配外掛 DLL。

### 驗證紀錄

- 先新增 TSF Bridge assets、tray text、router、protocol 與 pipe fallback 核心測試並確認紅燈。
- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。
- `MSBuild.exe uclliu.sln /t:Rebuild /p:Configuration=Debug /p:Platform="Any CPU"` 第一次因既有 `uclliu.exe` 鎖住輸出檔失敗；停止執行中的肥米後重跑通過，僅保留既有 `Form1.lParam` 未使用警告。

---

## 2026-05-27 - Notepad++ hook 內同步送字實驗撤回

### 任務目標

1. 撤回 `573f35f fix: send notepad++ output synchronously`。
2. 保留目前實機確認的穩定結論：Notepad++ 自動完成會干擾 Scintilla，關閉後可正常打字。

### 根因判斷

- Notepad++ `DEFAULT` 模式改成 hook 內同步送字後，仍無法解決自動完成 popup 造成的出字問題。
- 因此問題不只是 C# 版延後送字時序，而是 Notepad++ 自動完成 popup 本身會攔截或改變 Scintilla 的輸入流程。

### 實作紀錄

- 使用 `git revert` 撤回 Notepad++ 同步送字策略與相關測試/文件。
- C# 版維持逐字 Unicode `SendInput`，Notepad++ 不走剪貼簿、不走 `WM_CHAR` 預設。
- README 保留 Notepad++ 自動完成相容註記。

---

## 2026-05-27 - Notepad++ 改試 Python-style 逐字 SendInput

### 任務目標

1. 回應實機測試：Notepad++ 走 `WM_CHAR` 後仍無法穩定出字。
2. 先不混入 TSF，改只驗證 Python 版舊路徑的關鍵差異：逐字送出。

### 根因判斷

- Python 版早期無 TSF 時，在 `SendKeysCtypes.SendKeys()` 內會將每個 KeyAction 各自呼叫一次 `SendInput`。
- C# 版原本把整串文字組成一個大型 `INPUT[]` 後一次送出，與 Python 版節奏不同。
- `WM_CHAR` 對 Notepad++ 實測效果不佳，因此先撤回 Notepad++ 預設 `WM_CHAR` 規則。
- 2026-05-27 實機回報：Notepad++ 關閉自動完成後可正常打字，判斷自動完成 popup 會攔截 Scintilla 的按鍵/焦點流程。

### 實作紀錄

- `UnicodeSendInputOutput.TrySendText()` 改為每個字各自建立 down/up events 並呼叫一次 `SendInput`。
- Notepad++ 預設相容規則回到 `UnicodeSendInput`，不使用剪貼簿。
- 保留 `WindowMessageCharOutput` 類別供後續實驗，但目前不設為 Notepad++ 預設路徑。

### 驗證紀錄

- 新增核心測試確認 `UnicodeSendInputOutput` 會逐字分批送出。
- 新增核心測試確認 Notepad++ 預設走 `UnicodeSendInput`。
- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。
- `MSBuild.exe uclliu.sln /t:Rebuild /p:Configuration=Debug /p:Platform="Any CPU"` 通過並更新 `bin\Debug\uclliu.exe`。
- 實機確認：Notepad++ 關閉自動完成後，逐字 `SendInput` 可正常打字。

---

## 2026-05-26 - Notepad++ Scintilla 出字改走 WM_CHAR

### 任務目標

1. 修正只有 Notepad++ 打不出字或字根漏進編輯區的問題。
2. 保持使用者要求：Notepad++ 不回退到剪貼簿貼上。

### 根因判斷

- Notepad++ 與肥米都是 Medium integrity / 非管理員，排除 UIPI 權限阻擋。
- 前景焦點控制項為 `Scintilla`，且 slow hook log 顯示 Notepad++ 能進 hook，但 Unicode `SendInput` 在高負載下仍有吃字或漏字根風險。
- 因此問題偏向 Scintilla 對 `KEYEVENTF_UNICODE` 的接收路徑不穩，而不是肥米整體 hook 失效。

### 實作紀錄

- 新增 `WindowMessageCharOutput`，將文字逐字 `PostMessage(WM_CHAR)` 到目前 foreground thread 的 focused control。
- `TextOutputCompatibilityDefaults.WindowMessageCharApps` 將 Notepad++ 預設導到 `WM_CHAR` 出字模式。
- `PASTE` / `BIG5` / 既有相容清單仍維持原優先順序，使用者手動切貼上模式時不被 Notepad++ 規則覆蓋。

### 驗證紀錄

- 新增核心測試確認 Notepad++ 預設走 `WindowMessageChar`，且 `PASTE` 模式仍維持貼上。
- 新增核心測試確認 `WindowMessageCharOutput` 會把每個字送到 focused control。
- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。
- `MSBuild.exe uclliu.sln /t:Rebuild /p:Configuration=Debug /p:Platform="Any CPU"` 通過並更新 `bin\Debug\uclliu.exe`。

---

## 2026-05-26 - Shift 高負載誤切英模式保護

### 任務目標

1. 修正 CPU high loading / Notepad++ 下，Shift 事件延遲造成肥米誤跳英模式，導致字根直接漏進編輯區的問題。
2. 保留原本快速單擊 Shift 切換英肥的操作。

### 根因判斷

- 新截圖顯示 UI 已在「英」模式，且 performance log 同時出現 Notepad++ slow hook 與 Shift key 相關延遲。
- 既有規則只看 `flag_is_play_otherkey`，高負載時其他鍵事件可能延遲或漏判，導致 Shift keyup 被視為乾淨單擊而切到英模式。

### 實作紀錄

- `KeyboardHookStateRules` 新增 `MaxStandaloneShiftToggleMilliseconds=350`。
- Shift keydown 記錄 `Stopwatch` ticks，keyup 時計算按住時間。
- 只有 `CTRL_SP=0`、沒有搭配其他鍵、且 Shift 按住時間未超過 350ms 時才允許切換英肥。

### 驗證紀錄

- 新增核心測試確認長時間/延遲的單獨 Shift 不會切英肥。
- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。

---

## 2026-05-26 - hook 內 UI label 更新延後

### 任務目標

1. 針對 Notepad++ 在 CPU high loading 下字根漏進編輯區的情況，先把 hook 內同步 UI repaint 移出熱路徑。
2. 保留候選查表在 hook 內同步完成，避免空白選字或下一鍵判斷拿不到最新候選狀態。

### 根因判斷

- slow hook log 已抓到 Notepad++ 回呼超過 20ms。
- `type_label_set_text()` / `word_label_set_text()` 在 hook 內同步改 WinForms label 與短模式欄寬，會增加 UI thread callback 時間。

### 實作紀錄

- 新增 `queue_type_label_update()` / `queue_word_label_update()`，把 label text/color 與短模式欄寬調整排到 `BeginInvoke` 後執行。
- `show_search()` 仍在 hook 內同步更新 `ucl_find_data`，只把實際 label 顯示延後。
- 避免使用舊 label text 覆蓋新候選，候選文字與顏色改一次排入同一個 UI update。

### 驗證紀錄

- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。

---

## 2026-05-26 - CPU high loading 下的 hook 快修與量測

### 任務目標

1. 先降低 CPU high loading 時 C# 版肥米 keyboard hook 被延遲造成打字失敗的機率。
2. 若仍有卡頓，留下可追的 slow hook log，再評估第二階段獨立 hook thread。

### 根因判斷

- C# 版目前 `WH_KEYBOARD_LL` 裝在 WinForms UI thread，CPU 忙時回呼容易被排程延遲。
- hook 熱路徑仍會做 foreground process 查詢、UI 狀態更新、音效入口與送字排程；高負載下比 Python 版更容易放大成手感卡頓。

### 實作紀錄

- 新增 `KeyboardHookPerformancePolicy`，集中設定 high loading 快修參數。
- 啟動時 best-effort 將 process priority 與 UI thread priority 提升到 `AboveNormal`。
- foreground process cache 從 120ms 拉長到 500ms，減少 hook 內重複查 process。
- 新增 `KeyboardHookLatencyMonitor`，hook 回呼超過 20ms 時才記錄，並以 1000ms 節流。
- slow hook log 透過背景 thread 寫入 `UCLLIU_performance.log`，避免 log 本身卡在 hook 內。

### 驗證紀錄

- 新增核心測試確認 priority/cache/slow threshold policy。
- 新增核心測試確認 latency monitor 只記慢回呼且會節流。
- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。

---

## 2026-05-26 - 顯示短根設定寫回 INI

### 任務目標

1. 修正 tray menu 點選「顯示短根」後沒有寫回 `UCLLIU.ini` 的問題。
2. 啟動時依照 INI 的 `SP` 值還原短根顯示狀態。

### 根因判斷

- `run_toggle_sp()` 只切換 `is_display_sp` 記憶體旗標，沒有同步更新 `config["DEFAULT"]["SP"]`，也沒有呼叫 `saveConfig()`。
- `loadConfig()` 只正規化 `SP` 字串，沒有把值套回 `is_display_sp`。

### 實作紀錄

- 新增 `ShortRootDisplaySetting`，集中處理 `SP` 正規化、讀取與切換儲存。
- `run_toggle_sp()` 改為同步更新 `SP=0/1` 並立即 `saveConfig()`。
- `loadConfig()` 改為正規化 `SP` 後套回 `is_display_sp`。

### 驗證紀錄

- 新增核心測試確認短根切換會更新 `SP` 並呼叫 save callback。
- 新增核心測試確認 `SP` 正規化與讀取規則。
- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。

---

## 2026-05-26 - tray icon 左右鍵開啟選單

### 任務目標

1. 讓 tray icon 左鍵與右鍵都能開啟右下角選單。
2. 保留右鍵原本 `NotifyIcon.ContextMenu` 行為，避免改壞既有托盤選單關閉/失焦流程。

### 實作紀錄

- 新增 `TrayMenuClickPolicy.ShouldOpenMenu()`，明確定義左鍵與右鍵都屬於開啟選單操作。
- `NotifyIcon1_MouseClick` 對左鍵手動呼叫同一份 `ContextMenu`。
- 右鍵仍交給 WinForms `NotifyIcon.ContextMenu` 內建流程處理。

### 驗證紀錄

- 新增核心測試確認左鍵、右鍵會開選單，中鍵不開。
- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。

---

## 2026-05-26 - Notepad++ 快速接打卡頓與跳英文修正

### 任務目標

1. 修正 Notepad++ 中第一字可出、第二字快速接打時偶發卡住或跳英文的問題。
2. 保持 Notepad++ 使用 Unicode `SendInput`，不回退到剪貼簿貼上。

### 根因判斷

- 前次為了避開 hook 內同步出字，將整個 `senddata()` 延後到 hook 回傳後執行；但 `senddata()` 也會清 `play_ucl_label` 與候選狀態，快速輸入下一字時可能被上一字的延後流程清掉。
- `is_send_ucl` 期間 hook 直接放行所有鍵盤事件，真人下一碼若剛好落在送字期間，可能穿透到目標 App 變成英文字。

### 實作紀錄

- 將 `senddata()` 拆成 `prepare_senddata_text()` 與 `send_prepared_output()`。
- `queue_senddata()` 先同步執行狀態清理與簡繁轉換，只把真正輸出排到 hook 回傳後。
- Unicode `SendInput` 的 key event 加入固定 `dwExtraInfo` 標記。
- low-level hook 改為只放行肥米自己標記的 injected event；剪貼簿/舊 SendKeys 模式仍可在 `is_send_ucl` 期間放行 injected event，但不再放行真人按鍵。

### 驗證紀錄

- 先新增測試確認 `DeferredTextOutputDispatcher` 會先 prepare 再 post。
- 先新增測試確認 Unicode `SendInput` 事件帶有肥米標記，且 hook 判斷不會把未標記 injected event 或真人按鍵視為肥米輸出。
- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。

---

## 2026-05-26 - tray menu 狀態即時更新

### 任務目標

1. 修正右下角 tray 選單狀態慢半拍才更新的問題。
2. 避免點選項目後手動清空 menu 造成下一次開啟時短暫空白或舊狀態。

### 實作紀錄

- 將 `NotifyIcon.ContextMenu` 在表單建構時就指向同一份 `ContextMenu`。
- 選單內容改在 `ContextMenu.Popup` 事件觸發時即時重建，確保 Windows 顯示前已是最新狀態。
- 移除各 menu handler 裡的 `cMenu.MenuItems.Clear()`，統一只在 `rebuild_tray_menu()` 裡清空重建。
- 新增 `TrayMenuText`，集中處理 `●` / 全形空白標記與常用選單文字。

### 驗證紀錄

- 先新增 tray menu 標記測試，確認缺少 `TrayMenuText` 時測試紅燈。
- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。
- `MSBuild.exe uclliu.csproj /t:Rebuild /p:Configuration=Debug /p:Platform=AnyCPU` 通過。

---

## 2026-05-26 - Notepad++ 打字手感追查與 hook 出字延後

### 任務目標

1. 不使用剪貼簿的前提下，改善 Notepad++ / Scintilla 編輯區忽然變難打的情況。
2. 降低 low-level keyboard hook 內同步送字造成的重入與卡頓風險。

### 實作紀錄

- 對照 Python 版後確認正常模式同樣是 `KEYEVENTF_UNICODE` SendInput，不應把 Notepad++ 改成貼上模式。
- 新增 `DeferredTextOutputDispatcher`，把一般出字排到 hook 回傳後再執行。
- `Form1.LowLevelKeyboardProc` 中所有直接 `ucl.senddata(...)` 改為 `ucl.queue_senddata(...)`。
- 需要出字後顯示簡根/注音的候選輸出改為 `queue_senddata_with_labels(...)`，確保 `senddata()` 清輸入區後才更新提示。

### 驗證紀錄

- 先新增 deferred output 測試，確認缺少 dispatcher 時測試紅燈。
- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。
- `rg -n "ucl\.senddata" Form1.cs` 確認 hook 內已無直接送字。

---

## 2026-05-26 - 移除 C# 版 dist 目錄

### 任務目標

1. C# 版產物回歸 Visual Studio/MSBuild 的 `bin\Debug` / `bin\Release`。
2. 移除容易與 Python 版打包習慣混淆的 `dist` 目錄。

### 實作紀錄

- 刪除 tracked `dist/uclliu.exe` 與 `dist/pinyi.txt`。
- README 發行檔清單移除 `dist` 項目，改註明自行編譯輸出位置。
- `.gitignore` 改為忽略整個 `dist/`，避免之後手動測試產物又被簽入。
- CHANGELOG 補上 C# 版不維護 `dist` 的說明。

### 驗證紀錄

- `rg -n "\bdist\b" README.md CHANGELOG.md history.md .gitignore`

---

## 2026-05-26 - Notepad++ 貼上模式回退

### 任務目標

1. 依使用體感回退 Notepad++ 預設 `Ctrl+V` 貼上出字。
2. 保留出字相容清單集中管理，但不讓 Notepad++ 預設碰剪貼簿。

### 實作紀錄

- 將 Notepad++ 從 `TextOutputCompatibilityDefaults.PasteCtrlVApps` 移除。
- 核心測試改為要求 Notepad++ 預設維持 Unicode `SendInput`。
- README/CHANGELOG 同步移除 Notepad++ 貼上模式描述。

### 驗證紀錄

- 先修改測試期待 Notepad++ 不走貼上，確認舊行為測試失敗。
- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。

---

## 2026-05-26 - Notepad++ 出字相容修正

### 任務目標

1. 修正 Notepad++ 中肥米候選可運作但送字吃不到的情況。
2. 避免同類相容清單散在 `uclliu.cs` 與文件中。

### 實作紀錄

- 判斷根因偏向 Notepad++/Scintilla 不穩定接收 Unicode `SendInput`，Codex/Electron 可出字代表 hook 本身仍活著。
- 新增 `TextOutputCompatibilityDefaults` 集中管理內建出字相容清單。
- 將 Notepad++ 加入 `Ctrl+V` 貼上出字清單，避開 `SendInput` 對 Scintilla 的相容問題。
- `uclliu.cs` 改從同一份預設相容清單初始化，減少文件、測試、實作分叉。

### 驗證紀錄

- 先加入 Notepad++ 預設貼上模式測試，確認缺少預設清單時測試紅燈。
- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。

---

## 2026-05-25 - C# 版第一輪追功能：轉檔與 UI 熱路徑降載

### 任務目標

1. 參考 Python 版 UCL_LIU 後續功能，建立 C# 版分輪追趕清單。
2. 補 `liu-uni.tab -> liu.cin -> liu.json` 與 `liu.cin -> liu.json` 自動解算流程。
3. 先修 WinForms key hook 熱路徑中最容易造成卡頓的同步負擔。

### 實作紀錄

- 新增 `GOALS.md` 與 `docs/superpowers/plans/2026-05-25-ucl-liu-csharp-first-slice.md`，後續以每輪 2~3 項方式推進。
- 新增 `LiuTableConverter.cs`，提供 CIN 轉 JSON、UNITAB 轉 CIN、啟動時自動補 `liu.json`。
- 新增 `UiLayoutCalculator.cs` 與 `tools/UclLiuCoreTests`，讓核心轉檔與短版 UI 寬度計算可以用 .NET SDK 驗證。
- 將 `uclliu.cs` 啟動流程接上自動轉檔：若缺 `liu.json`，優先使用同目錄 `liu.cin`，再使用同目錄或系統安裝路徑的 `liu-uni.tab`。
- 將預設 debug 關閉，避免低階鍵盤 hook 每次按鍵都同步輸出大量除錯文字。
- 短版模式候選字更新時不再整個 `update_UI()` 重跑，改成只更新必要欄寬。
- `getForegroundWindowProcessInfo()` 加入短暫 cache，降低每次 key hook 都查 `Process.MainModule` 的成本。

### 驗證紀錄

- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。
- `dotnet msbuild uclliu.sln /p:Configuration=Debug /p:Platform="Any CPU" /v:minimal` 目前受限於本機缺 .NET Framework 4.5.2 Developer Pack，尚無法完整編譯舊 WinForms 專案。

### 下一輪候選

- 自定詞庫：`custom.json` 合併載入、`,,,BOX`、單例視窗。
- Win11/Chrome/PTT/Notepad 出字相容與剪貼簿復原策略。
- README/CHANGELOG 對齊 Python 版新結構。

---

## 2026-05-25 - C# 版第二輪追功能：自定詞庫

### 任務目標

1. 對齊 Python 版 v1.63~v1.65 的 `custom.json` 自定字詞。
2. 加入 `,,,BOX` 快捷命令與右下角選單入口。
3. 自定詞庫視窗最多只允許開啟一個，已存在時改為聚焦。

### 實作紀錄

- 新增 `CustomDictionaryStore.cs`，負責 `custom.json` 載入、儲存、字根驗證與合併到 `liu.json` 的 `chardefs`。
- 新增核心測試：字根規則、大小寫轉小寫、合併順序、重複值處理、儲存再載入。
- `uclliu.cs` 載入 `liu.json` 後會自動合併同目錄 `custom.json`，並新增 `reload_word_root()` 供編輯器儲存後立即重載。
- 新增 `CustomDictionaryForm.cs`，提供新增/更新/刪除/上下移排序，並在關閉或修改後寫回 `custom.json`。
- `Form1.cs` 增加單例視窗管理；右下角選單加入「自定詞庫」。
- `run_extra()` 增加 `,,,BOX`，可直接開啟自定詞庫。

### 驗證紀錄

- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。
- `CustomDictionaryForm.cs` + `CustomDictionaryStore.cs` 以臨時 `net10.0-windows` WinForms 專案編譯通過。
- 完整舊專案仍受限於本機缺 .NET Framework 4.5.2 Developer Pack，無法跑正式 `uclliu.sln` build。

### 下一輪候選

- Win11/Chrome/PTT/Notepad 出字相容與剪貼簿復原策略。
- README/CHANGELOG 對齊 Python 版新結構。
- TSF Bridge 移植評估。

---

## 2026-05-25 - C# 版第三輪追功能：Unicode SendInput 出字

### 任務目標

1. 研究 TSF 以外，比舊 `SendKeys.Send(data)` 更穩的出字方式。
2. 在 C# 版加入 Unicode `SendInput` 預設出字，保留剪貼簿與舊 `SendKeys` fallback。
3. 將剪貼簿貼上集中封裝，避免貼上失敗時直接中斷或永久覆蓋文字剪貼簿。

### 實作紀錄

- 新增 `TextOutput.cs`，包含 `UnicodeSendInputOutput`、`ClipboardPasteOutput` 與 `TextOutputRouter`。
- `UnicodeSendInputOutput` 以 `KEYEVENTF_UNICODE` 建立每個 UTF-16 code unit 的 key down/up 事件，避免 `SendKeys` 特殊字元語法干擾。
- `ClipboardPasteOutput` 加入剪貼簿 retry、送鍵後短暫等待、try/finally 還原原剪貼簿資料。
- `TextOutputRouter` 讓 `DEFAULT` 預設走 Unicode SendInput；特殊 App 與 `PASTE` / `BIG5` 模式仍走剪貼簿貼上。
- `uclliu.senddata()` 改為先走選定輸出策略，失敗時 fallback 到 Unicode SendInput 或舊 `SendKeys`，避免單點失敗造成出字流程中斷。
- 右下角出字模式選單將「正常出字模式」標示為「正常出字模式（Unicode）」。

### 驗證紀錄

- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。
- 新增核心測試：Unicode SendInput 事件建立、代理對 surrogate pair 的 UTF-16 保留、剪貼簿貼上失敗後還原、輸出策略選擇。

---

## 2026-05-25 - C# 版第四輪追功能：README/CHANGELOG 現代化

### 任務目標

1. 將 C# 版 README 從舊 HTML 筆記整理成目前可維護的專案說明。
2. 清楚寫出 C# 版目前狀態與 Python 版 v1.67 的差異。
3. 新增 C# 版 CHANGELOG，讓後續每輪追功能有固定紀錄位置。

### 實作紀錄

- 重寫 `README.md`，改成快速開始、目前狀態、常用命令、出字模式、自定詞庫、設定檔、與 Python 版差異、開發與驗證等章節。
- 新增 `CHANGELOG.md`，整理 2019 初版與 2026-05-25 三輪追功能。
- 更新 `GOALS.md`，將 README/CHANGELOG 現代化標記完成。

### 驗證紀錄

- README / CHANGELOG 關鍵字與舊版 emoji 檢查無殘留項目。
- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。
- `dotnet msbuild uclliu.sln /p:Configuration=Debug /p:Platform="Any CPU" /v:minimal` 仍受限於本機缺 .NET Framework 4.5.2 Developer Pack。

---

## 2026-05-25 - C# 版第五輪追功能：打字音效與 UX 設定

### 任務目標

1. 補 Python 版後期打字音效、音量與特殊鍵音效。
2. 將托盤選單補上打字音、啟動預設肥/英、允許半全形切換。
3. 讓 `ENABLE_HALF_FULL` 與 `STARTUP_DEFAULT_UCL` 設定真正影響 C# 版行為。

### 實作紀錄

- 新增 `TypingSound.cs`，負責 wav 掃描、特殊鍵分類、音量正規化、PCM 16-bit 音量縮放、背景播放與同鍵長按抑制。
- 複製 Python 版 `wavs\*.wav` 音效素材，並在 `uclliu.csproj` 設定輸出時複製。
- `uclliu.cs` 將 `KEYBOARD_VOLUME` 限制在 0-100，並提供打字音播放、預覽、重載方法。
- `Form1.cs` 在 keyboard hook 熱路徑只做短判斷，實際音效播放走 ThreadPool 與最多 3 個播放工作。
- `Shift+Space` 現在會尊重 `ENABLE_HALF_FULL=0`。
- 啟動後若 `STARTUP_DEFAULT_UCL=0`，會套用英模式。
- 右下角選單新增打字音開關、音量 10%-100%、啟動預設肥模式、允許半全形切換。

### 驗證紀錄

- 先新增核心測試並確認紅燈：缺少 `TypingSoundVolume`、`TypingSoundKeyState`、`TypingSoundCatalog`、`WavPcmVolumeScaler`。
- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。
- `dotnet msbuild uclliu.sln ...` 因本機缺完整 .NET Framework 4.5.2 reference assemblies 失敗於 MSB3644。
- `MSBuild.exe uclliu.csproj /p:TargetFrameworkVersion=v4.8 /p:PostBuildEvent=` 臨時覆寫編譯通過，確認 WinForms 整合與 wav copy 無編譯錯。

---

## 2026-05-26 - Shift 黏住與 hook 卡頓修正

### 問題觀察

- 使用者回報切換輸入法或按 Shift 後 UI 偶爾卡頓，並且有時 Shift 狀態像是黏住。
- 追查 `Form1.LowLevelKeyboardProc` 後確認：`Shift keyup` 只有在 `CTRL_SP=0` 時才會清掉 `flag_is_shift_down`。
- low-level hook 只認 `WM_KEYDOWN/WM_KEYUP`，沒有涵蓋 `WM_SYSKEYDOWN/WM_SYSKEYUP`。
- 打字音效第一次播放特定音量時，wav 音量縮放與快取檔準備仍在 hook 執行緒上進行。

### 實作紀錄

- 新增 `KeyboardHookState.cs`，將 hook message 與 Shift release 規則抽成可測邏輯。
- `Shift keyup` 現在無論 `CTRL_SP` 設定都會清掉 Shift 狀態；只有 `CTRL_SP=0` 且沒有按其他鍵時才切換肥/英。
- hook 判斷支援 `WM_SYSKEYDOWN/WM_SYSKEYUP`，避免 Alt/系統組合鍵漏 keyup。
- `is_send_ucl` 檢查提前到 foreground process 查詢之前，減少程式送字造成的 hook 負擔。
- `TypingSoundPlayer` 將 `PrepareSoundPath()` 移入背景 ThreadPool，hook 不再同步做 wav 檔案 I/O。

### 驗證紀錄

- 先新增核心測試並確認紅燈：缺少 `KeyboardHookMessage`、`ShiftKeyReleaseDecision`、`KeyboardHookStateRules`。
- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。
- `MSBuild.exe uclliu.sln /t:Rebuild /p:Configuration=Debug /p:Platform="Any CPU"` 通過，ILRepack post-build 也成功。

---

## 2026-05-26 - C# 打字音延遲修正

### 問題觀察

- 使用者回報 C# 版打字音比 Python 版 lag，打起來不爽。
- 對照 Python 版後確認：Python 會把 wav 讀成 `o_song[s]["data"]` 並重用 PyAudio stream。
- C# 版原本每次按鍵都進 ThreadPool，可能查檔案 timestamp、準備縮放檔、建立 `SoundPlayer`，再用 `PlaySync()` 播放，聲音自然會晚一拍。

### 實作紀錄

- `TypingSoundPlayer` 改為預載 wav bytes，建立並快取 `ITypingSoundHandle`。
- 熱路徑只挑音效與呼叫 `Play()`，缺快取時背景補載，不等待音效準備。
- `Form1_Load`、開啟打字音、切換音量時會預熱目前音量的音效。
- cache key 使用掃描 wav 時記下的檔案時間，不再每次按鍵查檔案 metadata。

### 驗證紀錄

- 先新增核心測試並確認紅燈：缺少 `ITypingSoundPlaybackEngine` / `ITypingSoundHandle`。
- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。
- `MSBuild.exe uclliu.sln /t:Rebuild /p:Configuration=Debug /p:Platform="Any CPU"` 通過。

---

## 2026-05-26 - C# 打字音斷聲修正

### 問題觀察

- 使用者回報打字音雖有改善，但連打時仍有斷聲感。
- 追查後判斷瓶頸不只是 thread 數量，而是 `SoundPlayer.Play()` 同一播放模型不適合高速重疊短音效，容易讓前一段聲音被後一段切掉。
- 專案音效素材皆為 PCM 16-bit wav，可直接用 Windows 內建 `winmm.dll` 播放，不需要額外 DLL 或 NuGet。

### 實作紀錄

- 新增 `Pcm16WavData` 解析 PCM 16-bit wav 的 format/data chunk。
- 打字音播放引擎改為 `WaveOutPlaybackEngine`，每次按鍵建立獨立 `waveOut` one-shot playback handle。
- 每個音效同時最多保留 8 個播放工作，避免連打時無限制累積背景工作。
- 播放前提高 ThreadPool 最小 worker 數到同時出聲上限，降低短音效排隊造成的延遲感。
- `waveOutPrepareHeader` 後統一在 `finally` unprepare/close/free，避免播放失敗時殘留 native 資源。

### 驗證紀錄

- 先新增核心測試並確認紅燈：缺少 `Pcm16WavData`。
- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。

---

## 2026-05-26 - 新版 pinyi.txt 同音字候選修正

### 問題觀察

- 使用者回報同音字第 0 字會出現注音，推測與新舊 `pinyi.txt` 格式差異有關。
- 新版 `pinyi.txt` 以 `VERSION_0.01` 開頭，前 3 行是檔頭，每筆資料第 0 欄是注音碼，例如 `u 一 壹 ... ㄧ`。
- C# 版原本將整行空白切開後全部當候選，導致注音碼或純注音符號可能混入候選字。
- Python 版 v0.01 會跳過每筆資料第 0 欄，只用後面的同音字資料。

### 實作紀錄

- 新增 `PinyiCandidateSelector.cs`，集中處理同音字候選解析。
- 新版 `VERSION_0.01` 格式會跳過前 3 行檔頭與每行第 0 欄注音碼。
- 同音字候選會過濾純注音符號 token，避免 `ㄧ`、`ㄢ` 等出現在候選第 0 字。
- 舊版無版本檔頭格式維持整行候選邏輯，保留相容。
- `uclliu.use_pinyi()` 改用 selector 做查詢與分頁。

### 驗證紀錄

- 先新增核心測試並確認紅燈：缺少 `PinyiCandidateSelector`。
- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。
- `MSBuild.exe uclliu.sln /t:Rebuild /p:Configuration=Debug /p:Platform="Any CPU"` 通過，ILRepack post-build 成功。

---

## 2026-05-26 - `,,,x` / `,,,z` 框選轉換修正

### 問題觀察

- 使用者回報 `,,,x` 與 `,,,z` 目前沒成功。
- 對照 Python 版後確認：Python 版會先清空剪貼簿，再同步送 `Ctrl+C` 取得目前框選文字，避免複製失敗時讀到舊剪貼簿。
- 進一步評估後，`Ctrl+C` 應作為最後 fallback；標準文字控制項可先嘗試 UI Automation，傳統 Win32 控制項可再嘗試 `WM_COPY`。
- C# 版仍使用舊式 `SendKeys.Send("^C")` 搭配固定 `Sleep(500)`，沒有先清剪貼簿；`,,,x/z` 分支也沒有清掉 `last_key` 或回傳 `true` 吃掉尾鍵。
- Notepad++ 的編輯區是 Scintilla，實測仍不穩，推測原因是 C# 版在 low-level keyboard hook callback 內同步做取字、複製與出字，目標 App 還沒機會處理 copy 訊息。

### 實作紀錄

- 新增 `SelectedTextTransformCommand`，集中處理框選文字讀取、剪貼簿備份/還原與 retry。
- 框選文字來源順序改為 UI Automation `TextPattern.GetSelection()`、`WM_COPY`、安全版 `Ctrl+C`。
- `,,,z` 改為「框選文字 -> 簡轉繁 -> 最簡字根 -> 出字」。
- `,,,x` 改為「框選字根 -> 文字 -> 出字」。
- 兩個指令執行後會清掉 `last_key` 並回傳 `true`，避免尾鍵繼續進入後續 hook 流程。
- `,,,x/z` 只在 hook 內排程工作，真正取字、轉換與出字改由 WinForms `BeginInvoke` 延後到 hook 回傳後執行。
- 取字與出字期間保留 `is_send_ucl` 防護，避免自己的快捷鍵與 `SendInput` 被 hook 當成使用者輸入。

### 驗證紀錄

- 先新增核心測試並確認紅燈：缺少 `SelectedTextTransformCommand` / `ISelectedTextSource` / hook 外排程 dispatcher。
- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。
- `MSBuild.exe uclliu.sln /t:Rebuild ...` 的正式輸出被正在執行的 `uclliu.exe` 鎖住；改用臨時 `OutDir` build 通過。

---

## 2026-05-26 - `,,,x` / `,,,z` Scintilla 取字與反查加速

### 問題觀察

- 使用者回報必須先手動複製或剪下框選文字，之後按 `,,,x` / `,,,z` 才會生效，代表 C# 版還是沒有穩定取得目前框選字。
- Notepad++ 編輯區是 Scintilla；直接跨 process 讀 Scintilla buffer 需要傳 pointer，風險高且不適合在這裡做。
- Python 版後期有 `uclcode_rr` 字根對字的 hash；C# 版只保留 `uclcode_r`，解算與候選碼還原都不完整。

### 實作紀錄

- 新增 `ScintillaCopySelectedTextSource`，偵測 focused control class name 包含 `Scintilla` 時送 `SCI_COPY`，排在 UI Automation 後、一般 `WM_COPY` 前。
- 將 focused window / class name / `SendMessageTimeout` 抽成 `IFocusedWindowGateway`，保留 250ms timeout，避免目標視窗卡住拖慢 UI。
- 新增 `LiuReverseLookupTable`，建立 `word -> code` 與 `code -> word` 兩張表；同根第 2 候選起會依 Python 版輸出 `root1`、`root2`。
- `uclcode_to_chinese()` 先查 `uclcode_rr`，再 fallback 到 `v/r/s/f/w` 候選尾碼與原本字根表。

### 驗證紀錄

- 先新增核心測試並確認紅燈：缺少 `IFocusedWindowGateway` / `ScintillaCopySelectedTextSource`。
- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。
- `MSBuild.exe uclliu.sln /t:Rebuild /p:Configuration=Debug /p:Platform="Any CPU"` 搭配臨時 `OutDir` 通過，僅保留既有 `Form1.lParam` 未使用警告。

---

## 2026-05-26 - 主視窗不出現在 Alt+Tab

### 問題觀察

- 使用者回報 Python 版按 Alt+Tab 不會看到肥米浮動視窗，但 C# 版會出現在切換器。
- `Form1.Designer.cs` 已有 `ShowInTaskbar=false`，因此問題不是 taskbar button，而是 top-level window 沒有 tool window extended style。

### 實作紀錄

- 新增 `AltTabWindowStyle`，集中處理 `WS_EX_TOOLWINDOW` / `WS_EX_APPWINDOW` bit。
- `Form1.CreateParams` 套用 `HideFromSwitcher()`，讓主浮動視窗保留顯示但不被 Alt+Tab 收進 App 清單。

### 驗證紀錄

- 先新增核心測試並確認紅燈：缺少 `AltTabWindowStyle`。
- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。
- `MSBuild.exe uclliu.sln /t:Rebuild /p:Configuration=Debug /p:Platform="Any CPU"` 搭配臨時 `OutDir` 通過，僅保留既有 `Form1.lParam` 未使用警告。

---

## 2026-05-26 - `,,,x` / `,,,z` 取字流程收斂

### 問題觀察

- 使用者回饋 Scintilla / Win32 gateway 分支過度複雜，先回到原本靠剪貼簿取框選文字的做法。
- 重新對照 Python 版後確認原版使用 `Ctrl+C`，不是 `Ctrl+X`；用 `Ctrl+X` 會先剪掉目標文字，失敗時風險較高。

### 實作紀錄

- 移除 `ISelectedTextSource`、UI Automation、`WM_COPY`、Scintilla `SCI_COPY` 與 focused window gateway。
- `SelectedTextTransformCommand` 收斂為單一路徑：備份剪貼簿、清空剪貼簿、送 `Ctrl+C`、retry 讀取 Unicode 文字、轉換後送出、最後還原剪貼簿。
- 移除不再使用的 UI Automation 參考與測試專案 WPF 設定。
- 保留 `LiuReverseLookupTable` / `uclcode_rr` 反查 hash 加速。

### 驗證紀錄

- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。
- `MSBuild.exe uclliu.sln /t:Rebuild /p:Configuration=Debug /p:Platform="Any CPU"` 搭配臨時 `OutDir` 通過，僅保留既有 `Form1.lParam` 未使用警告。

---

## 2026-05-26 - Notepad++ 切入時 hook 熱路徑降載

### 問題觀察

- 使用者回報剛進 Notepad++ 時有時像 crash，短時間無法切換，過一會又恢復。
- 追查 `LowLevelKeyboardProc` 後發現每個 key event 一開始都呼叫 `getForegroundWindowProcessInfo()`。
- 該流程會同步讀 foreground title、PID，且原本會碰 `Process.MainModule.FileName`；在 low-level keyboard hook 內做這些跨 process 查詢，切換到剛載入的 App 時容易造成短暫卡住。

### 實作紀錄

- 新增 `ForegroundProcessSnapshot`，集中 normalize process name 與 snapshot dictionary。
- hook 前段 no-ucl app 判斷改呼叫 `getForegroundWindowProcessName()`，只查 foreground PID 與 `Process.ProcessName`，不讀視窗標題、不碰 `MainModule`。
- `getForegroundWindowProcessInfo()` 仍保留完整 title 給出字路由使用，但 process name 也改用 `ProcessName`，避免 `MainModule` 在特殊 App 上卡住或丟權限例外。

### 驗證紀錄

- 先新增核心測試並確認紅燈：缺少 `ForegroundProcessSnapshot`。
- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj` 通過。
