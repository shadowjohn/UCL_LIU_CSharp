# CHANGELOG

C# 版肥米輸入法更新紀錄。Python 版完整歷史請看 [UCL_LIU CHANGELOG](https://github.com/shadowjohn/UCL_LIU/blob/master/CHANGELOG.md)。

---

## [0.21] - 2026-12-08

### Fixed

- 修正「肥／全」按 `Shift+/` 會輸出 `¿` 的問題，現在會輸出全形問號 `？`。

---

## [0.20] - 2026-11-01

### Added

- 補回 Python 版 fcitx 日文字根相容規則：`a,` 為平假名、`a.` 為片假名（例如 `a, → あ／ぁ`、`a. → ア／ァ`），並涵蓋 `ka,`／`ka.` 等音節。

### Fixed

- 修正短版模式下輸入 `,,,c` 切換簡中時，顯示「簡」按鈕與 X 按鈕跨欄尚未重排而造成的 `TableLayoutPanel` crash；簡繁顯示與版面重排改為同一次更新。
- 修正 Ctrl＋Space 切換肥／英時只攔截 Space 按下、放開事件仍穿透的問題；現在會接管同一次按壓的重複與放開事件，且只切換一次。
- 修正「英／全」的字元轉換分支永遠無法成立，補齊全形空白、英文字母、數字、Shift 符號與小鍵盤；字母大小寫遵循 Shift／CapsLock，Ctrl／Alt／Win 快捷鍵及非列印鍵維持原生處理。
- 英／全轉換後仍會辨識 `,,,` 指令，再攔截原始 keyup，避免短版、簡繁及版本命令失效。
- 修正左鍵開啟 system tray 選單時未設定前景 owner、導致點其他應用程式後選單仍殘留；補齊關閉後的 `WM_NULL` 通知，維持 Windows 原生選單生命週期。
- 舊格式 `fcitx_boshiamy.txt` 以確認過的 `j...` 日文字碼建立相容字根，既有舊 `liu.json` 的私用區日文候選也可修補；一般字表的 `ji,`／`i,` 與現行 fcitx 的合法符號、假名會保留，不再被前綴誤判或刪除，重新載入也不會改壞候選。
- 本機專案根目錄存在 `liu.json` 時，Debug／Release 建置會強制同步到輸出目錄，避免直接執行 `bin\Debug\uclliu.exe` 誤用過期字根表而沒有日文候選。

---

## [0.19] - 2026-09-15

### Added

- 肥／英、半／全、短版切換、正常／遊戲模式與關閉按鈕現在都可拖移無框主視窗；移動超過 4px 才視為拖曳，純點擊維持原本行為。
- 單一合法注音符號會固定補到注音候選第 0 位，例如 `';l` 查 `ㄠ` 時可直接選 `0ㄠ`。
- 核心測試新增單一注音符號候選排序，以及拖移門檻、位置偏移與拖曳後 Click 抑制案例。

### Changed

- 注音候選仍會過濾 `pinyi.txt` 中混入一般漢字列的注音 token；第 0 位的單一符號改在查詢階段補入，不修改來源資料或完整讀音候選排序。

### Fixed

- 拖曳關閉按鈕後不會誤觸退出；拖曳各 chrome 控制項後也不會切換肥／英、半／全或模式。

---

## [0.18] - 2026-08-29

### Added

- Debug 模式新增非阻塞 console writer，以及出字模式、成功率、平均值、p50、p95、最大耗時與剪貼簿各階段耗時摘要。
- 核心測試新增 STA worker message loop、FIFO、呼叫端不阻塞、剪貼簿既有文字保存與輸出 telemetry 回歸案例。

### Changed

- 一般出字與剪貼簿貼上改由獨立 STA worker 依序執行；worker 使用 WinForms message loop，keyboard hook / UI 不再等待 `SendKeys.SendWait` 或實際出字完成。
- 剪貼簿原內容是文字時改為值複製到記憶體，送字後再還原；圖片、檔案等非文字格式維持 `IDataObject` 保存路徑。

### Fixed

- 修正 PTT／BBS 使用 `Shift+Insert` 時，背景執行緒沒有 WinForms message loop，造成第一字後停止、累積十多字才一次送出的問題。
- 修正 raw `SendInput` 快捷鍵過早還原剪貼簿，造成 PTT 完全無法出字；恢復在獨立 STA message loop 使用 `SendKeys.SendWait`。
- 修正原剪貼簿已有文字時，備份／還原 opaque `IDataObject` 可能讓 PTT 背景送字卡住；文字剪貼簿不再依賴原 owner 的延遲呈現物件。
- debug console 改為背景佇列輸出，避免 console 暫停或無法顯示文字時反向堵住 keyboard hook。
- 補回 Python 版注音輸入防呆：聲母、介音、韻母同層重打時改為置換，介音晚補時會插到韻母前，避免注音查詢變成 `ㄅㄆㄇ...` 連續追加。
- `build.bat` 關閉執行中 `uclliu.exe` 時不再使用 `timeout`，避免非互動 shell 出現 input redirection 錯誤；若權限不足無法關閉，會提早停止並提示關閉 tray 程式或用管理員重跑。

### Documentation

- README 更新至 v0.18，補上非阻塞出字架構、PTT／Notepad++ 實機狀態、45ms 剪貼簿還原與剪貼簿 icon 可能閃爍的已知現象。

---

## [0.17] - 2026-07-21

### Added

- 新增 `candidate.txt` 固定候選字功能，每頁 5 筆，支援 `Shift+1`～`Shift+5` 選字與 `Shift+Space` 翻頁。
- 右下角選單新增 `12. 候選字相關`，可切換候選總開關與連續出字；缺少 `candidate.txt` 時顯示下載提示。
- 新增 `SmartCandidateTable` / `SmartCandidateSession` 核心測試，涵蓋候選載入、去重、上下文、分頁、按鍵規則與 tray menu 狀態。
- 新增 `build.bat`，可不開 Visual Studio 直接用 MSBuild 編譯 Debug / Release。
- 新增 `--debug` 啟動參數，會開啟 console 並輸出既有 `debug_print` 訊息。
- 新增 `run_debug.bat`，用相對路徑啟動 `bin\Debug\uclliu.exe --debug`。

### Changed

- 將遊戲模式命令 `,,,lock` 改名為 `,,,game`、正常模式命令 `,,,unlock` 改名為 `,,,normal`，避免 `,,,l` 比 `,,,lock` 先觸發。
- v0.17 的智慧候選收斂為固定表：只讀 `candidate.txt`，不讀寫個人記憶、不自動下載。
- 發行 zip 會封入 `candidate.txt`、`THIRD_PARTY_CANDIDATE_DATA.md` 與 `LICENSES/LGPL-2.1-or-later.txt`；單檔 `uclliu.exe` 不含固定候選資料。

### Fixed

- 修正 `build.bat` 未帶輸出目錄時的 batch 語法錯誤，並預設輸出到 `bin\Debug\` / `bin\Release\`；建置前若 `uclliu.exe` 正在執行會先關閉再重建。
- 修正瀏覽器 PTT / BBS 標題相容規則：`批踢踢實業坊`、`term.ptt.cc`、`ws.ptt.cc`、`bbs` 皆固定使用 `Shift+Insert` 貼上，避免 Python 版 `f_arr` set 順序造成的不穩定。
- 固定候選字不顯示與目前上下文直接重複的候選，避免送出後立刻推薦同一段文字。

### Data

- `candidate.txt` 由 libchewing-data `dict/chewing/tsi.csv` 轉換，採 LGPL-2.1-or-later；來源 pin、SHA-256、轉換方式與再散布聲明見 `THIRD_PARTY_CANDIDATE_DATA.md`。

### Documentation

- README 補上固定候選字、`candidate.txt` 授權聲明、`,,,game` / `,,,normal`、`build.bat`、`run_debug.bat`、`--debug` 與 PTT/BBS `Shift+Insert` 相容說明。
- 程式版本、exe meta、README 與 CHANGELOG 更新至 v0.17。

---

## [0.16] - 2026-07-07

### Fixed

- 整理 Benson9954029 協助修正的大 bug 為 v0.16 bugfix 發行。

### Documentation

- 程式版本、exe 說明、README 與 CHANGELOG 更新至 v0.16。
- 作者名單與「關於肥米輸入法」補上 Benson9954029。

---

## [0.15] - 2026-06-04

### Added

- 將 Python 版 `tsf_bridge\UclTsfBridge` C++ 原始碼納入 C# repo，讓 TSF Bridge 不再只是隨附 DLL。
- 新增 `build_tsf.bat`，可在 C# repo 內編譯 TSF Bridge `Release|x64` / `Release|Win32`，並同步 runtime DLL 到 `tsf_bridge` 與 `bin\Debug` / `bin\Release` 的 `tsf_bridge` 目錄。
- GitHub Actions release 流程會先編譯 TSF Bridge，再打包 runtime-only `tsf_bridge` 檔案，避免把 C++ 原始碼與 build 中間檔放進下載包。

### Fixed

- 修正一般狀態下 `Shift+Space` 半形/全形切換不穩：快捷鍵分支改為直接呼叫半全形切換邏輯，不再透過 `btn_HALF.PerformClick()` 間接觸發按鈕事件；切換後保留 Shift 狀態，按住 Shift 連按 Space 可連續切換半/全。

---

## [0.14] - 2026-05-28

### Added

- 右下角選單在一般使用者權限時新增「★以系統管理員身分重新啟動肥米」，方便接續 TSF Bridge 註冊與設定流程。
- 切換 `TSF出字模式` 前會先檢查 TSF Bridge DLL、註冊狀態與目前權限；未符合條件時會導向管理員重啟或註冊流程，不再默默切到 TSF 模式。

### Fixed

- 修正注音查詢候選鍵盤行為：候選出現後空白可送出第一候選，`Shift+Space` 在有下一頁時會先換頁，不會直接切半全形。
- 修正 `';a` 後按空白查不到 `ㄇ` 這類單獨注音符號候選的問題；混合候選列仍會過濾注音標籤，避免把 `ㄧ` 混入「一、壹、衣」等候選。

---

## [0.13] - 2026-05-27

### Added

- 新增 GitHub Actions 自動測試、Release build、打包與 tag 發行流程；推送 `v*` tag 時會自動建立或更新 GitHub Release。
- 新增 `tools/package-release.ps1`，本機與 GitHub Actions 共用同一套打包邏輯，產出推薦下載包與單檔版 `uclliu.exe`。
- C# 字碼表自動轉換補上 Python 版常見外部來源：`wuxiami.txt`、`liur_trad.dict.yaml` / `liur_Trad.dict.yaml`、`terry_boshiamy.txt`、`fcitx_boshiamy.txt`、`uniliu.txt`。
- `LiuTableConverter` 新增 RIME YAML 與鬆散文字碼表匯入流程，會先產生 `liu.cin`，再沿用既有 `liu.cin -> liu.json` 路徑。
- 載入 `liu.json` 時會將字根 key 正規化為小寫並合併同碼候選，對齊 Python 版後期韓語/特殊碼表相容處理。

### Documentation

- README 補上 v0.12 與 v0.11 的 Microsoft WDSI 病毒碼掃描提交連結。
- README 補充短版 UI chrome 尺寸、啟動 packed layout 與 focus 視覺修正狀態。
- README 更新 C# / Python 成熟度評估與字碼表支援清單。
- README 補充 TSF Bridge 推薦下載 `uclliu-v0.13.zip`、啟用流程與 Windows 鍵盤配置成功狀態說明。
- README 補充 GitHub Actions 自動發行與本機打包指令。
- README 補上 v0.13 推薦下載包檔案列表，明列 `pinyi.txt`、`tsf_bridge` 與自備 `wavs` 音效使用方式。

### Fixed

- 修正候選字存在時按 numpad 數字或特殊鍵可能在 `LowLevelKeyboardProc` 觸發 `System.FormatException`，導致瀏覽器輸入時卡頓後崩潰。
- 修正 solution 的 `Release|Any CPU` 未勾選專案 build，避免 CI 顯示成功但沒有產生 Release 版 exe。
- 移除 slow keyboard hook 的 `UCLLIU_performance.log` 檔案寫入；節流偵測保留，Debug 模式仍可看到 `PERF ...` 訊息。
- 修正 `,,,s` 短版模式切換後使用舊 label 重算寬度、每鍵重複 layout、候選/簡根欄展開過寬，導致 UI 顯示異常與打字卡頓。
- 修正短版模式出字後注音提示讀取舊候選 label，造成 `0覺,音:...` 類殘留；短版欄寬未變時不再觸發 TableLayout 重排。
- 修正短版模式仍保留零寬隱藏欄位的 TableLayout 格線，造成 `肥 半 ㄥ 0 X` 之間出現不自然間距。
- 修正短版模式候選欄只用字數估算寬度，導致 `0肥`、`0你 1條` 類候選被截斷；改用目前 WinForms 字型實測寬度並微調置中。
- 短版模式 `肥` / `英`、`半` / `全`、`╳` chrome 字級與長版一致，並固定 40x40 尺寸。
- 修正 `,,,l` 從短版切回長版時，先顯示「正常模式」按鈕再復原欄位，造成 `TableLayoutPanel` 在 `X` 跨欄狀態下拋出 `System.ArgumentException` 崩潰。
- 修正短版模式 `肥` / `半` / `╳` 按鈕文字視覺中心偏低，加入短版專用 bottom padding 微調，長版維持原本對齊。
- 修正短版模式 chrome 按鈕 focus 後殘留按下視覺狀態，並讓短版啟動時立即套用 packed layout，避免一開始留下長版空白欄位。

### Removed

- 官方 repo / release 不再封入來源授權未確認的 `wavs/*.wav`；程式仍支援使用者自行放入合法授權音效。

---

## [0.12] - 2026-05-27

### Added

- 新增 `TsfBridge.cs`，以外掛式方式移植 Python 版 TSF Bridge：
  - 定位 `tsf_bridge` assets 與架構對應 DLL
  - 檢查 CLSID 註冊狀態與目前權限
  - 透過 UAC 啟動註冊/解除註冊腳本
  - 以 named pipe 呼叫 `commit_text`，失敗時 fallback 回 Unicode `SendInput`
- 專案加入 Python 版 TSF Bridge DLL 與 `register_tsf_bridge.bat` / `unregister_tsf_bridge.bat` / `unlock_tsf_bridge.ps1`，build 時複製到輸出目錄。
- 右下角選單新增「TSF Bridge 管理」，支援狀態檢查、註冊、解除註冊、解除 DLL 封鎖與開啟 Windows 輸入法設定。
- 右下角出字模式新增「TSF出字模式」，此模式為手動選用，不會自動改變預設出字流程。
- 新增 `TypingSound.cs`，支援：
  - `wavs\*.wav` 音效掃描
  - Enter / Delete / Backspace / Space 特殊鍵音效
  - 一般按鍵隨機音效
  - 0-100 音量正規化與 PCM 16-bit wav 音量縮放
  - 長按同鍵不重複連發音效
- 右下角選單新增「打字音」子選單，可開關打字音並切換 10%-100% 音量。
- 右下角選單新增「啟動預設為肥模式」與「允許 Shift+Space 切換全形/半形」。
- 右下角選單新增「顯示提示注音」，可控制出字後是否顯示 `音:ㄈㄟˊ` 類提示。
- 新增新版 `pinyi.txt` 注音查詢表，支援 `';zo6` 查「ㄈㄟˊ」候選。
- 專案加入 Python 版後期 `wavs` 音效素材，build 時複製到輸出目錄。

### Changed

- `liu.json` / `custom.json` 解析改用 `JavaScriptSerializer` 風格的 `json_decode` 流程，核心字根表改為 `Dictionary<string, List<string>>`。
- 移除 `System.Json` NuGet 依賴與 ILRepack 合併項目。
- `UCLLIU.ini` 改用內建 `SimpleIni` 讀寫，移除 `ini-parser` / `INIFileParser` 與 `packages.config`。
- 出字模式選擇改為支援視窗標題規則，PTT/term.ptt.cc/ws.ptt.cc 與 Win11 Notepad 會自動改用剪貼簿貼上。
- process 相容清單會忽略大小寫與 `.exe` 副檔名，並補上 Windows Terminal / mintty / RimWorld / mstsc 等 Python 版後期清單。
- 版本資訊更新至 v0.12，exe 詳細資料欄位參考 Python 版 metadata，補上 3WA、作者註解與產品資訊。
- `KEYBOARD_VOLUME` 會限制在 0-100，避免錯誤設定造成音量邏輯異常。
- 啟動時會 best-effort 將行程與 UI thread 提升到 `AboveNormal`，降低 CPU high loading 時 keyboard hook 被延遲的機率。
- foreground process cache 從 120ms 拉長到 500ms，減少 hook 熱路徑反覆查 process。
- `ENABLE_HALF_FULL=0` 時，`Shift+Space` 不再觸發半全形切換。
- `STARTUP_DEFAULT_UCL=0` 時，啟動後會套用英模式。
- 移除 C# 版不需要的 `dist` 目錄，開發輸出改以 `bin\Debug` / `bin\Release` 為準。
- tray menu 改在 `ContextMenu.Popup` 前即時重建，避免右下角選單狀態慢半拍才更新。
- tray icon 左鍵也可打開同一份選單，右鍵維持既有托盤選單行為。
- Unicode `SendInput` 由整串一次送出改為逐字送出，貼近 Python 版 `SendKeysCtypes` 的出字節奏。
- 低依賴說明改為「主程式無 NuGet / 無 DLL 合併；TSF Bridge 為選配外掛 DLL」。

### Fixed

- 主浮動視窗改套用 `WS_EX_TOOLWINDOW` 並移除 `WS_EX_APPWINDOW`，避免按 Alt+Tab 時出現肥米輸入法視窗。
- low-level keyboard hook 的前段 App 判斷改走輕量 process name 查詢，不再每鍵讀完整視窗標題或 `Process.MainModule`，降低剛切入 Notepad++ 等 App 時短暫卡住的機率。
- 修正 `CTRL_SP=1` 時 Shift 放開不會清掉 `flag_is_shift_down`，造成後續輸入像 Shift 黏住。
- low-level keyboard hook 支援 `WM_SYSKEYDOWN` / `WM_SYSKEYUP`，避免 Alt/系統組合鍵流程漏掉 keyup。
- 一般出字改成在 low-level keyboard hook 回傳後才送出，降低 Notepad++ / Scintilla 編輯區因同步 `SendInput` 重入而卡頓的機率。
- 延後送字時改為先同步清候選與輸入狀態，只延後真正輸出，避免快速接第二字時被上一字送出流程清掉狀態。
- Unicode `SendInput` 加上肥米專用 `dwExtraInfo` 標記，hook 只放行肥米自己的 injected event；送字期間的真人按鍵不再穿透成英文。
- keyboard hook 超過 20ms 會節流寫入 `UCLLIU_performance.log`，方便追 CPU high loading 下的卡頓來源。
- 輸入中的 label repaint 與短模式欄寬調整改排到 UI queue，hook 內只保留候選狀態計算，降低 Notepad++ 高負載漏字根的機率。
- Shift 單鍵切換英肥加入時間保護，只有短時間乾淨 tap 才切換，避免高負載下 Shift 延遲誤判導致 Notepad++ 跳英。
- 打字音效的 wav 音量快取與檔案準備移到背景執行緒，降低第一次按鍵或切換時卡 UI 的機會。
- 打字音效改為預載 wav 到記憶體並重用播放 handle，熱路徑不再每鍵建立 `SoundPlayer`、`PlaySync()` 或查檔案 timestamp。
- 打字音效播放改用 `winmm.dll` 的 `waveOut` one-shot，每次按鍵使用獨立播放 handle，避免連打時前一個聲音被截斷。
- 程式自己送字時會先跳過 hook 處理，避免不必要的 foreground process 查詢。
- 修正 `,,,x` / `,,,z` 框選轉換流程，收斂為 Python 版同樣的「清剪貼簿 -> `Ctrl+C` -> retry 讀剪貼簿」路徑，並延後到 keyboard hook 回傳後執行，避免讀到舊剪貼簿或尾鍵繼續流入目標視窗。
- 補回 Python 版後期 `uclcode_rr` 字根反查 hash，`,,,x` 解算數字候選碼時可直接 O(1) 查表。
- 修正新版 `pinyi.txt` 同音字候選會把注音碼或注音符號混到第 0 候選的問題，並保留舊版 `pinyi.txt` 相容。
- 補齊新版 `pinyi.txt` 的反向注音表，出字後可依設定顯示讀音。
- Notepad++ 不列入預設貼上模式，也不再預設走 `WM_CHAR`，先回到逐字 Unicode `SendInput` 驗證 Python-style 出字手感。
- 補上 Notepad++ 相容註記：自動完成 popup 可能攔截 Scintilla 按鍵/焦點流程，關閉自動完成後逐字 `SendInput` 可正常打字。
- 修正「顯示短根」只改記憶體狀態、不會寫回 `UCLLIU.ini` 的問題；啟動時也會正確套用 `SP` 設定。
- TSF Bridge pipe 會先嘗試 foreground PID 專用 pipe，再退回全域 pipe；預設 timeout 80ms，避免 TSF context 不存在時拖住一般出字。

### Verification

- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj`
- `MSBuild.exe uclliu.sln /t:Rebuild /p:Configuration=Debug /p:Platform="Any CPU"`

---

## 2026-05-25 - README/CHANGELOG 現代化

### Documentation

- 現代化 `README.md`，改成快速開始、目前狀態、出字模式、與 Python 版差異、開發驗證等章節。
- 新增本檔，將 C# 版近期追功能獨立整理，避免 README 繼續混入大量歷史流水帳。

---

## 2026-05-25 - Unicode SendInput 出字

### Added

- 新增 `TextOutput.cs`：
  - `UnicodeSendInputOutput`
  - `ClipboardPasteOutput`
  - `TextOutputRouter`
- 新增核心測試：
  - Unicode SendInput key down/up 事件建立
  - surrogate pair 保留
  - 剪貼簿貼上失敗後還原
  - 出字策略選擇

### Changed

- `DEFAULT` 正常出字模式改為優先使用 Unicode `SendInput`。
- 右下角選單標示為「正常出字模式（Unicode）」。
- 剪貼簿貼上流程集中封裝，加入 retry、短暫等待與 try/finally 還原。
- 出字失敗時保留 fallback，避免單一策略失敗造成無法出字。

### Verification

- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj`
- `dotnet msbuild uclliu.sln ...` 仍受限本機缺 .NET Framework 4.5.2 Developer Pack。

---

## 2026-05-25 - 自定詞庫

### Added

- 新增 `CustomDictionaryStore.cs`，支援 `custom.json` 載入、儲存、字根驗證與合併。
- 新增 `CustomDictionaryForm.cs`，提供自定詞庫視窗。
- 右下角選單加入「自定詞庫」。
- 新增 `,,,BOX` 開啟自定詞庫。
- 自定詞庫視窗改為單例，已開啟時聚焦。

### Changed

- `liu.json` 載入後會自動合併同目錄 `custom.json`。
- 儲存自定詞庫後可立即重載字根。
- 反查字根快取會在重載時清空並重建。

### Verification

- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj`
- `CustomDictionaryForm.cs` + `CustomDictionaryStore.cs` 以臨時 `net10.0-windows` WinForms 專案編譯通過。

---

## 2026-05-25 - 轉檔與 UI 熱路徑降載

### Added

- 新增 `GOALS.md`，將 C# 版追 Python 版功能拆成小輪次。
- 新增 `LiuTableConverter.cs`：
  - `liu.cin -> liu.json`
  - `liu-uni.tab -> liu.cin -> liu.json`
  - 啟動時缺 `liu.json` 可自動解算
- 新增 `UiLayoutCalculator.cs`。
- 新增 `tools/UclLiuCoreTests`，讓核心轉檔與 UI 計算可用 .NET SDK 驗證。

### Changed

- 預設 debug 關閉，降低 keyboard hook 熱路徑輸出負擔。
- 短版模式更新候選字時減少整個 UI 重算。
- `getForegroundWindowProcessInfo()` 加入短暫 cache，降低每次按鍵查 process 的成本。

### Verification

- `dotnet run --project tools\UclLiuCoreTests\UclLiuCoreTests.csproj`
- 完整 `uclliu.sln` build 受限本機缺 .NET Framework 4.5.2 Developer Pack。

---

## 2019-12-15 - v0.1

### Added

- 初版 C# / WinForms 肥米輸入法。
- 目標功能約對齊當時 Python 版 UCL_LIU 1.25。
