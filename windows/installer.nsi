; XIDE for Windows: installer (built by windows/build.sh with makensis).
;
; Installs per user (no administrator rights) into
; %LOCALAPPDATA%\Programs\XIDE, with a Start menu entry, an optional
; desktop shortcut and an "Open in XIDE" entry on folders in Explorer.
;
; build.sh passes: /DVERSION=x.y.z /DSTAGE=<bundle dir> /DOUTFILE=<exe>

Target amd64-unicode
SetCompressor /SOLID lzma
RequestExecutionLevel user

!include "MUI2.nsh"

Name "XIDE ${VERSION}"
OutFile "${OUTFILE}"
InstallDir "$LOCALAPPDATA\Programs\XIDE"
InstallDirRegKey HKCU "Software\XIDE" "InstallDir"
BrandingText "XIDE ${VERSION} - GNU Emacs inside"

!define UNINST_KEY "Software\Microsoft\Windows\CurrentVersion\Uninstall\XIDE"

!define MUI_ICON "${STAGE}\xide\xide.ico"
!define MUI_UNICON "${STAGE}\xide\xide.ico"
!define MUI_ABORTWARNING
!define MUI_FINISHPAGE_RUN "$INSTDIR\XIDE.exe"
!define MUI_FINISHPAGE_RUN_TEXT "Start XIDE"

!insertmacro MUI_PAGE_WELCOME
!insertmacro MUI_PAGE_LICENSE "${LICENSE}"
!insertmacro MUI_PAGE_COMPONENTS
!insertmacro MUI_PAGE_DIRECTORY
!insertmacro MUI_PAGE_INSTFILES
!insertmacro MUI_PAGE_FINISH
!insertmacro MUI_UNPAGE_CONFIRM
!insertmacro MUI_UNPAGE_INSTFILES
!insertmacro MUI_LANGUAGE "English"
!insertmacro MUI_LANGUAGE "SimpChinese"

VIProductVersion "${VERSION}.0"
VIAddVersionKey /LANG=${LANG_ENGLISH} "ProductName" "XIDE"
VIAddVersionKey /LANG=${LANG_ENGLISH} "FileDescription" "XIDE installer"
VIAddVersionKey /LANG=${LANG_ENGLISH} "FileVersion" "${VERSION}"
VIAddVersionKey /LANG=${LANG_ENGLISH} "ProductVersion" "${VERSION}"
VIAddVersionKey /LANG=${LANG_ENGLISH} "LegalCopyright" "GNU Emacs: Free Software Foundation, GPLv3"

Section "XIDE and GNU Emacs" SecMain
  SectionIn RO
  ; An older bundle's files must not linger (stale .el would shadow new ones).
  RMDir /r "$INSTDIR\emacs"
  RMDir /r "$INSTDIR\xide"
  SetOutPath "$INSTDIR"
  File /r "${STAGE}\*.*"

  CreateDirectory "$SMPROGRAMS\XIDE"
  CreateShortcut "$SMPROGRAMS\XIDE\XIDE.lnk" "$INSTDIR\XIDE.exe" "" "$INSTDIR\XIDE.exe" 0
  CreateShortcut "$SMPROGRAMS\XIDE\Emacs (with XIDE keys).lnk" "$INSTDIR\emacs\bin\runemacs.exe"
  CreateShortcut "$SMPROGRAMS\XIDE\Uninstall XIDE.lnk" "$INSTDIR\Uninstall.exe"

  WriteRegStr HKCU "Software\XIDE" "InstallDir" "$INSTDIR"
  WriteUninstaller "$INSTDIR\Uninstall.exe"
  WriteRegStr HKCU "${UNINST_KEY}" "DisplayName" "XIDE"
  WriteRegStr HKCU "${UNINST_KEY}" "DisplayVersion" "${VERSION}"
  WriteRegStr HKCU "${UNINST_KEY}" "Publisher" "XIDE"
  WriteRegStr HKCU "${UNINST_KEY}" "DisplayIcon" "$INSTDIR\XIDE.exe"
  WriteRegStr HKCU "${UNINST_KEY}" "InstallLocation" "$INSTDIR"
  WriteRegStr HKCU "${UNINST_KEY}" "UninstallString" '"$INSTDIR\Uninstall.exe"'
  WriteRegDWORD HKCU "${UNINST_KEY}" "NoModify" 1
  WriteRegDWORD HKCU "${UNINST_KEY}" "NoRepair" 1
SectionEnd

Section "Desktop shortcut" SecDesktop
  CreateShortcut "$DESKTOP\XIDE.lnk" "$INSTDIR\XIDE.exe" "" "$INSTDIR\XIDE.exe" 0
SectionEnd

Section "$\"Open in XIDE$\" on folders in Explorer" SecExplorer
  ; on a folder
  WriteRegStr HKCU "Software\Classes\Directory\shell\XIDE" "" "Open in XIDE"
  WriteRegStr HKCU "Software\Classes\Directory\shell\XIDE" "Icon" "$INSTDIR\XIDE.exe"
  WriteRegStr HKCU "Software\Classes\Directory\shell\XIDE\command" "" '"$INSTDIR\XIDE.exe" "%V"'
  ; on the empty space inside a folder
  WriteRegStr HKCU "Software\Classes\Directory\Background\shell\XIDE" "" "Open in XIDE"
  WriteRegStr HKCU "Software\Classes\Directory\Background\shell\XIDE" "Icon" "$INSTDIR\XIDE.exe"
  WriteRegStr HKCU "Software\Classes\Directory\Background\shell\XIDE\command" "" '"$INSTDIR\XIDE.exe" "%V"'
SectionEnd

LangString DESC_Main ${LANG_ENGLISH} "XIDE with its own copy of GNU Emacs ${EMACS_VERSION}."
LangString DESC_Main ${LANG_SIMPCHINESE} "XIDE 及其自带的 GNU Emacs ${EMACS_VERSION}。"
LangString DESC_Desktop ${LANG_ENGLISH} "A XIDE shortcut on the desktop."
LangString DESC_Desktop ${LANG_SIMPCHINESE} "在桌面放一个 XIDE 快捷方式。"
LangString DESC_Explorer ${LANG_ENGLISH} "Right-click a folder in Explorer to open it as a XIDE project."
LangString DESC_Explorer ${LANG_SIMPCHINESE} "在资源管理器中右键文件夹，作为 XIDE 项目打开。"

!insertmacro MUI_FUNCTION_DESCRIPTION_BEGIN
  !insertmacro MUI_DESCRIPTION_TEXT ${SecMain} $(DESC_Main)
  !insertmacro MUI_DESCRIPTION_TEXT ${SecDesktop} $(DESC_Desktop)
  !insertmacro MUI_DESCRIPTION_TEXT ${SecExplorer} $(DESC_Explorer)
!insertmacro MUI_FUNCTION_DESCRIPTION_END

Section "Uninstall"
  ; Your agents and settings (in %APPDATA% / your profile) are left alone.
  RMDir /r "$INSTDIR\emacs"
  RMDir /r "$INSTDIR\xide"
  Delete "$INSTDIR\XIDE.exe"
  Delete "$INSTDIR\README.txt"
  Delete "$INSTDIR\Uninstall.exe"
  RMDir "$INSTDIR"
  RMDir /r "$LOCALAPPDATA\XIDE"
  Delete "$DESKTOP\XIDE.lnk"
  RMDir /r "$SMPROGRAMS\XIDE"
  DeleteRegKey HKCU "Software\Classes\Directory\shell\XIDE"
  DeleteRegKey HKCU "Software\Classes\Directory\Background\shell\XIDE"
  DeleteRegKey HKCU "${UNINST_KEY}"
  DeleteRegKey HKCU "Software\XIDE"
SectionEnd
