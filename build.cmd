@echo off
rem Tests and builds Plugin Studio for Windows; "build.cmd app" makes only the program, "build.cmd run" starts it. Needs scala-cli and a full JDK 25 in JAVA_HOME; the setup program needs WiX Toolset 3.
setlocal
cd /d "%~dp0" || exit /b 1
where scala-cli >nul 2>nul || (echo Install scala-cli first: https://scala-cli.virtuslab.org/install & exit /b 1)
if not exist "%JAVA_HOME%\bin\jpackage.exe" (echo JAVA_HOME must point to a full JDK 25 & exit /b 1)
if not "%1"=="run" if not "%1"=="app" (where candle >nul 2>nul || (echo WiX 3 not found, so no setup program can be made. Install it, or use: build.cmd app & exit /b 1))
set FX=--dep org.openjfx:javafx-controls:27.0.1.1,classifier=win --dep org.openjfx:javafx-graphics:27.0.1.1,classifier=win --dep org.openjfx:javafx-base:27.0.1.1,classifier=win
if "%1"=="run" (call scala-cli run . --jvm system --server=false %FX% & exit /b)
call scala-cli test . --jvm system --server=false %FX% || exit /b 1
if not defined STUDIO_VERSION set STUDIO_VERSION=1.0.0
if not exist release\input mkdir release\input
call scala-cli --power package . --assembly --jvm system --server=false %FX% -o release\input\studio.jar --force || exit /b 1
if exist release\PluginStudio (echo Move or delete release\PluginStudio, then build again & exit /b 1)
"%JAVA_HOME%\bin\jpackage.exe" --type app-image --name PluginStudio --app-version "%STUDIO_VERSION%" --icon native\icon.ico --dest release --input release\input --main-jar studio.jar --main-class studio.Main --add-modules java.desktop,java.logging,java.prefs,java.management,jdk.unsupported,jdk.compiler --java-options "--enable-native-access=ALL-UNNAMED" || exit /b 1
if "%1"=="app" (echo Built without the setup program: "%cd%\release\PluginStudio" & exit /b 0)
"%JAVA_HOME%\bin\jpackage.exe" --type exe --name PluginStudio --app-version "%STUDIO_VERSION%" --vendor aivrelon --description "aivrelon Plugin Studio" --app-image release\PluginStudio --dest release\setup --win-per-user-install --win-dir-chooser --win-menu --win-menu-group aivrelon --win-shortcut --win-upgrade-uuid b1c7a0f4-3d58-4f7e-9a16-2e8d5c94f071 || exit /b 1
move /y "release\setup\PluginStudio-%STUDIO_VERSION%.exe" release\plugin-studio-setup.exe >nul || (echo The setup program could not be moved to release\plugin-studio-setup.exe & exit /b 1)
if not exist release\plugin-studio-setup.exe (echo The setup program was not made & exit /b 1)
echo Built: "%cd%\release\plugin-studio-setup.exe"
