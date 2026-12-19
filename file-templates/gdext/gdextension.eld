(nil
 '(setq rel-base-dir (skeleton-read "Relative Base Dir: ")
	lib-name (skeleton-read "Lib Name: ")
	entry-symbol (skeleton-read "Entry Symbol: "))

 "[configuration]

entry_symbol = \""entry-symbol"\"
compatibility_minimum = \"4.1\"
reloadable = true

[libraries]
"



"
macos.debug = \""rel-base-dir"/lib"lib-name".macos.template_debug.dylib\"
macos.release = \""rel-base-dir"/lib"lib-name".macos.template_release.dylib\"
windows.debug.x86_32 = \""rel-base-dir"/"lib-name".windows.template_debug.x86_32.dll\"
windows.release.x86_32 = \""rel-base-dir"/"lib-name".windows.template_release.x86_32.dll\"
windows.debug.x86_64 = \""rel-base-dir"/"lib-name".windows.template_debug.x86_64.dll\"
windows.release.x86_64 = \""rel-base-dir"/"lib-name".windows.template_release.x86_64.dll\"
linux.debug.x86_64 = \""rel-base-dir"/lib"lib-name".linux.template_debug.x86_64.so\"
linux.release.x86_64 = \""rel-base-dir"/lib"lib-name".linux.template_release.x86_64.so\"
linux.debug.arm64 = \""rel-base-dir"/lib"lib-name".linux.template_debug.arm64.so\"
linux.release.arm64 = \""rel-base-dir"/lib"lib-name".linux.template_release.arm64.so\"
linux.debug.rv64 = \""rel-base-dir"/lib"lib-name".linux.template_debug.rv64.so\"
linux.release.rv64 = \""rel-base-dir"/lib"lib-name".linux.template_release.rv64.so\"")
