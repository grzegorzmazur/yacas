---
title: Download yacas 26.12.0
description: Yacas for Windows, macOS, Ubuntu and Java, and its source code.
teaser: The current version was released in December 2026.
permalink: /getting_started/downloads/
---
To try yacas without installing it, open [yacas online]({{ site.online }}).

| System | Console and Jupyter kernel | Graphical interface |
|---|---|---|
| Windows 10 or newer, 64-bit | [.zip]({{ site.source_code }}/releases/download/v{{ site.version }}/yacas-{{ site.version }}-win64.zip) | [.zip]({{ site.source_code }}/releases/download/v{{ site.version }}/yacas-gui-{{ site.version }}-win64.zip) |
| macOS 13.3 or newer, Apple and Intel processors | [.pkg]({{ site.source_code }}/releases/download/v{{ site.version }}/yacas-{{ site.version }}-macos.pkg) | [.dmg]({{ site.source_code }}/releases/download/v{{ site.version }}/yacas-gui-{{ site.version }}-macos.dmg) |
| Ubuntu 24.04, 26.04 and 26.10 | [see below](#ubuntu) | [see below](#ubuntu) |
| Any system with Java 11 | [.jar]({{ site.source_code }}/releases/download/v{{ site.version }}/yacas-{{ site.version }}.jar), only the console | |
| Source code | [.tar.gz]({{ site.source_code }}/releases/download/v{{ site.version }}/yacas-{{ site.version }}.tar.gz) | in the same archive |
{: .versions}

The [release page]({{ site.source_code }}/releases/tag/v{{ site.version }}) has all the files and their checksums. The graphical interface can [lose a notebook when it saves it]({{ site.source_code }}/issues/356), so don't rely on it for keeping your work yet.

## Windows

Unpack the archive anywhere and start `yacas.exe` in the folder `bin`, or `yacas-gui.exe` for the graphical interface. For Jupyter, open a command prompt in the folder of yacas and run

```
bin\xeus-yacas.exe install
```

Windows may warn that it doesn't know the publisher, because the programs aren't signed. Choose "More info" and "Run anyway".

## macOS

The packages aren't signed by Apple, so macOS refuses to open them with a click. Install the console and the Jupyter kernel in the Terminal:

```
sudo installer -pkg ~/Downloads/yacas-{{ site.version }}-macos.pkg -target /
```

Then `yacas` starts the console, and Jupyter offers yacas for new notebooks. For the graphical interface, drag `yacas-gui` from the disk image to Applications and run

```
xattr -dr com.apple.quarantine /Applications/yacas-gui.app
```

## Ubuntu

This gets the packages for your version of Ubuntu and installs the console, the Jupyter kernel and the manual, instead of the older yacas of Ubuntu if you have it:

```
. /etc/os-release
for package in common_:all doc_:all console_:amd64 kernel_:amd64; do
    wget "{{ site.source_code }}/releases/download/v{{ site.version }}/yacas-${package%:*}{{ site.version }}-1.ubuntu$VERSION_ID.1_${package#*:}.deb"
done
sudo apt install ./yacas-*_{{ site.version }}-1.ubuntu*.deb
```

For the graphical interface get `yacas-gui`, and to use the library in your own programs `yacas-dev`, from the [release page]({{ site.source_code }}/releases/tag/v{{ site.version }}). On Debian, `sudo apt install yacas` installs the console of 1.9.1.

## Java

```
java -jar yacas-{{ site.version }}.jar
```

## Development version

To build the console, you need Git, CMake and a compiler for C++23.

```
git clone {{ site.source_code }}.git
cmake -S yacas -B build -DCMAKE_BUILD_TYPE=Release -DENABLE_CYACAS_GUI=OFF
cmake --build build
sudo cmake --install build
```

The graphical interface also needs Qt 6.4 or newer with Qt WebEngine; leave out the option which turns it off. The [notes on building]({{ site.source_code }}/blob/master/docs/getting_started/index.rst) have the other options, among them the Jupyter kernel and the Java version.

## Editing yacas code

There is [syntax highlighting for Visual Studio Code](/vscode-syntax-highlighting/).

## Older versions

The release pages have all files, and the news says what changed.

| Version | Released | Files | News |
|---|---|---|---|
| 1.9.1 | July 2020 | [release page]({{ site.source_code }}/releases/tag/v1.9.1) | [what changed](/release_1.9.1/) |
| 1.8.0 | October 2019 | [release page]({{ site.source_code }}/releases/tag/v1.8.0) | [what changed](/release_1.8.0/) |
| 1.7.0 | June 2019 | [release page]({{ site.source_code }}/releases/tag/v1.7.0) | [what changed](/release_1.7.0/) |
| 1.6.1 | November 2016 | [release page]({{ site.source_code }}/releases/tag/v1.6.1) | [what changed](/release_1.6.1/) |
| 1.5.0 | May 2016 | [release page]({{ site.source_code }}/releases/tag/v1.5.0) | [what changed](/release_1_5_0/) |
| 1.4.2 | March 2016 | [release page]({{ site.source_code }}/releases/tag/v1.4.2) | |
| 1.4.0 | February 2016 | [release page]({{ site.source_code }}/releases/tag/v1.4.0) | [what changed](/release_1_4_0/) |
| 1.3.6 | November 2014 | [SourceForge](https://sourceforge.net/projects/yacas/files/) | |

Yagy, the graphical interface before it became part of yacas 1.6.0, has [its own releases](https://github.com/grzegorzmazur/yagy/releases).
