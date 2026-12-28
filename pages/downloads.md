---
title: Download yacas 1.9.1
description: Yacas for Debian, Ubuntu, Windows, macOS and Java, and its source code.
teaser: The current version was released in July 2020. Not every system has a package of it, so the table says which version you get.
permalink: /getting_started/downloads/
---
To try yacas without installing it, open [yacas online]({{ site.online }}).

| System | Version | Get it | What is in it |
|---|---|---|---|
| Debian 13 or newer | 1.9.1 | `sudo apt install yacas` | console |
| Ubuntu 18.04 and 20.04 | 1.9.2 | [package archive](#ubuntu) | console, graphical interface, Jupyter kernel |
| Windows 7 or newer, 64-bit | 1.8.0 | [.zip]({{ site.source_code }}/releases/download/v1.8.0/yacas-1.8.0-win64.zip), 74 MB | console, graphical interface |
| macOS | 1.6.1 | [.pkg]({{ site.source_code }}/releases/download/v1.6.1/yacas-1.6.1-macOS.pkg), 37 MB | console, graphical interface |
| Any system with Java | 1.9.1 | [.jar]({{ site.source_code }}/releases/download/v1.9.1/yacas-1.9.1.jar), 0.5 MB | console |
| Source code | 1.9.1 | [.tar.gz]({{ site.source_code }}/archive/v1.9.1.tar.gz) or [.zip]({{ site.source_code }}/archive/v1.9.1.zip) | everything |
{: .versions}

On Windows, unpack the archive and start `yacas-gui.exe` or `yacas.exe` in the folder `bin`. The Java version starts with

```
java -jar yacas-1.9.1.jar
```

## Ubuntu

The package archive has packages for Ubuntu 18.04 and 20.04 only. On other versions, build the [development version](#development-version) or take the Java version. The packages of Ubuntu itself, up to 24.10, have the much older yacas 1.3.6.

```
sudo add-apt-repository ppa:teoretyk/yacas
sudo apt-get update
sudo apt-get install yacas-console
```

Install `yacas-gui` for the graphical interface, `yacas-kernel` for Jupyter, and `yacas-dev` to use the library in your own programs.

## Development version

It has everything described under [In the next version](/#next). To build the console, you need Git, CMake and a compiler for C++23.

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
| 1.8.0 | October 2019 | [release page]({{ site.source_code }}/releases/tag/v1.8.0) | [what changed](/release_1.8.0/) |
| 1.7.0 | June 2019 | [release page]({{ site.source_code }}/releases/tag/v1.7.0) | [what changed](/release_1.7.0/) |
| 1.6.1 | November 2016 | [release page]({{ site.source_code }}/releases/tag/v1.6.1) | [what changed](/release_1.6.1/) |
| 1.5.0 | May 2016 | [release page]({{ site.source_code }}/releases/tag/v1.5.0) | [what changed](/release_1_5_0/) |
| 1.4.2 | March 2016 | [release page]({{ site.source_code }}/releases/tag/v1.4.2) | |
| 1.4.0 | February 2016 | [release page]({{ site.source_code }}/releases/tag/v1.4.0) | [what changed](/release_1_4_0/) |
| 1.3.6 | November 2014 | [SourceForge](https://sourceforge.net/projects/yacas/files/) | |

Yagy, the graphical interface before it became part of yacas 1.6.0, has [its own releases](https://github.com/grzegorzmazur/yagy/releases).
