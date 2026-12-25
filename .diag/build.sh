#!/bin/bash
# build.sh name opt lto eh extra
set -e
name=$1 opt=$2 lto=$3 eh=$4 extra=$5
mkdir -p out obj
flags="-std=c++23 $opt $eh $extra -DNDEBUG -Icyacas/libyacas/include -Icyacas/libyacas_mp/include -Ibuildcfg/include"
[ "$lto" = lto ] && flags="$flags -flto=thin"
ls cyacas/libyacas/src/*.cpp cyacas/libyacas_mp/src/*.cpp .diag/engine.cpp | xargs -P4 -I{} sh -c "em++ $flags -c {} -o obj/\$(basename {} .cpp).o"
em++ $flags obj/*.o -o out/$name.js --no-entry -sMODULARIZE -sEXPORT_NAME=createE -sENVIRONMENT=web,worker,node -sALLOW_MEMORY_GROWTH=1 -sSTACK_SIZE=256KB -sEXPORTED_FUNCTIONS=_malloc,_free -sEXPORTED_RUNTIME_METHODS=UTF8ToString,stringToNewUTF8 --embed-file scripts@/scripts
ls -la out
