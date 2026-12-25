#!/bin/bash
# build.sh name stack
set -e
name=$1 stack=$2
mkdir -p out obj
flags="-std=c++23 -O3 -fwasm-exceptions -DNDEBUG -Icyacas/libyacas/include -Icyacas/libyacas_mp/include -Ibuildcfg/include -flto=thin"
ls cyacas/libyacas/src/*.cpp cyacas/libyacas_mp/src/*.cpp .diag/engine.cpp | xargs -P4 -I{} sh -c "em++ $flags -c {} -o obj/\$(basename {} .cpp).o"
em++ $flags obj/*.o -o out/$name.js --no-entry -sJSPI -sJSPI_EXPORTS=yacas_run_suspended,yacas_run_queued -sMODULARIZE -sEXPORT_NAME=createE -sENVIRONMENT=web,worker,node -sALLOW_MEMORY_GROWTH=1 -sSTACK_SIZE=$stack -sEXPORTED_FUNCTIONS=_malloc,_free -sEXPORTED_RUNTIME_METHODS=UTF8ToString,stringToNewUTF8 --embed-file scripts@/scripts
ls -la out
