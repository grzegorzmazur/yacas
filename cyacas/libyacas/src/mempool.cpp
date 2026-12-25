#include "yacas/mempool.h"

#include <mutex>
#include <new>

namespace {
    // protects the lists of recycled blocks
    std::mutex mutex;

    constexpr std::size_t blocks_in_chunk = 4096;
}

MemPool::Block* MemPool::Refill(std::size_t aBlockSize, Block*& aRecycled)
{
    {
        const std::lock_guard<std::mutex> lock(mutex);

        if (aRecycled) {
            Block* blocks = aRecycled;
            aRecycled = nullptr;
            return blocks;
        }
    }

    // never given back to the system, the blocks are used again
    char* chunk =
        static_cast<char*>(::operator new(blocks_in_chunk * aBlockSize));

    Block* blocks = nullptr;
    for (std::size_t i = blocks_in_chunk; i-- > 0;)
        blocks = ::new (chunk + i * aBlockSize) Block{blocks};

    return blocks;
}

void MemPool::Recycle(Block* aBlocks, Block*& aRecycled) noexcept
{
    if (!aBlocks)
        return;

    Block* last = aBlocks;
    while (last->next)
        last = last->next;

    const std::lock_guard<std::mutex> lock(mutex);

    last->next = aRecycled;
    aRecycled = aBlocks;
}
