#ifndef YACAS_MEMPOOL_H
#define YACAS_MEMPOOL_H

#include <cstddef>

/// The slow part of FastAlloc: getting new blocks, and giving the free ones of
/// a thread to other threads when it ends.
class MemPool {
public:
    struct Block {
        Block* next;
    };

    /// Returns a list of free blocks.
    static Block* Refill(std::size_t aBlockSize, Block*& aRecycled);
    /// Adds a list of free blocks to those which Refill() returns first.
    static void Recycle(Block* aBlocks, Block*& aRecycled) noexcept;
};

/// Base class with operators new and delete that are faster than the default
/// ones. Every thread has a list of free blocks of its own, so that no locking
/// is needed. A block can be freed in another thread than the one which has
/// allocated it. It goes to the list of the thread that frees it.
template <typename T>
class FastAlloc {
public:
    static void* operator new(std::size_t)
    {
        static_assert(sizeof(T) >= sizeof(MemPool::Block));

        if (!_free) {
            RecycleAtThreadExit();
            _free = MemPool::Refill(sizeof(T), _recycled);
        }

        MemPool::Block* block = _free;
        _free = block->next;
        return block;
    }

    static void operator delete(void* p) noexcept
    {
        if (!_free)
            RecycleAtThreadExit();

        MemPool::Block* block = static_cast<MemPool::Block*>(p);
        block->next = _free;
        _free = block;
    }

private:
    static void RecycleAtThreadExit() noexcept
    {
        struct Recycler {
            ~Recycler()
            {
                MemPool::Recycle(_free, _recycled);
                _free = nullptr;
            }
        };

        static thread_local Recycler recycler;
        static_cast<void>(recycler);
    }

    // these have no destructors, so that objects can be deleted until the very
    // end of the program
    static thread_local constinit MemPool::Block* _free;
    static constinit MemPool::Block* _recycled;
};

template <typename T>
thread_local constinit MemPool::Block* FastAlloc<T>::_free = nullptr;

template <typename T>
constinit MemPool::Block* FastAlloc<T>::_recycled = nullptr;

#endif
