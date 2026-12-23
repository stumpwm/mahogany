#ifndef CLEANUP_H
#define CLEANUP_H

/**
 * Declare fn_cleanup, which frees a variable with fn when it goes out of scope:
 *
 *     [[gnu::cleanup(fn_cleanup)]] type *var = ...;
 **/
#define HRT_DECLARE_CLEANUP(type, fn) void fn##_cleanup(type **ptr)

/**
 * Define fn_cleanup, declared with HRT_DECLARE_CLEANUP, or prefixed with static
 * when only used in one file.
 *
 * fn must accept nullptr.
 **/
#define HRT_DEFINE_CLEANUP(type, fn)                                           \
    void fn##_cleanup(type **ptr) {                                            \
        fn(*ptr);                                                              \
    }

/**
 * Free a pointer of any type when it goes out of scope:
 *
 *     [[gnu::cleanup(free_cleanup)]] type *var = ...;
 **/
void free_cleanup(void *ptr);

/**
 * Used to return a pointer by avoiding the cleanup, or passing it to a variable
 * that outlives its scope, useful when freeing a pointer in the error paths.
 * It "steals" the ownership of the value.
 **/
#define hrt_steal(ptr)                                                         \
    ({                                                                         \
        typeof(ptr) hrt_steal_value_ = (ptr);                                  \
        (ptr)                        = nullptr;                                \
        hrt_steal_value_;                                                      \
    })

#endif
