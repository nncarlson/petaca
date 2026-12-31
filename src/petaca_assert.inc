! NDEBUG disables ASSERT. INSIST always checks its condition.
#ifdef NDEBUG
# define ASSERT(condition) !! assert( condition )
#else
# define ASSERT(condition) if(.not.(condition)) call petaca_assert(__FILE__,__LINE__)
#endif

#define INSIST(condition) if(.not.(condition)) call petaca_assert(__FILE__,__LINE__)
