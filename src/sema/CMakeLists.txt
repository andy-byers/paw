
add_library(paw_sema STATIC)
target_sources(paw_sema
    PUBLIC  coerce.h
            impl.h
            resolver.h
            solve.h
            trait.h
            unify.h
    PRIVATE coerce.c
            collect_items.c
            impl.c
            import.c
            lower_ast.c
            lower_type.c
            resolver.c
            solve.c
            trait.c
            typeck.c
            unify.c)

target_link_libraries(paw_sema
    PRIVATE paw_common
            paw_config)
