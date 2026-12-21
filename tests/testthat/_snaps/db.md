# state fields are validated

    Code
      store_set_entry_flag(store, "reader", "entry", "archived", TRUE)
    Condition
      Error in `store_set_entry_flag()`:
      ! `field` must be one of "starred" or "saved", not "archived".
