# folio makes journal files presentable

This project started as a Ruby experiment. I have since abandoned that for Guile, which is much more fun.

Next steps: extract data types into prelude & postings, then isolate prelude directives from posting directives, then assert types & data.

Incidentally, that made the first partition clear. `prelude?` to determine if a given ledger directive belongs to the set of temporal postings, or if it defines details about the document as a whole.

Note: I have deliberately avoided including any directives in the ledger format which are shorthands that change the intention of later directives; those feel like an unnecessary abstraction when we have modern technology. Being just a bit more verbose in each individual posting & directive just makes for a much more comfortable time parsing & validating the document.

(At some point, I may actually just give up & start supporting sexps for things like defining all the accounts. I don't have time for some of this!)

