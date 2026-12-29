# folio makes journal files presentable

This project started as a Ruby experiment. I have since abandoned that for Guile, which is much more fun.

Next steps: extract data types into prelude & postings, then isolate prelude directives from posting directives, then assert types & data.

Incidentally, that made the first partition clear. `prelude?` to determine if a given ledger directive belongs to the set of temporal postings, or if it defines details about the document as a whole.

Note: I have deliberately avoided including any directives in the ledger format which are shorthands that change the intention of later directives; those feel like an unnecessary abstraction when we have modern technology. Being just a bit more verbose in each individual posting & directive just makes for a much more comfortable time parsing & validating the document.

(At some point, I may actually just give up & start supporting sexps for things like defining all the accounts. I don't have time for some of this!)

## Development requirements

- guile-3.0
- devenv

I use `devenv` to manage my setup & make sure that the local sources can be loaded in Guile.

## Feature roadmap

The primary goal of the project at the moment is to make ledger files readable after having new postings dumped on them. To that end, I've implemented parsing & now comparators, so I can enable sorting of incoming transactions.

Once I have transaction sorting implemented, I mean to move on to writing the files, because that'll be the next fun thing, aligning columns.

After printing, implement reference hash. Use this as a driving force to implement the transaction data structure in full, since it'll be that structure's reference hash.

### testing & CI

The Scheme files in `folio/test` are all standalone scripts that can also be run through `./test/runner.scm` as a script for CI use. Some next steps for the project there are setting up automated testing on push, ideally figuring out how to make use of Guix to turn that into a one-click/one-command action. There's a partial guix script, but I found it was getting in the way of my primary goal, so it's on hold.

## Musings on a future Scheme-derived format

I've been wanting journal entries in a ledger for a while, as a way to record comments or notes about transactions in a more meaningful way than just comments. Dated journal entries, though, especially being able to order them by something, would be useful.

Normalized reference hash for journal entries that can be used to look them up (potential annotation for sorted ones as an intermediate step)
