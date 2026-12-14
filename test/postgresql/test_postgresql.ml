(* ask's integration tests on PostgreSQL: POSTGRES_URL, and POSTGRES_WRITER_URL /
   POSTGRES_MIGRATOR_URL for the roles' own users (see the README). Without
   POSTGRES_URL the tests are skipped. *)

let env = "POSTGRES"

(* Exits before anything connects when the URL is unset. *)
let (_ : string) = Env.url env

module Suite = Suite.Make (struct
    let env = env
    let kind = Veins.Dialect.Postgresql

    module Db =
      Veins_postgresql.Pools.Make_with_options
        (struct
          let database () = Setup.database ~env Setup.label
          let database_pool_size = 5
        end)
        (struct
          let options = Setup.options
        end)

    module Db_single =
      Veins_postgresql.Pools.Make_with_options
        (struct
          let database () = Setup.database ~env Setup.single_label
          let database_pool_size = 1
        end)
        (struct
          let options = Setup.options
        end)

    module Db_wide =
      Veins_postgresql.Pools.Make_with_options
        (struct
          let database () = Setup.database ~env Setup.wide_label
          let database_pool_size = Setup.wide_pool_size
        end)
        (struct
          let options = Setup.options
        end)
  end)

let () = Suite.run "ask PostgreSQL"
