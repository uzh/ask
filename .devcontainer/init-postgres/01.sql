-- Runs (via psql) only when the volume is created: remove the db-postgres volume after changing
-- it. The image creates `development` (POSTGRES_DB). The tests use `ask_test`: their setup drops
-- every table.
CREATE DATABASE ask_test;

-- One user per role, besides the all-rights `root`: they make the "which user ran it" checks
-- meaningful and catch statements a role is not granted.
CREATE ROLE ask_reader LOGIN PASSWORD 'reader';
CREATE ROLE ask_writer LOGIN PASSWORD 'writer';
CREATE ROLE ask_migrator LOGIN PASSWORD 'migrator';

-- Grants are per database. Default privileges cover tables created later by the owner and
-- (FOR ROLE) by the migrator, which runs the migrations.
\connect development
GRANT USAGE ON SCHEMA public TO ask_reader, ask_writer;
GRANT USAGE, CREATE ON SCHEMA public TO ask_migrator;
ALTER DEFAULT PRIVILEGES IN SCHEMA public GRANT SELECT ON TABLES TO ask_reader;
ALTER DEFAULT PRIVILEGES IN SCHEMA public GRANT SELECT, INSERT, UPDATE, DELETE ON TABLES TO ask_writer;
ALTER DEFAULT PRIVILEGES IN SCHEMA public GRANT USAGE, SELECT ON SEQUENCES TO ask_writer;
ALTER DEFAULT PRIVILEGES IN SCHEMA public GRANT ALL ON TABLES TO ask_migrator;
ALTER DEFAULT PRIVILEGES FOR ROLE ask_migrator IN SCHEMA public GRANT SELECT ON TABLES TO ask_reader;
ALTER DEFAULT PRIVILEGES FOR ROLE ask_migrator IN SCHEMA public GRANT SELECT, INSERT, UPDATE, DELETE ON TABLES TO ask_writer;
ALTER DEFAULT PRIVILEGES FOR ROLE ask_migrator IN SCHEMA public GRANT USAGE, SELECT ON SEQUENCES TO ask_writer;

\connect ask_test
GRANT USAGE ON SCHEMA public TO ask_reader, ask_writer;
GRANT USAGE, CREATE ON SCHEMA public TO ask_migrator;
ALTER DEFAULT PRIVILEGES IN SCHEMA public GRANT SELECT ON TABLES TO ask_reader;
ALTER DEFAULT PRIVILEGES IN SCHEMA public GRANT SELECT, INSERT, UPDATE, DELETE ON TABLES TO ask_writer;
ALTER DEFAULT PRIVILEGES IN SCHEMA public GRANT USAGE, SELECT ON SEQUENCES TO ask_writer;
ALTER DEFAULT PRIVILEGES IN SCHEMA public GRANT ALL ON TABLES TO ask_migrator;
ALTER DEFAULT PRIVILEGES FOR ROLE ask_migrator IN SCHEMA public GRANT SELECT ON TABLES TO ask_reader;
ALTER DEFAULT PRIVILEGES FOR ROLE ask_migrator IN SCHEMA public GRANT SELECT, INSERT, UPDATE, DELETE ON TABLES TO ask_writer;
ALTER DEFAULT PRIVILEGES FOR ROLE ask_migrator IN SCHEMA public GRANT USAGE, SELECT ON SEQUENCES TO ask_writer;
