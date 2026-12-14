-- Runs once (via psql), when the database volume is created: remove the db-postgres volume after
-- changing it. `development` is created by the image (POSTGRES_DB). The tests use the dedicated
-- `ask_test`, because their setup drops every table of the database.
CREATE DATABASE ask_test;

-- One user per role. The tests also run with the single all-rights user `root`; these make the
-- "which user ran it" checks meaningful and catch statements a role is not granted.
CREATE ROLE ask_reader LOGIN PASSWORD 'reader';
CREATE ROLE ask_writer LOGIN PASSWORD 'writer';
CREATE ROLE ask_migrator LOGIN PASSWORD 'migrator';

-- Grants are per database. Default privileges cover the tables created later by the owner and,
-- through FOR ROLE, by the migrator, which is the role that runs the migrations.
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
