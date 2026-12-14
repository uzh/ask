-- Runs once, when the database volume is created: remove the db-mariadb volume after changing it.
-- `development` is created by the image (MYSQL_DATABASE). The tests use the dedicated `ask_test`,
-- because their setup drops every table of the database.
CREATE DATABASE IF NOT EXISTS `ask_test`;
GRANT ALL ON `ask_test`.* TO 'admin'@'%';

-- One user per role. The tests also run with the single all-rights user `admin`; these make the
-- "which user ran it" checks meaningful and catch statements a role is not granted.
CREATE USER IF NOT EXISTS 'ask_reader'@'%' IDENTIFIED BY 'reader';
CREATE USER IF NOT EXISTS 'ask_writer'@'%' IDENTIFIED BY 'writer';
CREATE USER IF NOT EXISTS 'ask_migrator'@'%' IDENTIFIED BY 'migrator';

GRANT SELECT ON `development`.* TO 'ask_reader'@'%';
GRANT SELECT ON `ask_test`.* TO 'ask_reader'@'%';
-- Row grants only, the same as QLU's `app` user in production.
GRANT SELECT, INSERT, UPDATE, DELETE ON `development`.* TO 'ask_writer'@'%';
GRANT SELECT, INSERT, UPDATE, DELETE ON `ask_test`.* TO 'ask_writer'@'%';
GRANT ALL ON `development`.* TO 'ask_migrator'@'%';
GRANT ALL ON `ask_test`.* TO 'ask_migrator'@'%';
