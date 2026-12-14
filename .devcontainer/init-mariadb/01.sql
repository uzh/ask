-- Runs only when the volume is created: remove the db-mariadb volume after changing it.
-- The image creates `development` (MYSQL_DATABASE). The tests use `ask_test`: their setup drops
-- every table.
CREATE DATABASE IF NOT EXISTS `ask_test`;
GRANT ALL ON `ask_test`.* TO 'admin'@'%';

-- One user per role, besides the all-rights `admin`: they make the "which user ran it" checks
-- meaningful and catch statements a role is not granted.
CREATE USER IF NOT EXISTS 'ask_reader'@'%' IDENTIFIED BY 'reader';
CREATE USER IF NOT EXISTS 'ask_writer'@'%' IDENTIFIED BY 'writer';
CREATE USER IF NOT EXISTS 'ask_migrator'@'%' IDENTIFIED BY 'migrator';

GRANT SELECT ON `development`.* TO 'ask_reader'@'%';
GRANT SELECT ON `ask_test`.* TO 'ask_reader'@'%';
-- Row grants only, like QLU's production `app` user.
GRANT SELECT, INSERT, UPDATE, DELETE ON `development`.* TO 'ask_writer'@'%';
GRANT SELECT, INSERT, UPDATE, DELETE ON `ask_test`.* TO 'ask_writer'@'%';
GRANT ALL ON `development`.* TO 'ask_migrator'@'%';
GRANT ALL ON `ask_test`.* TO 'ask_migrator'@'%';
