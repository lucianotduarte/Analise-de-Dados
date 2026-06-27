/* view_todos_popntos*/

/* Delimitador alterado para ; */
/* A dimensionar controlos para DPI do ecrã: 100% */
/* A ligar a 192.168.1.158 via MariaDB or MySQL (TCP/IP), utilizador ruser, senha: Yes... */
SELECT CONNECTION_ID();
SHOW VARIABLES;
/* Changing character set from utf8mb4 to utf8mb4 */
/* Conjunto de caracteres: utf8mb4 */
SHOW /*!50002 GLOBAL */ STATUS;
SELECT NOW();
/* Ligado. ID de linha: 507551 */
/* Reading function definitions from C:\Program Files\HeidiSQL\functions-mariadb.ini */
SHOW TABLES FROM `information_schema`;
SHOW DATABASES;
/* A entrar na sessão "Unnamed" */
/* A dimensionar controlos para DPI do ecrã: 100% */
SELECT `DEFAULT_COLLATION_NAME` FROM `information_schema`.`SCHEMATA` WHERE `SCHEMA_NAME`='gbcartsar';
SHOW TABLE STATUS FROM `gbcartsar`;
SHOW FUNCTION STATUS WHERE Db = 'gbcartsar';
SHOW PROCEDURE STATUS WHERE Db = 'gbcartsar';
SHOW TRIGGERS FROM `gbcartsar`;
SELECT *, EVENT_SCHEMA AS `Db`, EVENT_NAME AS `Name` FROM INFORMATION_SCHEMA.`EVENTS` WHERE EVENT_SCHEMA='gbcartsar';
SELECT `DEFAULT_COLLATION_NAME` FROM `information_schema`.`SCHEMATA` WHERE `SCHEMA_NAME`='gbrgphsar';
SHOW TABLE STATUS FROM `gbrgphsar`;
SHOW FUNCTION STATUS WHERE Db = 'gbrgphsar';
SHOW PROCEDURE STATUS WHERE Db = 'gbrgphsar';
SHOW TRIGGERS FROM `gbrgphsar`;
SELECT *, EVENT_SCHEMA AS `Db`, EVENT_NAME AS `Name` FROM INFORMATION_SCHEMA.`EVENTS` WHERE EVENT_SCHEMA='gbrgphsar';
USE `gbrgphsar`;
SELECT * FROM `information_schema`.`COLUMNS` WHERE TABLE_SCHEMA='gbrgphsar' AND TABLE_NAME='view_edificio_com_totais' ORDER BY ORDINAL_POSITION;
SHOW INDEXES FROM `view_edificio_com_totais` FROM `gbrgphsar`;
SELECT * FROM information_schema.REFERENTIAL_CONSTRAINTS WHERE   CONSTRAINT_SCHEMA='gbrgphsar'   AND TABLE_NAME='view_edificio_com_totais'   AND REFERENCED_TABLE_NAME IS NOT NULL;
SELECT * FROM information_schema.KEY_COLUMN_USAGE WHERE   TABLE_SCHEMA='gbrgphsar'   AND TABLE_NAME='view_edificio_com_totais'   AND REFERENCED_TABLE_NAME IS NOT NULL;
SELECT CURRENT_USER();
SHOW CREATE VIEW `gbrgphsar`.`view_edificio_com_totais`;
SELECT CAST(LOAD_FILE(CONCAT(IFNULL(@@GLOBAL.datadir, CONCAT(@@GLOBAL.basedir, 'data/')), 'gbrgphsar/view_edificio_com_totais.frm')) AS CHAR CHARACTER SET utf8);
SELECT * FROM `gbrgphsar`.`view_edificio_com_totais` LIMIT 1000;
SELECT * FROM `information_schema`.`COLUMNS` WHERE TABLE_SCHEMA='gbrgphsar' AND TABLE_NAME='view_pontos_consolidados' ORDER BY ORDINAL_POSITION;
SHOW INDEXES FROM `view_pontos_consolidados` FROM `gbrgphsar`;
SELECT * FROM information_schema.REFERENTIAL_CONSTRAINTS WHERE   CONSTRAINT_SCHEMA='gbrgphsar'   AND TABLE_NAME='view_pontos_consolidados'   AND REFERENCED_TABLE_NAME IS NOT NULL;
SELECT * FROM information_schema.KEY_COLUMN_USAGE WHERE   TABLE_SCHEMA='gbrgphsar'   AND TABLE_NAME='view_pontos_consolidados'   AND REFERENCED_TABLE_NAME IS NOT NULL;
SELECT CURRENT_USER();
SHOW CREATE VIEW `gbrgphsar`.`view_pontos_consolidados`;
SELECT CAST(LOAD_FILE(CONCAT(IFNULL(@@GLOBAL.datadir, CONCAT(@@GLOBAL.basedir, 'data/')), 'gbrgphsar/view_pontos_consolidados.frm')) AS CHAR CHARACTER SET utf8);
SELECT * FROM `gbrgphsar`.`view_pontos_consolidados` LIMIT 1000;
SELECT * FROM `information_schema`.`COLUMNS` WHERE TABLE_SCHEMA='gbrgphsar' AND TABLE_NAME='view_todos_pontos' ORDER BY ORDINAL_POSITION;
SHOW INDEXES FROM `view_todos_pontos` FROM `gbrgphsar`;
SELECT * FROM information_schema.REFERENTIAL_CONSTRAINTS WHERE   CONSTRAINT_SCHEMA='gbrgphsar'   AND TABLE_NAME='view_todos_pontos'   AND REFERENCED_TABLE_NAME IS NOT NULL;
SELECT * FROM information_schema.KEY_COLUMN_USAGE WHERE   TABLE_SCHEMA='gbrgphsar'   AND TABLE_NAME='view_todos_pontos'   AND REFERENCED_TABLE_NAME IS NOT NULL;
SELECT CURRENT_USER();
SHOW CREATE VIEW `gbrgphsar`.`view_todos_pontos`;
SELECT CAST(LOAD_FILE(CONCAT(IFNULL(@@GLOBAL.datadir, CONCAT(@@GLOBAL.basedir, 'data/')), 'gbrgphsar/view_todos_pontos.frm')) AS CHAR CHARACTER SET utf8);
SELECT * FROM `gbrgphsar`.`view_todos_pontos` LIMIT 1000;