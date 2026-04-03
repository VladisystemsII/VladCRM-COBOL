-- VladCRM-COBOL v1.0
CREATE DATABASE IF NOT EXISTS vladcrm;
USE vladcrm;
CREATE TABLE IF NOT EXISTS Clientes (id_cliente INT AUTO_INCREMENT PRIMARY KEY, nombre VARCHAR(100) NOT NULL, telefono VARCHAR(20) NOT NULL UNIQUE, correo VARCHAR(100), categoria VARCHAR(30) DEFAULT 'prospecto', fecha_ingreso DATE, estado VARCHAR(10) DEFAULT 'activo', fuente VARCHAR(10) DEFAULT 'manual');
CREATE TABLE IF NOT EXISTS Interacciones (id_interaccion INT AUTO_INCREMENT PRIMARY KEY, id_cliente INT NOT NULL, tipo VARCHAR(20), nota VARCHAR(500), fecha DATE, canal VARCHAR(20), FOREIGN KEY (id_cliente) REFERENCES Clientes(id_cliente));
CREATE TABLE IF NOT EXISTS Etiquetas (id_etiqueta INT AUTO_INCREMENT PRIMARY KEY, nombre_etiqueta VARCHAR(30) NOT NULL, descripcion VARCHAR(100), color_ui VARCHAR(10));
