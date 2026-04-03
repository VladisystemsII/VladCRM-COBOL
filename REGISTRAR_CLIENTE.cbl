*> VladCRM-COBOL v1.0
*> Modulo  : REGISTRAR-CLIENTE v1.2
*> Autor   : Vladimir Alba - Vladisystems
*> Formato : FREE - GnuCOBOL Windows
*> Salida  : clientes_nuevos.csv

IDENTIFICATION DIVISION.
PROGRAM-ID. REGISTRAR-CLIENTE.
AUTHOR. VLADISYSTEMS.

ENVIRONMENT DIVISION.
CONFIGURATION SECTION.
SOURCE-COMPUTER. WINDOWS.
OBJECT-COMPUTER. WINDOWS.
INPUT-OUTPUT SECTION.
FILE-CONTROL.
    SELECT ARCHIVO-SALIDA
        ASSIGN TO "clientes_nuevos.csv"
        ORGANIZATION IS LINE SEQUENTIAL
        FILE STATUS IS WS-FILE-STATUS.

DATA DIVISION.

FILE SECTION.
FD ARCHIVO-SALIDA.
01 FS-LINEA PIC X(500).

WORKING-STORAGE SECTION.

01 WS-CLIENTE.
    05 WS-NOMBRE         PIC X(100).
    05 WS-TELEFONO       PIC X(20).
    05 WS-CORREO         PIC X(100).
    05 WS-CATEGORIA      PIC X(30).
    05 WS-FECHA-INGRESO  PIC X(10).
    05 WS-ESTADO         PIC X(10).
    05 WS-FUENTE         PIC X(10).

01 WS-CONTROL.
    05 WS-RESULTADO      PIC X(10).
        88 RESULTADO-OK  VALUE "OK".
    05 WS-MENSAJE        PIC X(80).
    05 WS-FILE-STATUS    PIC XX.
    05 WS-TEL-LEN        PIC 9(3) VALUE 0.
    05 WS-CORREO-LEN     PIC 9(3) VALUE 0.
    05 WS-ARROBA-POS     PIC 9(3) VALUE 0.
    05 WS-PUNTO-POS      PIC 9(3) VALUE 0.
    05 WS-INDEX          PIC 9(3) VALUE 0.
    05 WS-CHAR           PIC X(1).
    05 WS-CAT-VALIDA     PIC 9(1) VALUE 0.
        88 CATEGORIA-VALIDA VALUE 1.

01 WS-LINEA-CSV          PIC X(500).

PROCEDURE DIVISION.

0000-PRINCIPAL.
    PERFORM 1000-INICIALIZAR
    PERFORM 2000-CAPTURAR-DATOS
    PERFORM 3000-VALIDAR-DATOS
    IF RESULTADO-OK
        PERFORM 5000-GUARDAR-CLIENTE
    END-IF
    PERFORM 9000-FINALIZAR
    STOP RUN.

*> -------------------------------------------------------
*> 1000 INICIALIZAR
*> -------------------------------------------------------
1000-INICIALIZAR.
    MOVE SPACES TO WS-CLIENTE
    MOVE SPACES TO WS-MENSAJE
    MOVE SPACES TO WS-LINEA-CSV
    MOVE "OK"      TO WS-RESULTADO
    MOVE "activo"  TO WS-ESTADO
    MOVE "manual"  TO WS-FUENTE
    MOVE 0         TO WS-CAT-VALIDA
    DISPLAY "=================================="
    DISPLAY " VladCRM-COBOL v1.0"
    DISPLAY " REGISTRAR-CLIENTE"
    DISPLAY "=================================="
    DISPLAY " ".

*> -------------------------------------------------------
*> 2000 CAPTURAR-DATOS
*> -------------------------------------------------------
2000-CAPTURAR-DATOS.
    DISPLAY "Nombre completo: "
    ACCEPT WS-NOMBRE
    DISPLAY "Telefono (7-15 digitos): "
    ACCEPT WS-TELEFONO
    DISPLAY "Correo electronico: "
    ACCEPT WS-CORREO
    DISPLAY "Categoria"
    DISPLAY "(cliente/prospecto/proveedor/inactivo/prioritario): "
    ACCEPT WS-CATEGORIA
    MOVE FUNCTION CURRENT-DATE(1:10) TO WS-FECHA-INGRESO.

*> -------------------------------------------------------
*> 3000 VALIDAR-DATOS
*> -------------------------------------------------------
3000-VALIDAR-DATOS.
    PERFORM 3100-VALIDAR-OBLIGATORIOS
    IF RESULTADO-OK
        PERFORM 3200-VALIDAR-TELEFONO
    END-IF
    IF RESULTADO-OK
        PERFORM 3300-VALIDAR-CORREO
    END-IF
    IF RESULTADO-OK
        PERFORM 3400-VALIDAR-CATEGORIA
    END-IF.

3100-VALIDAR-OBLIGATORIOS.
    IF WS-NOMBRE = SPACES
        MOVE "ERROR" TO WS-RESULTADO
        MOVE "ERROR: Nombre es obligatorio." TO WS-MENSAJE
        PERFORM 8000-MOSTRAR-ERROR
    END-IF
    IF RESULTADO-OK AND WS-TELEFONO = SPACES
        MOVE "ERROR" TO WS-RESULTADO
        MOVE "ERROR: Telefono es obligatorio." TO WS-MENSAJE
        PERFORM 8000-MOSTRAR-ERROR
    END-IF
    IF RESULTADO-OK AND WS-CORREO = SPACES
        MOVE "ERROR" TO WS-RESULTADO
        MOVE "ERROR: Correo es obligatorio." TO WS-MENSAJE
        PERFORM 8000-MOSTRAR-ERROR
    END-IF.

3200-VALIDAR-TELEFONO.
    MOVE FUNCTION LENGTH(FUNCTION TRIM(WS-TELEFONO))
        TO WS-TEL-LEN
    IF WS-TEL-LEN < 7 OR WS-TEL-LEN > 15
        MOVE "ERROR" TO WS-RESULTADO
        MOVE "ERROR: Telefono invalido (7-15 digitos)."
            TO WS-MENSAJE
        PERFORM 8000-MOSTRAR-ERROR
    END-IF.

3300-VALIDAR-CORREO.
    MOVE 0 TO WS-ARROBA-POS
    MOVE 0 TO WS-PUNTO-POS
    MOVE FUNCTION LENGTH(FUNCTION TRIM(WS-CORREO))
        TO WS-CORREO-LEN
    PERFORM VARYING WS-INDEX FROM 1 BY 1
        UNTIL WS-INDEX > WS-CORREO-LEN
        MOVE WS-CORREO(WS-INDEX:1) TO WS-CHAR
        IF WS-CHAR = "@"
            MOVE WS-INDEX TO WS-ARROBA-POS
        END-IF
        IF WS-CHAR = "." AND WS-ARROBA-POS > 0
            MOVE WS-INDEX TO WS-PUNTO-POS
        END-IF
    END-PERFORM
    IF WS-ARROBA-POS = 0 OR WS-PUNTO-POS = 0
        MOVE "ERROR" TO WS-RESULTADO
        MOVE "ERROR: Correo invalido (falta @ o punto)."
            TO WS-MENSAJE
        PERFORM 8000-MOSTRAR-ERROR
    END-IF
    IF RESULTADO-OK AND WS-PUNTO-POS <= WS-ARROBA-POS
        MOVE "ERROR" TO WS-RESULTADO
        MOVE "ERROR: Correo invalido (punto antes del @)."
            TO WS-MENSAJE
        PERFORM 8000-MOSTRAR-ERROR
    END-IF.

3400-VALIDAR-CATEGORIA.
    MOVE 0 TO WS-CAT-VALIDA
    IF FUNCTION TRIM(WS-CATEGORIA) = "cliente"
        MOVE 1 TO WS-CAT-VALIDA
    END-IF
    IF FUNCTION TRIM(WS-CATEGORIA) = "prospecto"
        MOVE 1 TO WS-CAT-VALIDA
    END-IF
    IF FUNCTION TRIM(WS-CATEGORIA) = "proveedor"
        MOVE 1 TO WS-CAT-VALIDA
    END-IF
    IF FUNCTION TRIM(WS-CATEGORIA) = "inactivo"
        MOVE 1 TO WS-CAT-VALIDA
    END-IF
    IF FUNCTION TRIM(WS-CATEGORIA) = "prioritario"
        MOVE 1 TO WS-CAT-VALIDA
    END-IF
    IF NOT CATEGORIA-VALIDA
        MOVE "ERROR" TO WS-RESULTADO
        MOVE "ERROR: Categoria invalida." TO WS-MENSAJE
        PERFORM 8000-MOSTRAR-ERROR
    END-IF.

*> -------------------------------------------------------
*> 5000 GUARDAR-CLIENTE
*> Escribe registro validado en CSV para el API Bridge
*> -------------------------------------------------------
5000-GUARDAR-CLIENTE.
    OPEN EXTEND ARCHIVO-SALIDA
    IF WS-FILE-STATUS NOT = "00"
        CLOSE ARCHIVO-SALIDA
        OPEN OUTPUT ARCHIVO-SALIDA
    END-IF
    STRING
        FUNCTION TRIM(WS-NOMBRE)    DELIMITED SIZE ","
        FUNCTION TRIM(WS-TELEFONO)  DELIMITED SIZE ","
        FUNCTION TRIM(WS-CORREO)    DELIMITED SIZE ","
        FUNCTION TRIM(WS-CATEGORIA) DELIMITED SIZE ","
        WS-FECHA-INGRESO            DELIMITED SIZE ","
        FUNCTION TRIM(WS-ESTADO)    DELIMITED SIZE ","
        FUNCTION TRIM(WS-FUENTE)    DELIMITED SIZE
        INTO WS-LINEA-CSV
    END-STRING
    MOVE WS-LINEA-CSV TO FS-LINEA
    WRITE FS-LINEA
    CLOSE ARCHIVO-SALIDA
    DISPLAY " "
    DISPLAY "=================================="
    DISPLAY " CLIENTE REGISTRADO OK"
    DISPLAY "=================================="
    DISPLAY " Nombre   : " FUNCTION TRIM(WS-NOMBRE)
    DISPLAY " Telefono : " FUNCTION TRIM(WS-TELEFONO)
    DISPLAY " Correo   : " FUNCTION TRIM(WS-CORREO)
    DISPLAY " Categoria: " FUNCTION TRIM(WS-CATEGORIA)
    DISPLAY " Fecha    : " WS-FECHA-INGRESO
    DISPLAY " Guardado : clientes_nuevos.csv"
    DISPLAY "==================================".

*> -------------------------------------------------------
*> 8000 MOSTRAR-ERROR
*> -------------------------------------------------------
8000-MOSTRAR-ERROR.
    DISPLAY " "
    DISPLAY "*** " WS-MENSAJE
    DISPLAY " ".

*> -------------------------------------------------------
*> 9000 FINALIZAR
*> -------------------------------------------------------
9000-FINALIZAR.
    DISPLAY " "
    DISPLAY "Resultado: " WS-RESULTADO
    DISPLAY "--- Fin REGISTRAR-CLIENTE ---"
    DISPLAY " ".
    