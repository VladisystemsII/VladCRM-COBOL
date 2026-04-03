*> VladCRM-COBOL v1.0
*> Modulo  : GENERAR-REPORTE v1.0
*> Autor   : Vladimir Alba - Vladisystems
*> Formato : FREE - GnuCOBOL Windows
*> Funcion : Genera reporte CSV de clientes filtrado por
*>           categoria y/o estado. Listo para Power BI o web UI.
*> Salida  : reporte_clientes.csv

IDENTIFICATION DIVISION.
PROGRAM-ID. GENERAR-REPORTE.
AUTHOR. VLADISYSTEMS.

ENVIRONMENT DIVISION.
CONFIGURATION SECTION.
SOURCE-COMPUTER. WINDOWS.
OBJECT-COMPUTER. WINDOWS.
INPUT-OUTPUT SECTION.
FILE-CONTROL.
    SELECT ARCHIVO-CLIENTES
        ASSIGN TO "clientes_nuevos.csv"
        ORGANIZATION IS LINE SEQUENTIAL
        FILE STATUS IS WS-STATUS-CLI.
    SELECT ARCHIVO-REPORTE
        ASSIGN TO "reporte_clientes.csv"
        ORGANIZATION IS LINE SEQUENTIAL
        FILE STATUS IS WS-STATUS-REP.

DATA DIVISION.

FILE SECTION.
FD ARCHIVO-CLIENTES.
01 FS-LINEA-CLI PIC X(500).

FD ARCHIVO-REPORTE.
01 FS-LINEA-REP PIC X(500).

WORKING-STORAGE SECTION.

*> Filtros del reporte
01 WS-FILTROS.
    05 WS-FILTRO-CAT     PIC X(30).
    05 WS-FILTRO-ESTADO  PIC X(10).
    05 WS-OPCION-CAT     PIC X(1).
    05 WS-OPCION-ESTADO  PIC X(1).

*> Control general
01 WS-CONTROL.
    05 WS-RESULTADO      PIC X(10).
        88 RESULTADO-OK  VALUE "OK".
    05 WS-MENSAJE        PIC X(80).
    05 WS-STATUS-CLI     PIC XX.
    05 WS-STATUS-REP     PIC XX.
    05 WS-EOF            PIC 9(1) VALUE 0.
        88 FIN-ARCHIVO   VALUE 1.
    05 WS-TOTAL          PIC 9(5) VALUE 0.
    05 WS-INCLUIR        PIC 9(1) VALUE 0.
        88 INCLUIR-REG   VALUE 1.

*> Campos del cliente leido del CSV
01 WS-CAMPOS.
    05 WS-CAMPO-NOMBRE   PIC X(100).
    05 WS-CAMPO-TEL      PIC X(20).
    05 WS-CAMPO-CORREO   PIC X(100).
    05 WS-CAMPO-CAT      PIC X(30).
    05 WS-CAMPO-FECHA    PIC X(10).
    05 WS-CAMPO-ESTADO   PIC X(10).
    05 WS-CAMPO-FUENTE   PIC X(10).

*> Variables de parseo CSV
01 WS-PARSEO.
    05 WS-LINEA-WORK     PIC X(500).
    05 WS-LINEA-REP-OUT  PIC X(500).
    05 WS-POS-INI        PIC 9(3) VALUE 1.
    05 WS-POS-ACT        PIC 9(3) VALUE 1.
    05 WS-CAMPO-NUM      PIC 9(1) VALUE 0.
    05 WS-CHAR           PIC X(1).
    05 WS-BUFFER         PIC X(200).
    05 WS-LIN-LEN        PIC 9(3) VALUE 0.

*> Fecha del reporte
01 WS-FECHA-HOY          PIC X(10).

PROCEDURE DIVISION.

0000-PRINCIPAL.
    PERFORM 1000-INICIALIZAR
    PERFORM 2000-CAPTURAR-FILTROS
    IF RESULTADO-OK
        PERFORM 3000-VERIFICAR-ARCHIVO
    END-IF
    IF RESULTADO-OK
        PERFORM 4000-GENERAR-REPORTE
    END-IF
    PERFORM 9000-FINALIZAR
    STOP RUN.

*> -------------------------------------------------------
*> 1000 INICIALIZAR
*> -------------------------------------------------------
1000-INICIALIZAR.
    MOVE SPACES  TO WS-FILTROS
    MOVE SPACES  TO WS-MENSAJE
    MOVE "OK"    TO WS-RESULTADO
    MOVE 0       TO WS-TOTAL
    MOVE 0       TO WS-EOF
    MOVE FUNCTION CURRENT-DATE(1:10) TO WS-FECHA-HOY
    DISPLAY "=================================="
    DISPLAY " VladCRM-COBOL v1.0"
    DISPLAY " GENERAR-REPORTE"
    DISPLAY "=================================="
    DISPLAY " Fecha: " WS-FECHA-HOY
    DISPLAY " ".

*> -------------------------------------------------------
*> 2000 CAPTURAR-FILTROS
*> El usuario elige como filtrar el reporte
*> -------------------------------------------------------
2000-CAPTURAR-FILTROS.
    DISPLAY "--- FILTRO POR CATEGORIA ---"
    DISPLAY "Filtrar por categoria? (S/N): "
    ACCEPT WS-OPCION-CAT
    IF FUNCTION UPPER-CASE(WS-OPCION-CAT) = "S"
        DISPLAY "Categorias: cliente/prospecto/proveedor"
        DISPLAY "            inactivo/prioritario"
        DISPLAY "Categoria: "
        ACCEPT WS-FILTRO-CAT
        IF WS-FILTRO-CAT = SPACES
            MOVE "ERROR" TO WS-RESULTADO
            MOVE "ERROR: Debe ingresar una categoria."
                TO WS-MENSAJE
            PERFORM 8000-MOSTRAR-ERROR
        END-IF
    END-IF
    IF RESULTADO-OK
        DISPLAY " "
        DISPLAY "--- FILTRO POR ESTADO ---"
        DISPLAY "Filtrar por estado? (S/N): "
        ACCEPT WS-OPCION-ESTADO
        IF FUNCTION UPPER-CASE(WS-OPCION-ESTADO) = "S"
            DISPLAY "Estado: activo / inactivo"
            DISPLAY "Estado: "
            ACCEPT WS-FILTRO-ESTADO
            IF WS-FILTRO-ESTADO = SPACES
                MOVE "ERROR" TO WS-RESULTADO
                MOVE "ERROR: Debe ingresar un estado."
                    TO WS-MENSAJE
                PERFORM 8000-MOSTRAR-ERROR
            END-IF
        END-IF
    END-IF.

*> -------------------------------------------------------
*> 3000 VERIFICAR-ARCHIVO
*> -------------------------------------------------------
3000-VERIFICAR-ARCHIVO.
    OPEN INPUT ARCHIVO-CLIENTES
    IF WS-STATUS-CLI NOT = "00"
        MOVE "ERROR" TO WS-RESULTADO
        MOVE "ERROR: No existe clientes_nuevos.csv."
            TO WS-MENSAJE
        PERFORM 8000-MOSTRAR-ERROR
    ELSE
        CLOSE ARCHIVO-CLIENTES
    END-IF.

*> -------------------------------------------------------
*> 4000 GENERAR-REPORTE
*> Lee clientes, aplica filtros y escribe reporte CSV
*> -------------------------------------------------------
4000-GENERAR-REPORTE.
    MOVE 0 TO WS-EOF
    MOVE 0 TO WS-TOTAL
    OPEN INPUT ARCHIVO-CLIENTES
    OPEN OUTPUT ARCHIVO-REPORTE
    *> Escribir encabezado del reporte
    MOVE "nombre,telefono,correo,categoria,fecha_ingreso,estado,fuente"
        TO FS-LINEA-REP
    WRITE FS-LINEA-REP
    PERFORM UNTIL FIN-ARCHIVO
        READ ARCHIVO-CLIENTES INTO FS-LINEA-CLI
            AT END MOVE 1 TO WS-EOF
            NOT AT END
                PERFORM 4100-PARSEAR-LINEA
                PERFORM 4200-EVALUAR-FILTROS
                IF INCLUIR-REG
                    PERFORM 4300-ESCRIBIR-REGISTRO
                END-IF
        END-READ
    END-PERFORM
    CLOSE ARCHIVO-CLIENTES
    CLOSE ARCHIVO-REPORTE
    DISPLAY " "
    DISPLAY "=================================="
    DISPLAY " REPORTE GENERADO OK"
    DISPLAY "=================================="
    DISPLAY " Archivo  : reporte_clientes.csv"
    DISPLAY " Registros: " WS-TOTAL
    DISPLAY " Fecha    : " WS-FECHA-HOY
    IF FUNCTION UPPER-CASE(WS-OPCION-CAT) = "S"
        DISPLAY " Categoria: "
            FUNCTION TRIM(WS-FILTRO-CAT)
    END-IF
    IF FUNCTION UPPER-CASE(WS-OPCION-ESTADO) = "S"
        DISPLAY " Estado   : "
            FUNCTION TRIM(WS-FILTRO-ESTADO)
    END-IF
    DISPLAY "==================================".

4100-PARSEAR-LINEA.
    MOVE SPACES       TO WS-CAMPOS
    MOVE FS-LINEA-CLI TO WS-LINEA-WORK
    MOVE 1            TO WS-POS-INI
    MOVE 1            TO WS-POS-ACT
    MOVE 0            TO WS-CAMPO-NUM
    MOVE FUNCTION LENGTH(FUNCTION TRIM(WS-LINEA-WORK))
        TO WS-LIN-LEN
    PERFORM UNTIL WS-POS-ACT > WS-LIN-LEN + 1
        MOVE WS-LINEA-WORK(WS-POS-ACT:1) TO WS-CHAR
        IF WS-CHAR = "," OR WS-POS-ACT > WS-LIN-LEN
            ADD 1 TO WS-CAMPO-NUM
            MOVE WS-LINEA-WORK(WS-POS-INI:
                WS-POS-ACT - WS-POS-INI) TO WS-BUFFER
            EVALUATE WS-CAMPO-NUM
                WHEN 1 MOVE WS-BUFFER TO WS-CAMPO-NOMBRE
                WHEN 2 MOVE WS-BUFFER TO WS-CAMPO-TEL
                WHEN 3 MOVE WS-BUFFER TO WS-CAMPO-CORREO
                WHEN 4 MOVE WS-BUFFER TO WS-CAMPO-CAT
                WHEN 5 MOVE WS-BUFFER TO WS-CAMPO-FECHA
                WHEN 6 MOVE WS-BUFFER TO WS-CAMPO-ESTADO
                WHEN 7 MOVE WS-BUFFER TO WS-CAMPO-FUENTE
            END-EVALUATE
            ADD 1 TO WS-POS-ACT
            MOVE WS-POS-ACT TO WS-POS-INI
        ELSE
            ADD 1 TO WS-POS-ACT
        END-IF
    END-PERFORM.

*> Aplica los filtros seleccionados por el usuario
4200-EVALUAR-FILTROS.
    MOVE 1 TO WS-INCLUIR
    IF FUNCTION UPPER-CASE(WS-OPCION-CAT) = "S"
        IF FUNCTION TRIM(WS-CAMPO-CAT) NOT =
           FUNCTION TRIM(WS-FILTRO-CAT)
            MOVE 0 TO WS-INCLUIR
        END-IF
    END-IF
    IF FUNCTION UPPER-CASE(WS-OPCION-ESTADO) = "S"
        IF FUNCTION TRIM(WS-CAMPO-ESTADO) NOT =
           FUNCTION TRIM(WS-FILTRO-ESTADO)
            MOVE 0 TO WS-INCLUIR
        END-IF
    END-IF.

*> Escribe el registro que paso los filtros en el reporte
4300-ESCRIBIR-REGISTRO.
    ADD 1 TO WS-TOTAL
    STRING
        FUNCTION TRIM(WS-CAMPO-NOMBRE)  DELIMITED SIZE ","
        FUNCTION TRIM(WS-CAMPO-TEL)     DELIMITED SIZE ","
        FUNCTION TRIM(WS-CAMPO-CORREO)  DELIMITED SIZE ","
        FUNCTION TRIM(WS-CAMPO-CAT)     DELIMITED SIZE ","
        FUNCTION TRIM(WS-CAMPO-FECHA)   DELIMITED SIZE ","
        FUNCTION TRIM(WS-CAMPO-ESTADO)  DELIMITED SIZE ","
        FUNCTION TRIM(WS-CAMPO-FUENTE)  DELIMITED SIZE
        INTO WS-LINEA-REP-OUT
    END-STRING
    MOVE WS-LINEA-REP-OUT TO FS-LINEA-REP
    WRITE FS-LINEA-REP.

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
    DISPLAY "--- Fin GENERAR-REPORTE ---"
    DISPLAY " ".
    