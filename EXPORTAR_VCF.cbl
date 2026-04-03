*> VladCRM-COBOL v1.0
*> Modulo  : EXPORTAR-VCF v1.0
*> Autor   : Vladimir Alba - Vladisystems
*> Formato : FREE - GnuCOBOL Windows
*> Funcion : Lee clientes_nuevos.csv y genera contactos_export.vcf
*>           listo para importar de vuelta al celular
*> Salida  : contactos_export.vcf

IDENTIFICATION DIVISION.
PROGRAM-ID. EXPORTAR-VCF.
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
    SELECT ARCHIVO-VCF
        ASSIGN TO "contactos_export.vcf"
        ORGANIZATION IS LINE SEQUENTIAL
        FILE STATUS IS WS-STATUS-VCF.

DATA DIVISION.

FILE SECTION.
FD ARCHIVO-CLIENTES.
01 FS-LINEA-CLI PIC X(500).

FD ARCHIVO-VCF.
01 FS-LINEA-VCF PIC X(500).

WORKING-STORAGE SECTION.

01 WS-CONTROL.
    05 WS-RESULTADO      PIC X(10).
        88 RESULTADO-OK  VALUE "OK".
    05 WS-MENSAJE        PIC X(80).
    05 WS-STATUS-CLI     PIC XX.
    05 WS-STATUS-VCF     PIC XX.
    05 WS-EOF            PIC 9(1) VALUE 0.
        88 FIN-ARCHIVO   VALUE 1.
    05 WS-TOTAL          PIC 9(5) VALUE 0.

*> Filtro opcional por categoria
01 WS-FILTRO.
    05 WS-OPCION-FILTRO  PIC X(1).
    05 WS-FILTRO-CAT     PIC X(30).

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
    05 WS-POS-INI        PIC 9(3) VALUE 1.
    05 WS-POS-ACT        PIC 9(3) VALUE 1.
    05 WS-CAMPO-NUM      PIC 9(1) VALUE 0.
    05 WS-CHAR           PIC X(1).
    05 WS-BUFFER         PIC X(200).
    05 WS-LIN-LEN        PIC 9(3) VALUE 0.
    05 WS-INCLUIR        PIC 9(1) VALUE 0.
        88 INCLUIR-REG   VALUE 1.

01 WS-FECHA-HOY          PIC X(10).

*> Lineas VCF a escribir
01 WS-VCF-LINEA          PIC X(200).

PROCEDURE DIVISION.

0000-PRINCIPAL.
    PERFORM 1000-INICIALIZAR
    PERFORM 2000-CAPTURAR-FILTRO
    PERFORM 3000-VERIFICAR-ARCHIVO
    IF RESULTADO-OK
        PERFORM 4000-GENERAR-VCF
    END-IF
    PERFORM 9000-FINALIZAR
    STOP RUN.

*> -------------------------------------------------------
*> 1000 INICIALIZAR
*> -------------------------------------------------------
1000-INICIALIZAR.
    MOVE SPACES  TO WS-FILTRO
    MOVE SPACES  TO WS-MENSAJE
    MOVE "OK"    TO WS-RESULTADO
    MOVE 0       TO WS-TOTAL
    MOVE 0       TO WS-EOF
    MOVE FUNCTION CURRENT-DATE(1:10) TO WS-FECHA-HOY
    DISPLAY "=================================="
    DISPLAY " VladCRM-COBOL v1.0"
    DISPLAY " EXPORTAR-VCF"
    DISPLAY "=================================="
    DISPLAY " Fecha: " WS-FECHA-HOY
    DISPLAY " ".

*> -------------------------------------------------------
*> 2000 CAPTURAR-FILTRO
*> Permite exportar todos o solo una categoria
*> -------------------------------------------------------
2000-CAPTURAR-FILTRO.
    DISPLAY "Exportar todos los contactos? (S/N): "
    ACCEPT WS-OPCION-FILTRO
    IF FUNCTION UPPER-CASE(WS-OPCION-FILTRO) = "N"
        DISPLAY "Categorias: cliente/prospecto/proveedor"
        DISPLAY "            inactivo/prioritario"
        DISPLAY "Categoria a exportar: "
        ACCEPT WS-FILTRO-CAT
        IF WS-FILTRO-CAT = SPACES
            MOVE "ERROR" TO WS-RESULTADO
            MOVE "ERROR: Debe ingresar una categoria."
                TO WS-MENSAJE
            PERFORM 8000-MOSTRAR-ERROR
        END-IF
    END-IF.

*> -------------------------------------------------------
*> 3000 VERIFICAR-ARCHIVO
*> -------------------------------------------------------
3000-VERIFICAR-ARCHIVO.
    IF RESULTADO-OK
        OPEN INPUT ARCHIVO-CLIENTES
        IF WS-STATUS-CLI NOT = "00"
            MOVE "ERROR" TO WS-RESULTADO
            MOVE "ERROR: No existe clientes_nuevos.csv."
                TO WS-MENSAJE
            PERFORM 8000-MOSTRAR-ERROR
        ELSE
            CLOSE ARCHIVO-CLIENTES
        END-IF
    END-IF.

*> -------------------------------------------------------
*> 4000 GENERAR-VCF
*> Lee CSV y escribe cada cliente como bloque VCARD
*> -------------------------------------------------------
4000-GENERAR-VCF.
    MOVE 0 TO WS-EOF
    MOVE 0 TO WS-TOTAL
    OPEN INPUT ARCHIVO-CLIENTES
    OPEN OUTPUT ARCHIVO-VCF
    PERFORM UNTIL FIN-ARCHIVO
        READ ARCHIVO-CLIENTES INTO FS-LINEA-CLI
            AT END MOVE 1 TO WS-EOF
            NOT AT END
                PERFORM 4100-PARSEAR-LINEA
                PERFORM 4200-EVALUAR-FILTRO
                IF INCLUIR-REG
                    PERFORM 4300-ESCRIBIR-VCARD
                END-IF
        END-READ
    END-PERFORM
    CLOSE ARCHIVO-CLIENTES
    CLOSE ARCHIVO-VCF.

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

*> Aplica el filtro de categoria si fue seleccionado
4200-EVALUAR-FILTRO.
    MOVE 1 TO WS-INCLUIR
    IF FUNCTION UPPER-CASE(WS-OPCION-FILTRO) = "N"
        IF FUNCTION TRIM(WS-CAMPO-CAT) NOT =
           FUNCTION TRIM(WS-FILTRO-CAT)
            MOVE 0 TO WS-INCLUIR
        END-IF
    END-IF.

*> Escribe el bloque VCARD completo para un cliente
4300-ESCRIBIR-VCARD.
    ADD 1 TO WS-TOTAL
    *> BEGIN
    MOVE "BEGIN:VCARD" TO FS-LINEA-VCF
    WRITE FS-LINEA-VCF
    *> VERSION
    MOVE "VERSION:3.0" TO FS-LINEA-VCF
    WRITE FS-LINEA-VCF
    *> FN - Nombre completo
    MOVE SPACES TO WS-VCF-LINEA
    MOVE SPACES TO FS-LINEA-VCF
    STRING "FN:"                          DELIMITED SIZE
           FUNCTION TRIM(WS-CAMPO-NOMBRE) DELIMITED SIZE
           INTO WS-VCF-LINEA
    MOVE FUNCTION TRIM(WS-VCF-LINEA) TO FS-LINEA-VCF
    WRITE FS-LINEA-VCF
    *> TEL - Telefono
    MOVE SPACES TO WS-VCF-LINEA
    MOVE SPACES TO FS-LINEA-VCF
    STRING "TEL;TYPE=CELL:"               DELIMITED SIZE
           FUNCTION TRIM(WS-CAMPO-TEL)    DELIMITED SIZE
           INTO WS-VCF-LINEA
    MOVE FUNCTION TRIM(WS-VCF-LINEA) TO FS-LINEA-VCF
    WRITE FS-LINEA-VCF
    *> EMAIL - Solo si existe
    IF WS-CAMPO-CORREO NOT = SPACES
        MOVE SPACES TO WS-VCF-LINEA
        MOVE SPACES TO FS-LINEA-VCF
        STRING "EMAIL:"                        DELIMITED SIZE
               FUNCTION TRIM(WS-CAMPO-CORREO)  DELIMITED SIZE
               INTO WS-VCF-LINEA
        MOVE FUNCTION TRIM(WS-VCF-LINEA) TO FS-LINEA-VCF
        WRITE FS-LINEA-VCF
    END-IF
    *> NOTE - Categoria VladCRM como nota
    MOVE SPACES TO WS-VCF-LINEA
    MOVE SPACES TO FS-LINEA-VCF
    STRING "NOTE:VladCRM-"                DELIMITED SIZE
           FUNCTION TRIM(WS-CAMPO-CAT)    DELIMITED SIZE
           INTO WS-VCF-LINEA
    MOVE FUNCTION TRIM(WS-VCF-LINEA) TO FS-LINEA-VCF
    WRITE FS-LINEA-VCF
    *> END
    MOVE SPACES TO FS-LINEA-VCF
    MOVE "END:VCARD" TO FS-LINEA-VCF
    WRITE FS-LINEA-VCF
    DISPLAY " > Exportado: "
        FUNCTION TRIM(WS-CAMPO-NOMBRE)
        " | " FUNCTION TRIM(WS-CAMPO-TEL).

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
    DISPLAY "=================================="
    DISPLAY " EXPORTACION COMPLETADA"
    DISPLAY "=================================="
    DISPLAY " Archivo    : contactos_export.vcf"
    DISPLAY " Exportados : " WS-TOTAL
    DISPLAY " Fecha      : " WS-FECHA-HOY
    IF FUNCTION UPPER-CASE(WS-OPCION-FILTRO) = "N"
        DISPLAY " Categoria  : "
            FUNCTION TRIM(WS-FILTRO-CAT)
    END-IF
    DISPLAY "=================================="
    DISPLAY " "
    DISPLAY "Resultado: " WS-RESULTADO
    DISPLAY "--- Fin EXPORTAR-VCF ---"
    DISPLAY " ".

