*> VladCRM-COBOL v1.0
*> Modulo  : IMPORTAR-VCF v1.2
*> Autor   : Vladimir Alba - Vladisystems
*> Formato : FREE - GnuCOBOL Windows
*> Funcion : Lee archivo VCF e importa contactos al CSV

IDENTIFICATION DIVISION.
PROGRAM-ID. IMPORTAR-VCF.
AUTHOR. VLADISYSTEMS.

ENVIRONMENT DIVISION.
CONFIGURATION SECTION.
SOURCE-COMPUTER. WINDOWS.
OBJECT-COMPUTER. WINDOWS.
INPUT-OUTPUT SECTION.
FILE-CONTROL.
    SELECT ARCHIVO-VCF
        ASSIGN TO "contactos.vcf"
        ORGANIZATION IS LINE SEQUENTIAL
        FILE STATUS IS WS-STATUS-VCF.
    SELECT ARCHIVO-CLIENTES
        ASSIGN TO "clientes_nuevos.csv"
        ORGANIZATION IS LINE SEQUENTIAL
        FILE STATUS IS WS-STATUS-CLI.
    SELECT ARCHIVO-LOG
        ASSIGN TO "importacion_log.txt"
        ORGANIZATION IS LINE SEQUENTIAL
        FILE STATUS IS WS-STATUS-LOG.

DATA DIVISION.

FILE SECTION.
FD ARCHIVO-VCF.
01 FS-LINEA-VCF PIC X(500).

FD ARCHIVO-CLIENTES.
01 FS-LINEA-CLI PIC X(500).

FD ARCHIVO-LOG.
01 FS-LINEA-LOG PIC X(200).

WORKING-STORAGE SECTION.

01 WS-CONTROL.
    05 WS-RESULTADO      PIC X(10).
        88 RESULTADO-OK  VALUE "OK".
    05 WS-MENSAJE        PIC X(80).
    05 WS-STATUS-VCF     PIC XX.
    05 WS-STATUS-CLI     PIC XX.
    05 WS-STATUS-LOG     PIC XX.
    05 WS-EOF-VCF        PIC 9(1) VALUE 0.
        88 FIN-VCF       VALUE 1.
    05 WS-EOF-CLI        PIC 9(1) VALUE 0.
        88 FIN-CLI       VALUE 1.

01 WS-CONTADORES.
    05 WS-TOTAL-VCF      PIC 9(5) VALUE 0.
    05 WS-IMPORTADOS     PIC 9(5) VALUE 0.
    05 WS-OMITIDOS       PIC 9(5) VALUE 0.
    05 WS-ERRORES        PIC 9(5) VALUE 0.

01 WS-CONTACTO.
    05 WS-VCF-NOMBRE     PIC X(100).
    05 WS-VCF-TEL        PIC X(20).
    05 WS-VCF-CORREO     PIC X(100).
    05 WS-EN-VCARD       PIC 9(1) VALUE 0.
        88 DENTRO-VCARD  VALUE 1.

01 WS-PARSEO.
    05 WS-LINEA-W        PIC X(500).
    05 WS-LINEA-UPPER    PIC X(500).
    05 WS-PREFIJO        PIC X(30).
    05 WS-VALOR          PIC X(200).
    05 WS-POS-DP         PIC 9(3) VALUE 0.
    05 WS-IDX            PIC 9(3) VALUE 0.
    05 WS-CHAR           PIC X(1).
    05 WS-LIN-LEN        PIC 9(3) VALUE 0.

01 WS-PARSEO-CLI.
    05 WS-LINEA-CLI-W    PIC X(500).
    05 WS-CLI-TEL        PIC X(20).
    05 WS-POS-INI        PIC 9(3) VALUE 1.
    05 WS-POS-ACT        PIC 9(3) VALUE 1.
    05 WS-CAMPO-NUM      PIC 9(1) VALUE 0.
    05 WS-CHAR-C         PIC X(1).
    05 WS-BUFFER         PIC X(200).
    05 WS-CLI-LEN        PIC 9(3) VALUE 0.
    05 WS-DUPLICADO      PIC 9(1) VALUE 0.
        88 ES-DUPLICADO  VALUE 1.

01 WS-LINEA-NUEVA        PIC X(500).
01 WS-FECHA-HOY          PIC X(10).
01 WS-LINEA-LOG-W        PIC X(200).

PROCEDURE DIVISION.

0000-PRINCIPAL.
    PERFORM 1000-INICIALIZAR
    PERFORM 2000-VERIFICAR-VCF
    IF RESULTADO-OK
        PERFORM 3000-PROCESAR-VCF
    END-IF
    PERFORM 4000-ESCRIBIR-LOG
    PERFORM 9000-FINALIZAR
    STOP RUN.

1000-INICIALIZAR.
    MOVE SPACES  TO WS-CONTACTO
    MOVE SPACES  TO WS-MENSAJE
    MOVE "OK"    TO WS-RESULTADO
    MOVE 0       TO WS-CONTADORES
    MOVE 0       TO WS-EN-VCARD
    MOVE FUNCTION CURRENT-DATE(1:10) TO WS-FECHA-HOY
    DISPLAY "=================================="
    DISPLAY " VladCRM-COBOL v1.0"
    DISPLAY " IMPORTAR-VCF v1.2"
    DISPLAY "=================================="
    DISPLAY " Leyendo: contactos.vcf"
    DISPLAY " ".

2000-VERIFICAR-VCF.
    OPEN INPUT ARCHIVO-VCF
    IF WS-STATUS-VCF NOT = "00"
        MOVE "ERROR" TO WS-RESULTADO
        MOVE "ERROR: No existe contactos.vcf."
            TO WS-MENSAJE
        PERFORM 8000-MOSTRAR-ERROR
    ELSE
        CLOSE ARCHIVO-VCF
    END-IF.

3000-PROCESAR-VCF.
    MOVE 0 TO WS-EOF-VCF
    OPEN INPUT ARCHIVO-VCF
    OPEN EXTEND ARCHIVO-CLIENTES
    IF WS-STATUS-CLI NOT = "00"
        CLOSE ARCHIVO-CLIENTES
        OPEN OUTPUT ARCHIVO-CLIENTES
    END-IF
    PERFORM UNTIL FIN-VCF
        READ ARCHIVO-VCF INTO FS-LINEA-VCF
            AT END MOVE 1 TO WS-EOF-VCF
            NOT AT END
                PERFORM 3100-PROCESAR-LINEA
        END-READ
    END-PERFORM
    CLOSE ARCHIVO-VCF
    CLOSE ARCHIVO-CLIENTES.

3100-PROCESAR-LINEA.
    *> Limpiar y convertir a mayusculas para comparar
    MOVE FUNCTION TRIM(FS-LINEA-VCF) TO WS-LINEA-W
    MOVE FUNCTION UPPER-CASE(WS-LINEA-W) TO WS-LINEA-UPPER
    *> Detectar inicio y fin de contacto
    IF WS-LINEA-UPPER(1:11) = "BEGIN:VCARD"
        MOVE 1      TO WS-EN-VCARD
        MOVE SPACES TO WS-CONTACTO
        MOVE 0      TO WS-EN-VCARD
        MOVE 1      TO WS-EN-VCARD
        ADD 1 TO WS-TOTAL-VCF
    ELSE
        IF WS-LINEA-UPPER(1:9) = "END:VCARD"
            PERFORM 3200-GUARDAR-CONTACTO
            MOVE 0 TO WS-EN-VCARD
        ELSE
            IF DENTRO-VCARD
                PERFORM 3300-PARSEAR-CAMPO
            END-IF
        END-IF
    END-IF.

3300-PARSEAR-CAMPO.
    MOVE SPACES TO WS-PREFIJO
    MOVE SPACES TO WS-VALOR
    MOVE 0 TO WS-POS-DP
    MOVE FUNCTION LENGTH(FUNCTION TRIM(WS-LINEA-W))
        TO WS-LIN-LEN
    PERFORM VARYING WS-IDX FROM 1 BY 1
        UNTIL WS-IDX > WS-LIN-LEN
        MOVE WS-LINEA-W(WS-IDX:1) TO WS-CHAR
        IF WS-CHAR = ":" AND WS-POS-DP = 0
            MOVE WS-IDX TO WS-POS-DP
        END-IF
    END-PERFORM
    IF WS-POS-DP > 1 AND WS-POS-DP < WS-LIN-LEN
        MOVE WS-LINEA-UPPER(1:WS-POS-DP - 1) TO WS-PREFIJO
        MOVE WS-LINEA-W(WS-POS-DP + 1:
            WS-LIN-LEN - WS-POS-DP) TO WS-VALOR
        EVALUATE TRUE
            WHEN FUNCTION TRIM(WS-PREFIJO) = "FN"
                MOVE FUNCTION TRIM(WS-VALOR)
                    TO WS-VCF-NOMBRE
            WHEN FUNCTION TRIM(WS-PREFIJO) = "TEL"
                IF WS-VCF-TEL = SPACES
                    MOVE FUNCTION TRIM(WS-VALOR)
                        TO WS-VCF-TEL
                END-IF
            WHEN WS-PREFIJO(1:3) = "TEL"
                IF WS-VCF-TEL = SPACES
                    MOVE FUNCTION TRIM(WS-VALOR)
                        TO WS-VCF-TEL
                END-IF
            WHEN FUNCTION TRIM(WS-PREFIJO) = "EMAIL"
                IF WS-VCF-CORREO = SPACES
                    MOVE FUNCTION TRIM(WS-VALOR)
                        TO WS-VCF-CORREO
                END-IF
            WHEN WS-PREFIJO(1:5) = "EMAIL"
                IF WS-VCF-CORREO = SPACES
                    MOVE FUNCTION TRIM(WS-VALOR)
                        TO WS-VCF-CORREO
                END-IF
            WHEN OTHER
                CONTINUE
        END-EVALUATE
    END-IF.

3200-GUARDAR-CONTACTO.
    IF WS-VCF-NOMBRE = SPACES OR WS-VCF-TEL = SPACES
        ADD 1 TO WS-ERRORES
        DISPLAY " ! Sin datos: registro omitido"
    ELSE
        PERFORM 3400-VERIFICAR-DUPLICADO
        IF ES-DUPLICADO
            ADD 1 TO WS-OMITIDOS
            DISPLAY " = Duplicado: "
                FUNCTION TRIM(WS-VCF-NOMBRE)
        ELSE
            STRING
                FUNCTION TRIM(WS-VCF-NOMBRE)  DELIMITED SIZE ","
                FUNCTION TRIM(WS-VCF-TEL)     DELIMITED SIZE ","
                FUNCTION TRIM(WS-VCF-CORREO)  DELIMITED SIZE ","
                "prospecto"                    DELIMITED SIZE ","
                WS-FECHA-HOY                   DELIMITED SIZE ","
                "activo"                       DELIMITED SIZE ","
                "VCF"                          DELIMITED SIZE
                INTO WS-LINEA-NUEVA
            END-STRING
            MOVE WS-LINEA-NUEVA TO FS-LINEA-CLI
            WRITE FS-LINEA-CLI
            ADD 1 TO WS-IMPORTADOS
            DISPLAY " + Importado: "
                FUNCTION TRIM(WS-VCF-NOMBRE)
                " | " FUNCTION TRIM(WS-VCF-TEL)
        END-IF
    END-IF.

3400-VERIFICAR-DUPLICADO.
    MOVE 0 TO WS-DUPLICADO
    MOVE 0 TO WS-EOF-CLI
    OPEN INPUT ARCHIVO-CLIENTES
    IF WS-STATUS-CLI = "00"
        PERFORM UNTIL FIN-CLI
            READ ARCHIVO-CLIENTES INTO FS-LINEA-CLI
                AT END MOVE 1 TO WS-EOF-CLI
                NOT AT END
                    MOVE FS-LINEA-CLI TO WS-LINEA-CLI-W
                    PERFORM 3500-EXTRAER-TEL
                    IF FUNCTION TRIM(WS-CLI-TEL) =
                       FUNCTION TRIM(WS-VCF-TEL)
                        MOVE 1 TO WS-DUPLICADO
                        MOVE 1 TO WS-EOF-CLI
                    END-IF
            END-READ
        END-PERFORM
        CLOSE ARCHIVO-CLIENTES
    END-IF.

3500-EXTRAER-TEL.
    MOVE SPACES TO WS-CLI-TEL
    MOVE 1      TO WS-POS-INI
    MOVE 1      TO WS-POS-ACT
    MOVE 0      TO WS-CAMPO-NUM
    MOVE FUNCTION LENGTH(FUNCTION TRIM(WS-LINEA-CLI-W))
        TO WS-CLI-LEN
    PERFORM UNTIL WS-POS-ACT > WS-CLI-LEN + 1
        OR WS-CAMPO-NUM > 2
        MOVE WS-LINEA-CLI-W(WS-POS-ACT:1) TO WS-CHAR-C
        IF WS-CHAR-C = "," OR WS-POS-ACT > WS-CLI-LEN
            ADD 1 TO WS-CAMPO-NUM
            IF WS-CAMPO-NUM = 2
                MOVE WS-LINEA-CLI-W(WS-POS-INI:
                    WS-POS-ACT - WS-POS-INI) TO WS-CLI-TEL
            END-IF
            ADD 1 TO WS-POS-ACT
            MOVE WS-POS-ACT TO WS-POS-INI
        ELSE
            ADD 1 TO WS-POS-ACT
        END-IF
    END-PERFORM.

4000-ESCRIBIR-LOG.
    OPEN OUTPUT ARCHIVO-LOG
    MOVE "=== LOG IMPORTACION VCF ===" TO FS-LINEA-LOG
    WRITE FS-LINEA-LOG
    STRING "Fecha      : " DELIMITED SIZE
           WS-FECHA-HOY    DELIMITED SIZE
           INTO WS-LINEA-LOG-W
    MOVE WS-LINEA-LOG-W TO FS-LINEA-LOG
    WRITE FS-LINEA-LOG
    STRING "Total VCF  : " DELIMITED SIZE
           WS-TOTAL-VCF    DELIMITED SIZE
           INTO WS-LINEA-LOG-W
    MOVE WS-LINEA-LOG-W TO FS-LINEA-LOG
    WRITE FS-LINEA-LOG
    STRING "Importados : " DELIMITED SIZE
           WS-IMPORTADOS   DELIMITED SIZE
           INTO WS-LINEA-LOG-W
    MOVE WS-LINEA-LOG-W TO FS-LINEA-LOG
    WRITE FS-LINEA-LOG
    STRING "Omitidos   : " DELIMITED SIZE
           WS-OMITIDOS     DELIMITED SIZE
           INTO WS-LINEA-LOG-W
    MOVE WS-LINEA-LOG-W TO FS-LINEA-LOG
    WRITE FS-LINEA-LOG
    STRING "Sin datos  : " DELIMITED SIZE
           WS-ERRORES      DELIMITED SIZE
           INTO WS-LINEA-LOG-W
    MOVE WS-LINEA-LOG-W TO FS-LINEA-LOG
    WRITE FS-LINEA-LOG
    MOVE "===========================" TO FS-LINEA-LOG
    WRITE FS-LINEA-LOG
    CLOSE ARCHIVO-LOG.

8000-MOSTRAR-ERROR.
    DISPLAY " "
    DISPLAY "*** " WS-MENSAJE
    DISPLAY " ".

9000-FINALIZAR.
    DISPLAY " "
    DISPLAY "=================================="
    DISPLAY " IMPORTACION COMPLETADA"
    DISPLAY "=================================="
    DISPLAY " Total VCF  : " WS-TOTAL-VCF
    DISPLAY " Importados : " WS-IMPORTADOS
    DISPLAY " Omitidos   : " WS-OMITIDOS
    DISPLAY " Sin datos  : " WS-ERRORES
    DISPLAY " Log        : importacion_log.txt"
    DISPLAY "=================================="
    DISPLAY " "
    DISPLAY "Resultado: " WS-RESULTADO
    DISPLAY "--- Fin IMPORTAR-VCF ---"
    DISPLAY " ".
    