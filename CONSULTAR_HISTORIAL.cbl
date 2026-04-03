*> VladCRM-COBOL v1.0
*> Modulo  : CONSULTAR-HISTORIAL v1.0
*> Autor   : Vladimir Alba - Vladisystems
*> Formato : FREE - GnuCOBOL Windows
*> Funcion : Muestra historial de interacciones de un cliente
*> Archivo : interacciones.csv
*> Formato CSV interacciones:
*>   id,telefono_cliente,tipo,nota,fecha,canal

IDENTIFICATION DIVISION.
PROGRAM-ID. CONSULTAR-HISTORIAL.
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
    SELECT ARCHIVO-HISTORIAL
        ASSIGN TO "interacciones.csv"
        ORGANIZATION IS LINE SEQUENTIAL
        FILE STATUS IS WS-STATUS-HIS.

DATA DIVISION.

FILE SECTION.
FD ARCHIVO-CLIENTES.
01 FS-LINEA-CLI PIC X(500).

FD ARCHIVO-HISTORIAL.
01 FS-LINEA-HIS PIC X(500).

WORKING-STORAGE SECTION.

*> Busqueda
01 WS-TEL-BUSCAR         PIC X(20).
01 WS-NOMBRE-CLIENTE     PIC X(100).
01 WS-CLIENTE-EXISTE     PIC 9(1) VALUE 0.
    88 CLIENTE-EXISTE    VALUE 1.

*> Control general
01 WS-CONTROL.
    05 WS-RESULTADO      PIC X(10).
        88 RESULTADO-OK  VALUE "OK".
    05 WS-MENSAJE        PIC X(80).
    05 WS-STATUS-CLI     PIC XX.
    05 WS-STATUS-HIS     PIC XX.
    05 WS-EOF-CLI        PIC 9(1) VALUE 0.
        88 FIN-CLIENTES  VALUE 1.
    05 WS-EOF-HIS        PIC 9(1) VALUE 0.
        88 FIN-HISTORIAL VALUE 1.
    05 WS-CONTADOR       PIC 9(3) VALUE 0.
    05 WS-LIMITE         PIC 9(3) VALUE 50.

*> Campos del cliente leido del CSV
01 WS-CAMPOS-CLI.
    05 WS-CLI-NOMBRE     PIC X(100).
    05 WS-CLI-TEL        PIC X(20).
    05 WS-CLI-CORREO     PIC X(100).
    05 WS-CLI-CAT        PIC X(30).
    05 WS-CLI-FECHA      PIC X(10).
    05 WS-CLI-ESTADO     PIC X(10).
    05 WS-CLI-FUENTE     PIC X(10).

*> Campos de interaccion leidos del CSV
01 WS-CAMPOS-HIS.
    05 WS-HIS-ID         PIC X(10).
    05 WS-HIS-TEL        PIC X(20).
    05 WS-HIS-TIPO       PIC X(20).
    05 WS-HIS-NOTA       PIC X(200).
    05 WS-HIS-FECHA      PIC X(10).
    05 WS-HIS-CANAL      PIC X(20).

*> Variables de parseo CSV
01 WS-PARSEO.
    05 WS-LINEA-WORK     PIC X(500).
    05 WS-POS-INI        PIC 9(3) VALUE 1.
    05 WS-POS-ACT        PIC 9(3) VALUE 1.
    05 WS-CAMPO-NUM      PIC 9(2) VALUE 0.
    05 WS-CHAR           PIC X(1).
    05 WS-BUFFER         PIC X(200).
    05 WS-LIN-LEN        PIC 9(3) VALUE 0.

PROCEDURE DIVISION.

0000-PRINCIPAL.
    PERFORM 1000-INICIALIZAR
    PERFORM 2000-CAPTURAR-BUSQUEDA
    PERFORM 3000-VERIFICAR-CLIENTE
    IF RESULTADO-OK AND CLIENTE-EXISTE
        PERFORM 4000-MOSTRAR-HISTORIAL
    END-IF
    PERFORM 9000-FINALIZAR
    STOP RUN.

*> -------------------------------------------------------
*> 1000 INICIALIZAR
*> -------------------------------------------------------
1000-INICIALIZAR.
    MOVE SPACES  TO WS-TEL-BUSCAR
    MOVE SPACES  TO WS-NOMBRE-CLIENTE
    MOVE SPACES  TO WS-MENSAJE
    MOVE "OK"    TO WS-RESULTADO
    MOVE 0       TO WS-CLIENTE-EXISTE
    MOVE 0       TO WS-CONTADOR
    DISPLAY "=================================="
    DISPLAY " VladCRM-COBOL v1.0"
    DISPLAY " CONSULTAR-HISTORIAL"
    DISPLAY "=================================="
    DISPLAY " ".

*> -------------------------------------------------------
*> 2000 CAPTURAR-BUSQUEDA
*> -------------------------------------------------------
2000-CAPTURAR-BUSQUEDA.
    DISPLAY "Telefono del cliente: "
    ACCEPT WS-TEL-BUSCAR
    IF WS-TEL-BUSCAR = SPACES
        MOVE "ERROR" TO WS-RESULTADO
        MOVE "ERROR: Telefono es obligatorio." TO WS-MENSAJE
        PERFORM 8000-MOSTRAR-ERROR
    END-IF.

*> -------------------------------------------------------
*> 3000 VERIFICAR-CLIENTE
*> Confirma que el cliente existe en clientes_nuevos.csv
*> -------------------------------------------------------
3000-VERIFICAR-CLIENTE.
    IF RESULTADO-OK
        OPEN INPUT ARCHIVO-CLIENTES
        IF WS-STATUS-CLI NOT = "00"
            MOVE "ERROR" TO WS-RESULTADO
            MOVE "ERROR: No existe clientes_nuevos.csv."
                TO WS-MENSAJE
            PERFORM 8000-MOSTRAR-ERROR
        ELSE
            MOVE 0 TO WS-EOF-CLI
            PERFORM UNTIL FIN-CLIENTES
                READ ARCHIVO-CLIENTES INTO FS-LINEA-CLI
                    AT END MOVE 1 TO WS-EOF-CLI
                    NOT AT END
                        PERFORM 3100-PARSEAR-CLIENTE
                        IF FUNCTION TRIM(WS-CLI-TEL) =
                           FUNCTION TRIM(WS-TEL-BUSCAR)
                            MOVE 1 TO WS-CLIENTE-EXISTE
                            MOVE WS-CLI-NOMBRE
                                TO WS-NOMBRE-CLIENTE
                            MOVE 1 TO WS-EOF-CLI
                        END-IF
                END-READ
            END-PERFORM
            CLOSE ARCHIVO-CLIENTES
            IF NOT CLIENTE-EXISTE
                MOVE "ERROR" TO WS-RESULTADO
                MOVE "ERROR: Cliente no encontrado." TO WS-MENSAJE
                PERFORM 8000-MOSTRAR-ERROR
            END-IF
        END-IF
    END-IF.

3100-PARSEAR-CLIENTE.
    MOVE SPACES        TO WS-CAMPOS-CLI
    MOVE FS-LINEA-CLI  TO WS-LINEA-WORK
    MOVE 1             TO WS-POS-INI
    MOVE 1             TO WS-POS-ACT
    MOVE 0             TO WS-CAMPO-NUM
    MOVE FUNCTION LENGTH(FUNCTION TRIM(WS-LINEA-WORK))
        TO WS-LIN-LEN
    PERFORM UNTIL WS-POS-ACT > WS-LIN-LEN + 1
        MOVE WS-LINEA-WORK(WS-POS-ACT:1) TO WS-CHAR
        IF WS-CHAR = "," OR WS-POS-ACT > WS-LIN-LEN
            ADD 1 TO WS-CAMPO-NUM
            MOVE WS-LINEA-WORK(WS-POS-INI:
                WS-POS-ACT - WS-POS-INI) TO WS-BUFFER
            EVALUATE WS-CAMPO-NUM
                WHEN 1 MOVE WS-BUFFER TO WS-CLI-NOMBRE
                WHEN 2 MOVE WS-BUFFER TO WS-CLI-TEL
                WHEN 3 MOVE WS-BUFFER TO WS-CLI-CORREO
                WHEN 4 MOVE WS-BUFFER TO WS-CLI-CAT
                WHEN 5 MOVE WS-BUFFER TO WS-CLI-FECHA
                WHEN 6 MOVE WS-BUFFER TO WS-CLI-ESTADO
                WHEN 7 MOVE WS-BUFFER TO WS-CLI-FUENTE
            END-EVALUATE
            ADD 1 TO WS-POS-ACT
            MOVE WS-POS-ACT TO WS-POS-INI
        ELSE
            ADD 1 TO WS-POS-ACT
        END-IF
    END-PERFORM.

*> -------------------------------------------------------
*> 4000 MOSTRAR-HISTORIAL
*> Lee interacciones.csv y muestra las del cliente
*> -------------------------------------------------------
4000-MOSTRAR-HISTORIAL.
    DISPLAY " "
    DISPLAY "=================================="
    DISPLAY " HISTORIAL DE: "
        FUNCTION TRIM(WS-NOMBRE-CLIENTE)
    DISPLAY " Telefono: "
        FUNCTION TRIM(WS-TEL-BUSCAR)
    DISPLAY "=================================="
    OPEN INPUT ARCHIVO-HISTORIAL
    IF WS-STATUS-HIS NOT = "00"
        DISPLAY " Sin interacciones registradas."
    ELSE
        MOVE 0 TO WS-EOF-HIS
        MOVE 0 TO WS-CONTADOR
        PERFORM UNTIL FIN-HISTORIAL
            READ ARCHIVO-HISTORIAL INTO FS-LINEA-HIS
                AT END MOVE 1 TO WS-EOF-HIS
                NOT AT END
                    PERFORM 4100-PARSEAR-INTERACCION
                    IF FUNCTION TRIM(WS-HIS-TEL) =
                       FUNCTION TRIM(WS-TEL-BUSCAR)
                        PERFORM 4200-MOSTRAR-INTERACCION
                    END-IF
            END-READ
        END-PERFORM
        CLOSE ARCHIVO-HISTORIAL
        IF WS-CONTADOR = 0
            DISPLAY " Sin interacciones registradas."
        END-IF
    END-IF
    DISPLAY "=================================="
    DISPLAY " Total interacciones: " WS-CONTADOR.

4100-PARSEAR-INTERACCION.
    MOVE SPACES        TO WS-CAMPOS-HIS
    MOVE FS-LINEA-HIS  TO WS-LINEA-WORK
    MOVE 1             TO WS-POS-INI
    MOVE 1             TO WS-POS-ACT
    MOVE 0             TO WS-CAMPO-NUM
    MOVE FUNCTION LENGTH(FUNCTION TRIM(WS-LINEA-WORK))
        TO WS-LIN-LEN
    PERFORM UNTIL WS-POS-ACT > WS-LIN-LEN + 1
        MOVE WS-LINEA-WORK(WS-POS-ACT:1) TO WS-CHAR
        IF WS-CHAR = "," OR WS-POS-ACT > WS-LIN-LEN
            ADD 1 TO WS-CAMPO-NUM
            MOVE WS-LINEA-WORK(WS-POS-INI:
                WS-POS-ACT - WS-POS-INI) TO WS-BUFFER
            EVALUATE WS-CAMPO-NUM
                WHEN 1 MOVE WS-BUFFER TO WS-HIS-ID
                WHEN 2 MOVE WS-BUFFER TO WS-HIS-TEL
                WHEN 3 MOVE WS-BUFFER TO WS-HIS-TIPO
                WHEN 4 MOVE WS-BUFFER TO WS-HIS-NOTA
                WHEN 5 MOVE WS-BUFFER TO WS-HIS-FECHA
                WHEN 6 MOVE WS-BUFFER TO WS-HIS-CANAL
            END-EVALUATE
            ADD 1 TO WS-POS-ACT
            MOVE WS-POS-ACT TO WS-POS-INI
        ELSE
            ADD 1 TO WS-POS-ACT
        END-IF
    END-PERFORM.

4200-MOSTRAR-INTERACCION.
    IF WS-CONTADOR < WS-LIMITE
        ADD 1 TO WS-CONTADOR
        DISPLAY "----------------------------------"
        DISPLAY " #" WS-CONTADOR
        DISPLAY " Fecha : " FUNCTION TRIM(WS-HIS-FECHA)
        DISPLAY " Tipo  : " FUNCTION TRIM(WS-HIS-TIPO)
        DISPLAY " Canal : " FUNCTION TRIM(WS-HIS-CANAL)
        DISPLAY " Nota  : " FUNCTION TRIM(WS-HIS-NOTA)
    END-IF.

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
    DISPLAY "--- Fin CONSULTAR-HISTORIAL ---"
    DISPLAY " ".
    