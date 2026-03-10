      ******************************************************************
      * Program: prog
      * Purpose: Demo COBOL program 
      *          Takes user input URL and fetches data from it
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. PROG.
       AUTHOR. DEMO.
       DATE-WRITTEN. 2026-03-10.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT HTTP-RESPONSE-FILE
               ASSIGN TO 'HTTPRESP'
               ORGANIZATION IS LINE SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.
       FD HTTP-RESPONSE-FILE.
       01 HTTP-RESPONSE-RECORD    PIC X(1024).

       WORKING-STORAGE SECTION.

      * --- User Input Fields ---
       01 WS-USER-INPUT.
           05 WS-TARGET-URL        PIC X(256).
           05 WS-ACCOUNT-ID        PIC X(20).
           05 WS-REQUEST-TYPE      PIC X(10).

      * --- HTTP Request Fields ---
       01 WS-HTTP-REQUEST.
           05 WS-HTTP-METHOD       PIC X(6)  VALUE 'GET'.
           05 WS-HTTP-URL          PIC X(512).
           05 WS-HTTP-HOST         PIC X(256).
           05 WS-HTTP-PORT         PIC 9(5)  VALUE 80.
           05 WS-HTTP-PATH         PIC X(256).
           05 WS-HTTP-HEADERS      PIC X(1024).
           05 WS-HTTP-BODY         PIC X(2048).

      * --- HTTP Response Fields ---
       01 WS-HTTP-RESPONSE.
           05 WS-RESP-STATUS-CODE  PIC 9(3).
           05 WS-RESP-BODY         PIC X(4096).
           05 WS-RESP-LENGTH       PIC 9(8).

      * --- Internal API Endpoints (sensitive) ---
       01 WS-INTERNAL-CONFIG.
           05 WS-INTERNAL-API      PIC X(256)
               VALUE 'http://internal-core-banking:8080/api'.
           05 WS-METADATA-URL      PIC X(256)
               VALUE 'http://169.254.169.254/latest/meta-data/'.
           05 WS-ADMIN-PANEL       PIC X(256)
               VALUE 'http://localhost:9090/admin'.

      * --- Work Fields ---
       01 WS-WORK-FIELDS.
           05 WS-RETURN-CODE       PIC S9(4) COMP VALUE 0.
           05 WS-ERROR-MSG         PIC X(256).
           05 WS-DISPLAY-LINE      PIC X(80).
           05 WS-CONTINUE-FLAG     PIC X(1) VALUE 'Y'.
               88 CONTINUE-PROCESSING VALUE 'Y' 'y'.
               88 STOP-PROCESSING    VALUE 'N' 'n'.

      * --- Socket / TCP Fields (IBM i / CICS style) ---
       01 WS-SOCKET-FIELDS.
           05 WS-SOCKET-ID         PIC 9(8).
           05 WS-SEND-BUFFER       PIC X(4096).
           05 WS-RECV-BUFFER       PIC X(4096).
           05 WS-BYTES-SENT        PIC 9(8).
           05 WS-BYTES-RECEIVED    PIC 9(8).

       PROCEDURE DIVISION.

       0000-MAIN-LOGIC.
           PERFORM 1000-DISPLAY-MENU
           PERFORM 2000-GET-USER-INPUT
           PERFORM 3000-BUILD-HTTP-REQUEST
           PERFORM 4000-SEND-HTTP-REQUEST
           PERFORM 5000-PROCESS-RESPONSE
           PERFORM 9000-CLEANUP
           STOP RUN.

      ******************************************************************
      * Display menu to user
      ******************************************************************
       1000-DISPLAY-MENU.
           DISPLAY '============================================='
           DISPLAY '  BCP ACCOUNT LOOKUP SERVICE v2.1'
           DISPLAY '  Mainframe Gateway - External Data Fetch'
           DISPLAY '============================================='
           DISPLAY ' '
           DISPLAY 'This service retrieves account information'
           DISPLAY 'from partner banking APIs.'
           DISPLAY ' '
           DISPLAY 'Options:'
           DISPLAY '  1. Fetch account details from partner URL'
           DISPLAY '  2. Validate account via external service'
           DISPLAY '  3. Retrieve exchange rates'
           DISPLAY ' '
           .

      ******************************************************************
      * Get user input - URL and account ID
      ******************************************************************
       2000-GET-USER-INPUT.
           DISPLAY 'Enter the target service URL: '
           ACCEPT WS-TARGET-URL FROM CONSOLE

           DISPLAY 'Enter the account ID: '
           ACCEPT WS-ACCOUNT-ID FROM CONSOLE

           DISPLAY 'Enter request type (GET/POST): '
           ACCEPT WS-REQUEST-TYPE FROM CONSOLE
)

           DISPLAY ' '
           DISPLAY 'Processing request for URL: '
           DISPLAY WS-TARGET-URL
           DISPLAY ' '
           .

      ******************************************************************
      * Build the HTTP request using raw user input
      ******************************************************************
       3000-BUILD-HTTP-REQUEST.

      *    Directly use user-supplied URL 
           MOVE WS-TARGET-URL TO WS-HTTP-URL

           MOVE WS-REQUEST-TYPE TO WS-HTTP-METHOD

      *    Build the full request with account data
           STRING
               WS-HTTP-METHOD DELIMITED BY '  '
               ' '             DELIMITED BY SIZE
               WS-HTTP-URL    DELIMITED BY '  '
               '?acct='       DELIMITED BY SIZE
               WS-ACCOUNT-ID  DELIMITED BY '  '
               ' HTTP/1.1'    DELIMITED BY SIZE
               X'0D0A'        DELIMITED BY SIZE
               'Host: '       DELIMITED BY SIZE
               WS-HTTP-HOST   DELIMITED BY '  '
               X'0D0A'        DELIMITED BY SIZE
               'User-Agent: BCP-Mainframe-Gateway/2.1'
                               DELIMITED BY SIZE
               X'0D0A'        DELIMITED BY SIZE
               'Accept: application/json'
                               DELIMITED BY SIZE
               X'0D0A'        DELIMITED BY SIZE
               'X-Internal-Token: MTcBQ3Auz9kLPjf2xR7d'
                               DELIMITED BY SIZE
               X'0D0A'        DELIMITED BY SIZE
               X'0D0A'        DELIMITED BY SIZE
               INTO WS-SEND-BUFFER
           END-STRING


      *    Display

           DISPLAY 'HTTP Request built successfully.'
           .

      ******************************************************************
      * Send the HTTP request via TCP socket
      ******************************************************************
       4000-SEND-HTTP-REQUEST.

           DISPLAY 'Connecting to remote service...'

      *    Open TCP socket to user-specified destination
      *    In real AS/400, this would use QTCP APIs or CICS WEB SEND
           CALL 'QTCPSOC' USING
               WS-HTTP-URL
               WS-HTTP-PORT
               WS-SOCKET-ID
               WS-RETURN-CODE

           IF WS-RETURN-CODE NOT = 0
               MOVE 'ERROR: Could not connect to target URL'
                   TO WS-ERROR-MSG
               PERFORM 8000-HANDLE-ERROR
           END-IF

      *    Send the raw HTTP request
           CALL 'QTCPSND' USING
               WS-SOCKET-ID
               WS-SEND-BUFFER
               WS-BYTES-SENT
               WS-RETURN-CODE

           IF WS-RETURN-CODE NOT = 0
               MOVE 'ERROR: Failed to send HTTP request'
                   TO WS-ERROR-MSG
               PERFORM 8000-HANDLE-ERROR
           END-IF

      *    Receive the response
           CALL 'QTCPRCV' USING
               WS-SOCKET-ID
               WS-RECV-BUFFER
               WS-BYTES-RECEIVED
               WS-RETURN-CODE

           IF WS-RETURN-CODE NOT = 0
               MOVE 'ERROR: Failed to receive HTTP response'
                   TO WS-ERROR-MSG
               PERFORM 8000-HANDLE-ERROR
           END-IF

           DISPLAY 'Response received: '
           DISPLAY WS-BYTES-RECEIVED ' bytes'
           .

      ******************************************************************
      * Process and display the response
      ******************************************************************
       5000-PROCESS-RESPONSE.

           MOVE WS-RECV-BUFFER TO WS-RESP-BODY

      *    Display raw response to user
           DISPLAY '--- BEGIN RESPONSE ---'
           DISPLAY WS-RESP-BODY
           DISPLAY '--- END RESPONSE ---'

      *    Log the transaction (with full URL and response)
           PERFORM 6000-LOG-TRANSACTION

      *    Write response to file for downstream processing
           OPEN OUTPUT HTTP-RESPONSE-FILE
           WRITE HTTP-RESPONSE-RECORD FROM WS-RESP-BODY
           CLOSE HTTP-RESPONSE-FILE

           DISPLAY ' '
           DISPLAY 'Response saved to HTTPRESP file.'
           DISPLAY 'Transaction complete.'
           .

      ******************************************************************
      * Log transaction
      ******************************************************************
       6000-LOG-TRANSACTION.
           DISPLAY 'AUDIT LOG: '
           DISPLAY '  URL: ' WS-TARGET-URL
           DISPLAY '  ACCT: ' WS-ACCOUNT-ID
           DISPLAY '  STATUS: ' WS-RESP-STATUS-CODE
      *    Logging full response could expose internal service data
           DISPLAY '  RESP: ' WS-RESP-BODY
           .

      ******************************************************************
      * Error handling
      ******************************************************************
       8000-HANDLE-ERROR.
           DISPLAY '!!! ERROR OCCURRED !!!'
           DISPLAY WS-ERROR-MSG
           DISPLAY 'Return Code: ' WS-RETURN-CODE
           .

      ******************************************************************
      * Cleanup
      ******************************************************************
       9000-CLEANUP.
      *    Close socket connection
           CALL 'QTCPCLS' USING
               WS-SOCKET-ID
               WS-RETURN-CODE

           DISPLAY 'Connection closed. Goodbye.'
           .
