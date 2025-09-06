;; Flora Archive Consensus Engine
;; Distributed botanical specimen authentication and provenance management system
;; Enables secure collaborative plant research with immutable record keeping
;; Implements granular access control for scientific data sharing protocols

;; ===============================
;; SYSTEM CONFIGURATION CONSTANTS
;; ===============================

;; Administrative control designation
(define-constant ARCHIVE_ADMINISTRATOR tx-sender)

;; System error response codes
(define-constant ERR_SPECIMEN_NOT_FOUND (err u701))
(define-constant ERR_DUPLICATE_SPECIMEN (err u702))
(define-constant ERR_INVALID_SCIENTIFIC_NAME (err u703))
(define-constant ERR_INVALID_MEASUREMENT_DATA (err u704))
(define-constant ERR_ACCESS_DENIED (err u705))
(define-constant ERR_UNAUTHORIZED_OPERATION (err u700))

;; ===============================
;; DATA STORAGE ARCHITECTURE
;; ===============================

;; Sequential specimen tracking variable
(define-data-var specimen-counter uint u0)

;; Primary botanical specimen data repository
(define-map botanical-specimen-archive
  { specimen-id: uint }
  {
    scientific-nomenclature: (string-ascii 80),
    specimen-curator: principal,
    biometric-measurement: uint,
    registration-block: uint,
    research-description: (string-ascii 256),
    genetic-identifiers: (list 8 (string-ascii 40))
  }
)

;; Research collaboration access control matrix
(define-map research-access-permissions
  { specimen-id: uint, researcher: principal }
  { viewing-privileges: bool }
)

;; ===============================
;; INTERNAL VALIDATION UTILITIES
;; ===============================

;; Validates genetic marker data format and constraints
(define-private (validate-genetic-markers (marker-list (list 8 (string-ascii 40))))
  (and
    (> (len marker-list) u0)
    (<= (len marker-list) u8)
    (is-eq (len (filter validate-single-marker marker-list)) (len marker-list))
  )
)

;; Checks individual genetic marker validity
(define-private (validate-single-marker (genetic-marker (string-ascii 40)))
  (and 
    (> (len genetic-marker) u0)
    (< (len genetic-marker) u41)
  )
)

;; Verifies specimen existence in archive
(define-private (specimen-exists-check (specimen-id uint))
  (is-some (map-get? botanical-specimen-archive { specimen-id: specimen-id }))
)

;; Confirms curator ownership of specimen
(define-private (verify-curator-authority (specimen-id uint) (curator principal))
  (match (map-get? botanical-specimen-archive { specimen-id: specimen-id })
    specimen-record (is-eq (get specimen-curator specimen-record) curator)
    false
  )
)

;; Extracts biometric value from specimen record
(define-private (get-specimen-biometric (specimen-id uint))
  (default-to u0 
    (get biometric-measurement 
      (map-get? botanical-specimen-archive { specimen-id: specimen-id })
    )
  )
)

;; ===============================
;; SPECIMEN MANAGEMENT FUNCTIONS
;; ===============================

;; Registers new botanical specimen with complete metadata
(define-public (register-botanical-specimen (scientific-name (string-ascii 80)) (biometric-data uint) (research-notes (string-ascii 256)) (genetic-markers (list 8 (string-ascii 40))))
  (let
    (
      (new-specimen-id (+ (var-get specimen-counter) u1))
    )
    ;; Validate scientific nomenclature parameters
    (asserts! (> (len scientific-name) u0) ERR_INVALID_SCIENTIFIC_NAME)
    (asserts! (< (len scientific-name) u81) ERR_INVALID_SCIENTIFIC_NAME)

    ;; Validate biometric measurement range
    (asserts! (> biometric-data u0) ERR_INVALID_MEASUREMENT_DATA)
    (asserts! (< biometric-data u2000000000) ERR_INVALID_MEASUREMENT_DATA)

    ;; Validate research documentation
    (asserts! (> (len research-notes) u0) ERR_INVALID_SCIENTIFIC_NAME)
    (asserts! (< (len research-notes) u257) ERR_INVALID_SCIENTIFIC_NAME)

    ;; Validate genetic marker integrity
    (asserts! (validate-genetic-markers genetic-markers) ERR_INVALID_SCIENTIFIC_NAME)

    ;; Store specimen in botanical archive
    (map-insert botanical-specimen-archive
      { specimen-id: new-specimen-id }
      {
        scientific-nomenclature: scientific-name,
        specimen-curator: tx-sender,
        biometric-measurement: biometric-data,
        registration-block: block-height,
        research-description: research-notes,
        genetic-identifiers: genetic-markers
      }
    )

    ;; Initialize curator access permissions
    (map-insert research-access-permissions
      { specimen-id: new-specimen-id, researcher: tx-sender }
      { viewing-privileges: true }
    )

    ;; Update specimen counter
    (var-set specimen-counter new-specimen-id)
    (ok new-specimen-id)
  )
)

;; Alternative specimen registration with reorganized validation flow
(define-public (archive-plant-specimen (scientific-name (string-ascii 80)) (biometric-data uint) (research-notes (string-ascii 256)) (genetic-markers (list 8 (string-ascii 40))))
  (let
    (
      (next-specimen-id (+ (var-get specimen-counter) u1))
    )
    ;; Scientific name format verification
    (asserts! (> (len scientific-name) u0) ERR_INVALID_SCIENTIFIC_NAME)
    (asserts! (< (len scientific-name) u81) ERR_INVALID_SCIENTIFIC_NAME)

    ;; Biometric data range verification
    (asserts! (> biometric-data u0) ERR_INVALID_MEASUREMENT_DATA)
    (asserts! (< biometric-data u2000000000) ERR_INVALID_MEASUREMENT_DATA)

    ;; Research documentation verification
    (asserts! (> (len research-notes) u0) ERR_INVALID_SCIENTIFIC_NAME)
    (asserts! (< (len research-notes) u257) ERR_INVALID_SCIENTIFIC_NAME)

    ;; Genetic marker validation
    (asserts! (validate-genetic-markers genetic-markers) ERR_INVALID_SCIENTIFIC_NAME)

    ;; Commit to distributed botanical ledger
    (map-insert botanical-specimen-archive
      { specimen-id: next-specimen-id }
      {
        scientific-nomenclature: scientific-name,
        specimen-curator: tx-sender,
        biometric-measurement: biometric-data,
        registration-block: block-height,
        research-description: research-notes,
        genetic-identifiers: genetic-markers
      }
    )

    ;; Establish researcher privileges
    (map-insert research-access-permissions
      { specimen-id: next-specimen-id, researcher: tx-sender }
      { viewing-privileges: true }
    )

    ;; Increment specimen sequence
    (var-set specimen-counter next-specimen-id)
    (ok next-specimen-id)
  )
)

;; Updates existing specimen record with revised data
(define-public (modify-specimen-record (specimen-id uint) (updated-name (string-ascii 80)) (updated-biometric uint) (updated-notes (string-ascii 256)) (updated-markers (list 8 (string-ascii 40))))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-archive { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Verify specimen exists and curator authorization
    (asserts! (specimen-exists-check specimen-id) ERR_SPECIMEN_NOT_FOUND)
    (asserts! (is-eq (get specimen-curator specimen-record) tx-sender) ERR_ACCESS_DENIED)

    ;; Validate updated scientific information
    (asserts! (> (len updated-name) u0) ERR_INVALID_SCIENTIFIC_NAME)
    (asserts! (< (len updated-name) u81) ERR_INVALID_SCIENTIFIC_NAME)
    (asserts! (> updated-biometric u0) ERR_INVALID_MEASUREMENT_DATA)
    (asserts! (< updated-biometric u2000000000) ERR_INVALID_MEASUREMENT_DATA)
    (asserts! (> (len updated-notes) u0) ERR_INVALID_SCIENTIFIC_NAME)
    (asserts! (< (len updated-notes) u257) ERR_INVALID_SCIENTIFIC_NAME)
    (asserts! (validate-genetic-markers updated-markers) ERR_INVALID_SCIENTIFIC_NAME)

    ;; Apply specimen record modifications
    (map-set botanical-specimen-archive
      { specimen-id: specimen-id }
      (merge specimen-record { 
        scientific-nomenclature: updated-name, 
        biometric-measurement: updated-biometric, 
        research-description: updated-notes, 
        genetic-identifiers: updated-markers 
      })
    )
    (ok true)
  )
)

;; Removes specimen from botanical archive
(define-public (remove-specimen-from-archive (specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-archive { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Verify specimen existence and curator authority
    (asserts! (specimen-exists-check specimen-id) ERR_SPECIMEN_NOT_FOUND)
    (asserts! (is-eq (get specimen-curator specimen-record) tx-sender) ERR_ACCESS_DENIED)

    ;; Execute specimen removal from archive
    (map-delete botanical-specimen-archive { specimen-id: specimen-id })
    (ok true)
  )
)

;; ===============================
;; DATA RETRIEVAL FUNCTIONS
;; ===============================

;; Retrieves complete specimen visualization data
(define-public (get-specimen-display-data (specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-archive { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Construct comprehensive display package
    (ok {
      display-section: "Botanical Specimen Display",
      scientific-nomenclature: (get scientific-nomenclature specimen-record),
      specimen-curator: (get specimen-curator specimen-record),
      research-description: (get research-description specimen-record),
      genetic-identifiers: (get genetic-identifiers specimen-record)
    })
  )
)

;; Retrieves essential specimen information with minimal overhead
(define-public (fetch-specimen-essentials (specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-archive { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Return core specimen metrics
    (ok {
      scientific-nomenclature: (get scientific-nomenclature specimen-record),
      specimen-curator: (get specimen-curator specimen-record),
      biometric-measurement: (get biometric-measurement specimen-record)
    })
  )
)

;; Generates complete specimen visualization dataset
(define-public (create-specimen-visualization (specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-archive { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Build comprehensive visualization data
    (ok {
      nomenclature: (get scientific-nomenclature specimen-record),
      curator: (get specimen-curator specimen-record),
      biometric: (get biometric-measurement specimen-record),
      description: (get research-description specimen-record),
      markers: (get genetic-identifiers specimen-record)
    })
  )
)

;; Ultra-efficient specimen identification retrieval
(define-public (get-specimen-identity (specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-archive { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Return minimal identification data
    (ok {
      scientific-nomenclature: (get scientific-nomenclature specimen-record),
      specimen-curator: (get specimen-curator specimen-record)
    })
  )
)

;; Extracts research description field from specimen
(define-public (retrieve-research-description (specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-archive { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    (ok (get research-description specimen-record))
  )
)

;; ===============================
;; VALIDATION AND UTILITY FUNCTIONS
;; ===============================

;; Validates specimen registration parameters before submission
(define-public (verify-registration-parameters (scientific-name (string-ascii 80)) (biometric-data uint) (research-notes (string-ascii 256)) (genetic-markers (list 8 (string-ascii 40))))
  (begin
    ;; Scientific nomenclature validation
    (asserts! (> (len scientific-name) u0) ERR_INVALID_SCIENTIFIC_NAME)
    (asserts! (< (len scientific-name) u81) ERR_INVALID_SCIENTIFIC_NAME)

    ;; Biometric measurement validation
    (asserts! (> biometric-data u0) ERR_INVALID_MEASUREMENT_DATA)
    (asserts! (< biometric-data u2000000000) ERR_INVALID_MEASUREMENT_DATA)

    ;; Research documentation validation
    (asserts! (> (len research-notes) u0) ERR_INVALID_SCIENTIFIC_NAME)
    (asserts! (< (len research-notes) u257) ERR_INVALID_SCIENTIFIC_NAME)

    ;; Genetic marker format validation
    (asserts! (validate-genetic-markers genetic-markers) ERR_INVALID_SCIENTIFIC_NAME)
    (ok true)
  )
)

