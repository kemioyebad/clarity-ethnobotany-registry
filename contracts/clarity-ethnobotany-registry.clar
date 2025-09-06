;; Ethnobotanical Knowledge Preservation Engine
;; Immutable botanical specimen authentication and provenance system leveraging blockchain technology
;; Enables distributed scientific collaboration with authenticated access controls and data integrity verification

;; ===============================
;; SYSTEM ERROR DEFINITIONS
;; ===============================

;; Administrative Protocol Constants
(define-constant ARCHIVE_ADMINISTRATOR tx-sender)
(define-constant ERROR_UNAUTHORIZED_ACCESS (err u800))
(define-constant ERROR_SPECIMEN_NOT_FOUND (err u801))  
(define-constant ERROR_DUPLICATE_SPECIMEN (err u802))
(define-constant ERROR_INVALID_SCIENTIFIC_NAME (err u803))
(define-constant ERROR_INVALID_MEASUREMENT_DATA (err u804))
(define-constant ERROR_ACCESS_DENIED (err u805))

;; Sequential specimen tracking variable
(define-data-var specimen-counter uint u0)

;; ===============================
;; PRIMARY DATA STORAGE STRUCTURES
;; ===============================

;; Botanical specimen archive repository
(define-map botanical-specimen-archive
  { specimen-id: uint }
  {
    scientific-nomenclature: (string-ascii 80),
    specimen-curator: principal,
    measurement-data: uint,
    registration-block: uint,
    scientific-description: (string-ascii 256),
    molecular-identifiers: (list 8 (string-ascii 40))
  }
)

;; Research access control matrix
(define-map research-access-permissions
  { specimen-id: uint, researcher: principal }
  { access-granted: bool }
)

;; ===============================
;; INTERNAL VALIDATION UTILITIES
;; ===============================

;; Verifies specimen presence in archive database
(define-private (specimen-exists-in-archive (specimen-id uint))
  (is-some (map-get? botanical-specimen-archive { specimen-id: specimen-id }))
)

;; Validates molecular identifier compliance with standards
(define-private (molecular-identifiers-are-valid (identifiers (list 8 (string-ascii 40))))
  (and
    (> (len identifiers) u0)
    (<= (len identifiers) u8)
    (is-eq (len (filter validate-single-identifier identifiers)) (len identifiers))
  )
)

;; Confirms curator ownership of specimen record
(define-private (verify-curator-authority (specimen-id uint) (curator principal))
  (match (map-get? botanical-specimen-archive { specimen-id: specimen-id })
    specimen-record (is-eq (get specimen-curator specimen-record) curator)
    false
  )
)

;; Validates individual molecular identifier format
(define-private (validate-single-identifier (identifier (string-ascii 40)))
  (and 
    (> (len identifier) u0)
    (< (len identifier) u41)
  )
)

;; Extracts measurement value from specimen record
(define-private (get-specimen-measurement (specimen-id uint))
  (default-to u0 
    (get measurement-data 
      (map-get? botanical-specimen-archive { specimen-id: specimen-id })
    )
  )
)

;; ===============================
;; PUBLIC SPECIMEN MANAGEMENT FUNCTIONS
;; ===============================

;; Registers new botanical specimen with complete metadata
(define-public (register-botanical-specimen (scientific-name (string-ascii 80)) (measurements uint) (description (string-ascii 256)) (identifiers (list 8 (string-ascii 40))))
  (let
    (
      (new-specimen-id (+ (var-get specimen-counter) u1))
    )
    ;; Validate scientific nomenclature parameters
    (asserts! (> (len scientific-name) u0) ERROR_INVALID_SCIENTIFIC_NAME)
    (asserts! (< (len scientific-name) u81) ERROR_INVALID_SCIENTIFIC_NAME)
    ;; Validate measurement data ranges
    (asserts! (> measurements u0) ERROR_INVALID_MEASUREMENT_DATA)
    (asserts! (< measurements u2000000000) ERROR_INVALID_MEASUREMENT_DATA)
    ;; Validate scientific description format
    (asserts! (> (len description) u0) ERROR_INVALID_SCIENTIFIC_NAME)
    (asserts! (< (len description) u257) ERROR_INVALID_SCIENTIFIC_NAME)
    ;; Validate molecular identifier compliance
    (asserts! (molecular-identifiers-are-valid identifiers) ERROR_INVALID_SCIENTIFIC_NAME)

    ;; Store specimen in botanical archive
    (map-insert botanical-specimen-archive
      { specimen-id: new-specimen-id }
      {
        scientific-nomenclature: scientific-name,
        specimen-curator: tx-sender,
        measurement-data: measurements,
        registration-block: block-height,
        scientific-description: description,
        molecular-identifiers: identifiers
      }
    )

    ;; Grant initial access permissions to curator
    (map-insert research-access-permissions
      { specimen-id: new-specimen-id, researcher: tx-sender }
      { access-granted: true }
    )

    ;; Update specimen counter
    (var-set specimen-counter new-specimen-id)
    (ok new-specimen-id)
  )
)

;; Alternative specimen registration with reorganized validation flow
(define-public (archive-plant-specimen (scientific-name (string-ascii 80)) (measurements uint) (description (string-ascii 256)) (identifiers (list 8 (string-ascii 40))))
  (let
    (
      (new-specimen-id (+ (var-get specimen-counter) u1))
    )
    ;; Scientific name validation protocols
    (asserts! (> (len scientific-name) u0) ERROR_INVALID_SCIENTIFIC_NAME)
    (asserts! (< (len scientific-name) u81) ERROR_INVALID_SCIENTIFIC_NAME)
    ;; Measurement data validation protocols
    (asserts! (> measurements u0) ERROR_INVALID_MEASUREMENT_DATA)
    (asserts! (< measurements u2000000000) ERROR_INVALID_MEASUREMENT_DATA)
    ;; Description validation protocols
    (asserts! (> (len description) u0) ERROR_INVALID_SCIENTIFIC_NAME)
    (asserts! (< (len description) u257) ERROR_INVALID_SCIENTIFIC_NAME)
    ;; Molecular identifier validation protocols
    (asserts! (molecular-identifiers-are-valid identifiers) ERROR_INVALID_SCIENTIFIC_NAME)

    ;; Insert into botanical specimen database
    (map-insert botanical-specimen-archive
      { specimen-id: new-specimen-id }
      {
        scientific-nomenclature: scientific-name,
        specimen-curator: tx-sender,
        measurement-data: measurements,
        registration-block: block-height,
        scientific-description: description,
        molecular-identifiers: identifiers
      }
    )

    ;; Initialize curator access privileges
    (map-insert research-access-permissions
      { specimen-id: new-specimen-id, researcher: tx-sender }
      { access-granted: true }
    )

    ;; Increment sequential specimen identifier
    (var-set specimen-counter new-specimen-id)
    (ok new-specimen-id)
  )
)

;; Modifies existing specimen record with updated scientific information
(define-public (update-specimen-metadata (specimen-id uint) (updated-name (string-ascii 80)) (updated-measurements uint) (updated-description (string-ascii 256)) (updated-identifiers (list 8 (string-ascii 40))))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-archive { specimen-id: specimen-id }) ERROR_SPECIMEN_NOT_FOUND))
    )
    ;; Verify specimen exists and curator has modification rights
    (asserts! (specimen-exists-in-archive specimen-id) ERROR_SPECIMEN_NOT_FOUND)
    (asserts! (is-eq (get specimen-curator specimen-record) tx-sender) ERROR_ACCESS_DENIED)

    ;; Validate updated scientific nomenclature
    (asserts! (> (len updated-name) u0) ERROR_INVALID_SCIENTIFIC_NAME)
    (asserts! (< (len updated-name) u81) ERROR_INVALID_SCIENTIFIC_NAME)
    ;; Validate updated measurement parameters
    (asserts! (> updated-measurements u0) ERROR_INVALID_MEASUREMENT_DATA)
    (asserts! (< updated-measurements u2000000000) ERROR_INVALID_MEASUREMENT_DATA)
    ;; Validate updated scientific description
    (asserts! (> (len updated-description) u0) ERROR_INVALID_SCIENTIFIC_NAME)
    (asserts! (< (len updated-description) u257) ERROR_INVALID_SCIENTIFIC_NAME)
    ;; Validate updated molecular identifiers
    (asserts! (molecular-identifiers-are-valid updated-identifiers) ERROR_INVALID_SCIENTIFIC_NAME)

    ;; Apply updates to specimen record
    (map-set botanical-specimen-archive
      { specimen-id: specimen-id }
      (merge specimen-record { 
        scientific-nomenclature: updated-name, 
        measurement-data: updated-measurements, 
        scientific-description: updated-description, 
        molecular-identifiers: updated-identifiers 
      })
    )
    (ok true)
  )
)

;; Removes specimen from botanical archive system
(define-public (remove-specimen-from-archive (specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-archive { specimen-id: specimen-id }) ERROR_SPECIMEN_NOT_FOUND))
    )
    ;; Verify specimen exists and curator has deletion authority
    (asserts! (specimen-exists-in-archive specimen-id) ERROR_SPECIMEN_NOT_FOUND)
    (asserts! (is-eq (get specimen-curator specimen-record) tx-sender) ERROR_ACCESS_DENIED)

    ;; Permanently delete specimen from archive
    (map-delete botanical-specimen-archive { specimen-id: specimen-id })
    (ok true)
  )
)

;; ===============================
;; DATA RETRIEVAL AND QUERY FUNCTIONS
;; ===============================

;; Retrieves core specimen information with minimal computational cost
(define-public (get-specimen-summary (specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-archive { specimen-id: specimen-id }) ERROR_SPECIMEN_NOT_FOUND))
    )
    ;; Return essential specimen data for quick reference
    (ok {
      scientific-nomenclature: (get scientific-nomenclature specimen-record),
      specimen-curator: (get specimen-curator specimen-record),
      measurement-data: (get measurement-data specimen-record)
    })
  )
)

;; Assembles complete specimen visualization dataset
(define-public (create-specimen-display (specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-archive { specimen-id: specimen-id }) ERROR_SPECIMEN_NOT_FOUND))
    )
    ;; Construct comprehensive specimen display package
    (ok {
      nomenclature: (get scientific-nomenclature specimen-record),
      curator: (get specimen-curator specimen-record),
      measurements: (get measurement-data specimen-record),
      description: (get scientific-description specimen-record),
      identifiers: (get molecular-identifiers specimen-record)
    })
  )
)

;; Generates formatted specimen presentation for research interface
(define-public (generate-specimen-visualization (specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-archive { specimen-id: specimen-id }) ERROR_SPECIMEN_NOT_FOUND))
    )
    ;; Package specimen data for interface visualization
    (ok {
      interface-section: "Botanical Specimen Display",
      scientific-nomenclature: (get scientific-nomenclature specimen-record),
      specimen-curator: (get specimen-curator specimen-record),
      scientific-description: (get scientific-description specimen-record),
      molecular-identifiers: (get molecular-identifiers specimen-record)
    })
  )
)

;; Optimized minimal specimen identifier retrieval
(define-public (get-minimal-specimen-info (specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-archive { specimen-id: specimen-id }) ERROR_SPECIMEN_NOT_FOUND))
    )
    ;; Return citation-ready minimal specimen information
    (ok {
      scientific-nomenclature: (get scientific-nomenclature specimen-record),
      specimen-curator: (get specimen-curator specimen-record)
    })
  )
)

;; Extracts scientific description field from specimen record
(define-public (retrieve-specimen-description (specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-archive { specimen-id: specimen-id }) ERROR_SPECIMEN_NOT_FOUND))
    )
    (ok (get scientific-description specimen-record))
  )
)

;; Validates specimen registration input parameters
(define-public (verify-registration-parameters (scientific-name (string-ascii 80)) (measurements uint) (description (string-ascii 256)) (identifiers (list 8 (string-ascii 40))))
  (begin
    ;; Verify scientific nomenclature meets botanical standards
    (asserts! (> (len scientific-name) u0) ERROR_INVALID_SCIENTIFIC_NAME)
    (asserts! (< (len scientific-name) u81) ERROR_INVALID_SCIENTIFIC_NAME)
    ;; Verify measurement data within acceptable ranges
    (asserts! (> measurements u0) ERROR_INVALID_MEASUREMENT_DATA)
    (asserts! (< measurements u2000000000) ERROR_INVALID_MEASUREMENT_DATA)
    ;; Verify scientific description format compliance
    (asserts! (> (len description) u0) ERROR_INVALID_SCIENTIFIC_NAME)
    (asserts! (< (len description) u257) ERROR_INVALID_SCIENTIFIC_NAME)
    ;; Verify molecular identifier standard conformance
    (asserts! (molecular-identifiers-are-valid identifiers) ERROR_INVALID_SCIENTIFIC_NAME)
    (ok true)
  )
)

