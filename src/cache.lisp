;;;; src/cache.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; LRU cache for index segments and blocks.

(in-package #:kairos/cache)

(defclass cache ()
  ((capacity :initarg :capacity :reader cache-capacity
             :initform 1024
             :documentation "Maximum number of entries the cache will hold.")
   (table    :reader cache-table
             :initform (make-hash-table :test 'eq)
             :documentation "Hash table mapping keys to cache entries.")
   (head     :accessor cache-head :initform nil
             :documentation "Most recently used entry.")
   (tail     :accessor cache-tail :initform nil
             :documentation "Least recently used entry.")
   (size     :accessor cache-size :initform 0
             :documentation "Current number of cached entries.")
   (hits     :accessor cache-hit-count :initform 0)
   (misses   :accessor cache-miss-count :initform 0)
   (last-hit :accessor cache-last-hit :initform nil)
   (lock     :reader cache-lock :initform (bt:make-lock "cache")
             :documentation "Mutex for thread-safe access."))
  (:documentation
   "An LRU (least-recently-used) cache.

Used by peers to cache index segments and blocks fetched from storage,
avoiding repeated round-trips.  When the cache reaches CAPACITY, the
least recently used entry is evicted to make room for new ones.

Hit and miss counts are tracked so that cache sizing can be tuned
empirically via CACHE-STATS.

All operations (CACHE-GET, CACHE-PUT, CACHE-EVICT, CACHE-CLEAR) are
thread-safe via an internal mutex."))

;; Cache entry structure: (key value prev next)
(defstruct cache-entry key value prev next)

(defun make-cache (&key (capacity 1024))
  "Create a new LRU cache with the given CAPACITY (default 1024 entries)."
  (make-instance 'cache :capacity capacity))

(defun cache-get (cache key)
  "Return the cached value for KEY, or NIL if not present.
Updates the entry's position in the LRU list.  The second return value
is T if the key was found, NIL otherwise (so callers can distinguish
a cached NIL value from a miss).

Thread-safe: acquires the cache's internal mutex."
  (bt:with-lock-held ((cache-lock cache))
    (let ((entry (gethash key (cache-table cache))))
      (if entry
          (progn
            (incf (cache-hit-count cache))
            (setf (cache-last-hit cache) t)
            (move-to-front cache entry)
            (values (cache-entry-value entry) t))
          (progn
            (incf (cache-miss-count cache))
            (setf (cache-last-hit cache) nil)
            (values nil nil))))))

(defun cache-put (cache key value)
  "Insert KEY → VALUE into CACHE, evicting the least recently used
entry if at capacity.  If KEY already exists, its value is updated and
moved to the front of the LRU list.

Thread-safe: acquires the cache's internal mutex."
  (bt:with-lock-held ((cache-lock cache))
    (let ((existing (gethash key (cache-table cache))))
      (if existing
          ;; Update existing entry
          (progn
            (setf (cache-entry-value existing) value)
            (move-to-front cache existing))
          ;; Insert new entry
          (progn
            (when (>= (cache-size cache) (cache-capacity cache))
              (evict-tail cache))
            (let ((entry (make-cache-entry :key key :value value)))
              (setf (gethash key (cache-table cache)) entry)
              (insert-at-front cache entry)
              (incf (cache-size cache))))))
    cache))

(defun cache-evict (cache key)
  "Remove KEY from CACHE if present.  Returns T if an entry was
evicted, NIL otherwise.

Thread-safe: acquires the cache's internal mutex."
  (bt:with-lock-held ((cache-lock cache))
    (let ((entry (gethash key (cache-table cache))))
      (when entry
        (remove-entry cache entry)
        (remhash key (cache-table cache))
        (decf (cache-size cache))
        t))))

(defun cache-clear (cache)
  "Remove all entries from CACHE and reset hit/miss statistics.

Thread-safe: acquires the cache's internal mutex."
  (bt:with-lock-held ((cache-lock cache))
    (clrhash (cache-table cache))
    (setf (cache-head cache) nil
          (cache-tail cache) nil
          (cache-size cache) 0
          (cache-hit-count cache) 0
          (cache-miss-count cache) 0
          (cache-last-hit cache) nil)
    cache))

(defun cache-hit-p (cache)
  "Return T if the last CACHE-GET was a hit."
  (cache-last-hit cache))

(defun cache-stats (cache)
  "Return three values: hit count, miss count, and hit rate (0.0-1.0).

Thread-safe: acquires the cache's internal mutex."
  (bt:with-lock-held ((cache-lock cache))
    (let ((hits (cache-hit-count cache))
          (misses (cache-miss-count cache)))
      (let ((total (+ hits misses)))
        (values hits
                misses
                (if (zerop total)
                    0.0
                    (/ hits total)))))))

(defun reset-cache-stats (cache)
  "Reset hit and miss counters to zero.

Thread-safe: acquires the cache's internal mutex."
  (bt:with-lock-held ((cache-lock cache))
    (setf (cache-hit-count cache) 0
          (cache-miss-count cache) 0)
    cache))

;;; --- Internal LRU list management ---

(defun insert-at-front (cache entry)
  "Insert ENTRY at the front (most-recently-used) of the LRU list."
  (setf (cache-entry-prev entry) nil)
  (setf (cache-entry-next entry) (cache-head cache))
  (when (cache-head cache)
    (setf (cache-entry-prev (cache-head cache)) entry))
  (setf (cache-head cache) entry)
  (unless (cache-tail cache)
    (setf (cache-tail cache) entry)))

(defun remove-entry (cache entry)
  "Remove ENTRY from the LRU list (but not from the hash table)."
  (let ((prev (cache-entry-prev entry))
        (next (cache-entry-next entry)))
    (if prev
        (setf (cache-entry-next prev) next)
        (setf (cache-head cache) next))
    (if next
        (setf (cache-entry-prev next) prev)
        (setf (cache-tail cache) prev))
    (setf (cache-entry-prev entry) nil
          (cache-entry-next entry) nil)))

(defun move-to-front (cache entry)
  "Move ENTRY to the front of the LRU list."
  (unless (eq entry (cache-head cache))
    (remove-entry cache entry)
    (insert-at-front cache entry)))

(defun evict-tail (cache)
  "Evict the least-recently-used entry from the cache."
  (when (cache-tail cache)
    (let ((tail (cache-tail cache)))
      (remove-entry cache tail)
      (remhash (cache-entry-key tail) (cache-table cache))
      (decf (cache-size cache)))))

;;; ── Docstrings for auto-generated accessors ──

(setf (documentation 'cache-capacity 'function)
      "Return the maximum number of entries the CACHE can hold.")

(setf (documentation 'cache-size 'function)
      "Return the current number of entries in CACHE.")
