;;;; demo/kairos-cms/src/blob-store.lisp
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;;
;;;; Binary file storage for CMS images using Kairos blob module.

(in-package #:kairos-cms/blob-store)

(defun store-image (data &key mime-type)
  "Store image DATA (octet vector) and return a blob-ref.
MIME-TYPE should be something like \"image/png\" or \"image/jpeg\"."
  (kairos/blob:store-blob kairos-cms/db:*block-store*
                          data :mime-type mime-type))

(defun get-image (hex-hash)
  "Retrieve image data by its hex hash string."
  (let ((ref (kairos/blob:blob-ref-from-hex hex-hash)))
    (kairos/blob:retrieve-blob kairos-cms/db:*block-store* ref)))

(defun get-image-mime-type (hex-hash)
  "Try to determine MIME type from the hex hash.
Since we store mime-type in the blob-ref but only keep the hex in the
database, we check common image signatures."
  (let ((data (get-image hex-hash)))
    (when (and data (>= (length data) 4))
      (cond
        ;; PNG: 89 50 4E 47
        ((and (= (aref data 0) #x89)
              (= (aref data 1) #x50)
              (= (aref data 2) #x4E)
              (= (aref data 3) #x47))
         "image/png")
        ;; JPEG: FF D8 FF
        ((and (= (aref data 0) #xFF)
              (= (aref data 1) #xD8)
              (= (aref data 2) #xFF))
         "image/jpeg")
        ;; GIF: 47 49 46 38
        ((and (= (aref data 0) #x47)
              (= (aref data 1) #x49)
              (= (aref data 2) #x46)
              (= (aref data 3) #x38))
         "image/gif")
        ;; WebP: 52 49 46 46 ... 57 45 42 50
        ((and (>= (length data) 12)
              (= (aref data 0) #x52)
              (= (aref data 8) #x57)
              (= (aref data 9) #x45)
              (= (aref data 10) #x42)
              (= (aref data 11) #x50))
         "image/webp")
        (t "application/octet-stream")))))

(defun image-path (hex-hash)
  "Return the URL path for serving an image by its hex hash."
  (format nil "/images/~A" hex-hash))
