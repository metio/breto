;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.fs-failure
  "Words for a failed file operation. Java names the files in the message of
  a FileSystemException, and for most of its kinds the cause only in the
  exception's class, so a message alone reads as a bare path. babashka
  resolves only some of those classes, so they are told apart by name.")

(def ^:private causes
  "Class name -> why the operation failed on the file, in words."
  {"java.nio.file.NoSuchFileException" "it does not exist"
   "java.nio.file.DirectoryNotEmptyException" "the directory is not empty"
   "java.nio.file.FileAlreadyExistsException" "it already exists"
   "java.nio.file.AccessDeniedException" "access is denied"
   "java.nio.file.NotDirectoryException" "it is not a directory"
   "java.nio.file.NotLinkException" "it is not a symbolic link"
   "java.nio.file.FileSystemLoopException" "its symbolic links form a loop"})

(defn file-system-exception?
  "Whether `e` is a java.nio.file.FileSystemException, which names the files
  of the operation that failed."
  [e]
  (boolean
   (when (instance? Throwable e)
     (some #(= "java.nio.file.FileSystemException" (.getName ^Class %))
           (take-while some? (iterate #(.getSuperclass ^Class %) (class e)))))))

(defn describe
  "The files `e` names and why the operation failed, as one line, for a
  FileSystemException; nil for any other exception. A plain
  FileSystemException carries its reason in the message already."
  [e]
  (when (file-system-exception? e)
    (let [kind (.getName (class e))]
      (str (ex-message e) ": " (get causes kind "the operation failed")
           " (" (.getSimpleName (class e)) ")"))))

(defn find-in
  "The first FileSystemException among `e` and its causes, or nil."
  [e]
  (->> (iterate #(.getCause ^Throwable %) e)
       (take-while some?)
       (take 16)
       (some #(when (file-system-exception? %) %))))
