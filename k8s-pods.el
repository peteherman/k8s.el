;;; k8s-pods.el -- Interact with and view K8s pods resources -*- lexical-bindings -*-
;;; Commentary:
;;; Code:

(defvar k8s-pods-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map "e" #'(lambda () (interactive) (k8s-pods--edit (tabulated-list-get-id (point)))))
    (define-key map "i" 'k8s-pods--describe-at-point)
    (define-key map (kbd "RET") 'k8s-pods--exec-at-point)
    (define-key map "g" 'k8s-pods--refresh-entries)
    map)
  "Keymap for k8s-pods-mode.")

(defconst k8s-pods--padding 1)
(defconst k8s-pods--column-format
  [("Name" 20)
   ("Ready" 10)
   ("Status" 10)
   ("Restarts" 10)
   ("Age" 10)])
(defconst k8s-pods--stderr-buffer "*stderr:k8s-pods*")

(define-derived-mode k8s-pods-mode tabulated-list-mode "k8s-pods"
  "Major mode to interact with and view K8s resources."
  (setq tabulated-list-padding k8s-pods--padding)
  (setq tabulated-list-format k8s-pods--column-format)
  (tabulated-list-init-header))

(defun k8s-pods--clear-marker-at-point ()
  "Clear marker at current point and move point upwards one line."
  (interactive)
  (forward-line -1)
  (tabulated-list-put-tag " "))

(defun k8s-pods--insert-marker-at-point (marker)
  "Insert MARKER as tabulated list tag."
  (interactive)
  (tabulated-list-put-tag marker t))

(defun k8s-pods--parse-to-column (pod-json)
  "Parse plist POD-JSON into `k8s-pods--column-format`."
  (let ((column '()))
    (push (vector
           (plist-get (plist-get pod-json :metadata) :name)
           (k8s-pods--parse-json-get-containers-ready pod-json)
           (plist-get (plist-get pod-json :status) :phase)
           (k8s-pods--parse-restart-count pod-json)
           (k8s-pods--parse-age pod-json))
          column)
    (push (plist-get (plist-get pod-json :metadata) :name) column)
    column))

(defun k8s-pods--parse-json-get-containers-ready (pod-json)
  "Parse POD-JSON and return string indicating the readiness of the containers."
  (let ((number-containers 0) (ready-containers 0))
    (seq-doseq (container-spec (plist-get (plist-get pod-json :status) :containerStatuses))
      (setq number-containers (+ number-containers 1))
      (if (plist-get container-spec :ready)
          (setq ready-containers (+ ready-containers 1))))
    (format "%d/%d" ready-containers number-containers)))

(defun k8s-pods--parse-restart-count (pod-json)
  "Parse number of restart counts from POD-JSON."
  (let ((restart-count 0))
    (seq-doseq (container-spec (plist-get (plist-get pod-json :status) :containerStatuses))
      (if (integerp (plist-get container-spec :restartCount))
          (setq restart-count (+ restart-count (plist-get container-spec :restartCount)))))
    (format "%d" restart-count)))

(defun k8s-pods--parse-age (pod-json)
  "Parse the age of a pod from POD-JSON."
  (plist-get (plist-get pod-json :status) :startTime))

(defun k8s-pods--refresh-entries ()
  "Refresh k8s pod entries for table view."
  (interactive)
  (message "Refreshing k8s pods...")
  (setq tabulated-list-entries (k8s-pods--provide-resource-entries local-context local-namespace))
  (tabulated-list-print)
  (message "K8s pods refreshed"))

(defun k8s-pods--build-exec-command (pod-name cmd &optional context namespace)
  "Build k8s exec cmd to execute CMD against POD-NAME in k8s CONTEXT and NAMESPACE."
  (concat "kubectl "
          (if (and (not (string-empty-p context)) (not (eq nil context))) (concat "--context " context))
          (if (and (not (string-empty-p context)) (not (eq nil namespace))) (concat "--namespace " namespace))
          "exec -it "
          pod-name
          " -- "
          cmd))

(defun k8s-pods--execute-parse-resource-command (cmd)
  "Execute CMD and parse the results using json into a list of plists."
  (with-temp-buffer
    (shell-command cmd (current-buffer) (get-buffer-create k8s-pods--stderr-buffer))
    (json-parse-buffer :object-type 'plist)))

(defun k8s-pods--build-get-resource-command (resource &optional context namespace)
  "Build shell command to execute to fetch k8s RESOURCE.
Can optionally provide CONTEXT and NAMESPACE."
  (concat "kubectl "
          (if (and context (not (string-empty-p context))) (concat "--context " (string-trim context) " "))
          (if (and namespace (not (string-empty-p namespace))) (concat "--namespace " (string-trim namespace) " "))
          "--output=json "
          "get " (string-trim resource)))

(defun k8s-pods--provide-resource-entries (&optional context namespace)
  "Provide k8s entries for table view.  Fetch pods from CONTEXT in NAMESPACE."
  (interactive)
  (let ((raw-json nil) (json-results '()) (results '()))
    (setq raw-json (k8s-pods--execute-parse-resource-command (k8s-pods--build-get-resource-command "pods" context namespace)))
    (setq json-results (plist-get raw-json :items))
    (seq-doseq (json-plist json-results)
      (push (k8s-pods--parse-to-column json-plist) results))
    results))

(defun k8s-pods (&optional context namespace)
  "Fetch k8s pods from k8s CONTEXT and NAMESPACE and enter k8s-pods mode."
  (interactive (if current-prefix-arg
                    (let* ((ctx (read-from-minibuffer "K8s Context: "))
                           (ns (read-from-minibuffer "K8s Namespace: ")))
                      (list
                       (or ctx "")
                       (or ns "")))))
  (pop-to-buffer "*k8s-pods*")
  (k8s-pods-mode)
  (setq-local local-context context)
  (setq-local local-namespace namespace)
  (setq tabulated-list-entries (k8s-pods--provide-resource-entries context namespace))
  (tabulated-list-print))

(defun k8s-pods--edit (pod-name)
  "Edit an existing pod definition for POD-NAME."
  (interactive)
  (let ((cmd (concat "KUBE_EDITOR=\"emacsclient -a=''\" kubectl "
                     (if (and (boundp 'local-context) (not (string-empty-p local-context))) (concat "--context " local-context " ") "")
                     (if (and (boundp 'local-namespace) (not (string-empty-p local-namespace))) (concat "--namespace " local-namespace " ") "")
                     "edit pod " pod-name " >/dev/null")))
    (message (format "command: %s" cmd))
    (async-shell-command cmd (get-buffer-create "*k8s:edit*") (get-buffer-create k8s-pods--stderr-buffer))))

(define-derived-mode k8s-describe-mode special-mode "k8s info"
  "Mode for viewing details of a k8s resource.")

(defvar k8s-describe-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map "q" 'quit-window)
    map))

(defun k8s-pods--describe (pod-name &optional context namespace)
  "Open a new buffer describing k8s POD-NAME in CONTEXT and NAMESPACE."
  (interactive)
  (let ((cmd (concat "kubectl describe "
                      (or (if context (concat "--context " context " ")) "")
                      (or (if namespace (concat "--namespace " namespace " ")) "")
                      "pod " pod-name))
        (buf (get-buffer-create "*k8s info*")))
    (switch-to-buffer buf)
    (erase-buffer)
    (shell-command cmd buf (get-buffer-create k8s-pods--stderr-buffer))
    (k8s-describe-mode)))

(defun k8s-pods--describe-at-point ()
  "Describes current pod at point."
  (interactive)
  (let ((pod-name (tabulated-list-get-id (point)))
        (context (if (boundp 'local-context) local-context))
        (namespace (if (boundp 'local-context) local-context)))
    (k8s-pods--describe pod-name context namespace)))

(defun k8s-pods--exec (pod-name cmd &optional context namespace)
  "Run kubectl exec -it POD-NAME -- CMD with optional CONTEXT and NAMESPACE.
Will open a new buffer in terminal mode named `*<POD-NAME>*` which connects
to a terminal session having executed a command of the format:
kubectl exec -it pod-name -- cmd."
  (let* ((cmd (concat "kubectl exec "
                     (if context (concat "--context " context " ") "")
                     (if namespace (concat "--namespace " namespace " ") "")
                     "-it " pod-name " -- " cmd))
         (term-buffer (make-term pod-name shell-file-name nil "-c" cmd)))
    (set-buffer term-buffer)
    (term-mode)
    (term-char-mode)
    (pop-to-buffer term-buffer)))

(defun k8s-pods--exec-at-point (cmd)
  "Run exec using the pod info at point, CMD, and local context, namespace."
  (interactive "MCommand: ")
  (let ((pod-name (tabulated-list-get-id (point)))
        (context (if (boundp 'local-context) local-context))
        (namespace (if (boundp 'local-namespace) local-namespace)))
    (k8s-pods--exec pod-name cmd context namespace)))

(provide 'k8s-pods)
;;; k8s-pods.el ends here
