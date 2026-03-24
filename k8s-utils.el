;;; k8s-utils.el -- Utility functions for interacting w/ k8s
;;; Commentary:
;;; Code:

(require 'json)

(defgroup k8s nil
  "K8s customization group."
  :group 'extensions)

(defcustom k8s-context nil
  "Name of context to be used for kubectl commands."
  :type '(string)
  :group 'k8s)

(defcustom k8s-stderr-buffer "*k8s stderr"
  "Name of the buffer to use for displaying k8s stderr from k8s commands."
  :type 'string
  :group 'k8s)



(provide 'k8s-utils)
;;; k8s-utils.el ends here
