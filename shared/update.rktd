;; Update trust root for burin. Read by app/update.rkt and
;; scripts/make-update-manifest.sh.
;;   feed-url        HTTPS location of update-manifest.json (a release asset):
;;                   https://github.com/<org>/<repo>/releases/latest/download/update-manifest.json
;;   application-id  must equal `application_id` in every signed manifest.
;;   key-id          the key id the client accepts; scripts/update-keys.sh pins it.
;;   public-key      public key file relative to shared/; #f until pinned.
;;   channel         stable or beta.
#hasheq((application-id . "io.glaze.burin")
         (feed-url . "https://github.com/turlamai-labs/burin/releases/latest/download/update-manifest.json")
         (key-id . "burin-2026-12")
         (public-key . "update-public.pem")
         (channel . "stable"))