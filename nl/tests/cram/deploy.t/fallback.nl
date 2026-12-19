(fn main ((env : Eio.env)) : unit
  (let ((t (Deploy.table
             ~dev:(Deploy.dev-settings ~host:"localhost" ~port:5432 ~database:"app_dev" ~user:"app" ~password_env:"APP_DB_PASSWORD_DEV")
             ~test:Deploy.no-test
             ~staging:Deploy.no-staging
             ~prod:(Deploy.prod-settings ~host:"db.example.invalid" ~port:5432 ~database:"app" ~user:"app" ~password_env:"APP_DB_PASSWORD_PROD")))
        (sel (match (Deploy.select env t)
               ((Ok s) s)
               ((Error _) (Deploy.Prod (Deploy.prod-settings ~host:"db.example.invalid" ~port:5432 ~database:"app" ~user:"app" ~password_env:"APP_DB_PASSWORD_PROD"))))))
    (Eio.Flow.copy_string (^ (Deploy.name-of sel) "\n") (Eio.Stdenv.stdout env))))
