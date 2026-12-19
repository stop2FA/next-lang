(fn main ((env : Eio.env)) : unit
  (let ((t (Deploy.table
             ~dev:(Deploy.dev-settings ~host:"localhost" ~port:5432 ~database:"app_dev" ~user:"app" ~password_env:"APP_DB_PASSWORD_DEV")
             ~test:Deploy.no-test
             ~staging:Deploy.no-staging
             ~prod:(Deploy.prod-settings ~host:"db.example.invalid" ~port:5432 ~database:"app" ~user:"app" ~password_env:"APP_DB_PASSWORD_PROD"))))
    (Eio.Flow.copy_string
      (match (Deploy.select env t)
        ((Ok sel) (^ (Deploy.name-of sel) "\n"))
        ((Error e) (^ (Format.to-string Deploy.pp-error e) "\n")))
      (Eio.Stdenv.stdout env))))
