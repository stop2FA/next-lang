(val deployments : Deploy.table
  (Deploy.table
    ~dev:(Deploy.dev-settings ~host:"localhost" ~port:5432 ~database:"app_dev" ~user:"app" ~password_env:"APP_DB_PASSWORD_DEV")
    ~test:(Deploy.test-settings ~host:"localhost" ~port:5432 ~database:"app_test" ~user:"app" ~password_env:"APP_DB_PASSWORD_TEST")
    ~staging:Deploy.no-staging
    ~prod:(Deploy.prod-settings ~host:"db.example.invalid" ~port:5432 ~database:"app" ~user:"app" ~password_env:"APP_DB_PASSWORD_PROD")))

(fn main ((env : Eio.env)) : unit
  (let ((line
          (match (Deploy.select env deployments)
            ((Ok sel) (Deploy.name-of sel))
            ((Error e) (Format.to-string Deploy.pp-error e)))))
    (Eio.Flow.copy_string (^ line "\n") (Eio.Stdenv.stdout env))))
