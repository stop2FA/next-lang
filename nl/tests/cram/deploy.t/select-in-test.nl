(val deployments : Deploy.table
  (Deploy.table
    ~dev:(Deploy.dev-settings ~host:"localhost" ~port:5432 ~database:"app_dev" ~user:"app" ~password_env:"APP_DB_PASSWORD_DEV")
    ~test:(Deploy.test-settings ~host:"localhost" ~port:5432 ~database:"app_test" ~user:"app" ~password_env:"APP_DB_PASSWORD_TEST")
    ~staging:Deploy.no-staging
    ~prod:(Deploy.prod-settings ~host:"db.example.invalid" ~port:5432 ~database:"app" ~user:"app" ~password_env:"APP_DB_PASSWORD_PROD")))

(test-io "selects an environment"
  (lambda ((env : Eio.env))
    (match (Deploy.select env deployments)
      ((Ok sel) (do (Eio.Flow.copy_string (^ (Deploy.name-of sel) "\n") (Eio.Stdenv.stdout env)) true))
      ((Error e) (do (Eio.Flow.copy_string (^ (Format.to-string Deploy.pp-error e) "\n") (Eio.Stdenv.stdout env)) false)))))
