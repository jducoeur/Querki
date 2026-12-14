In general, we strongly recommend using the real version of Querki (in the cloud, at querki.net) for real work. Convenience aside, running a solid Querki install requires a lot of horsepower: at minimum, about eight nodes if you want everything to be robust and reliable, with sufficient redundancy.

But Querki is intentionally open-source, and local installs for non-commercial use are legit. Here are concise instructions for setting up an install. But keep in mind, it's still pretty involved. This is approximately how I do my own development.

The following assumes that you are doing your development on a Mac; that's where Scala development tends to happen nowadays. It's possible to do it all on Windows (Querki was originally developed using Windows machines), but things tend to be clunkier, and I haven't tried recently.

### Initial Setup

These are one-time tasks, to get your development environment built.

* **Install Homebrew**. In practice, it's almost impossible to do any interesting development on a Mac without Homebrew.
* **Install sbt**. Querki is entirely written in Scala, and uses [sbt](https://www.scala-sbt.org/) to build. It doesn't matter which version of sbt you install; it automatically self-installs the correct version for Querki when it builds.
* **Install an IDE**. Developing Scala using a raw editor kind of sucks. In general, you want to either use IntelliJ IDEA (Community Edition works fine), or the Scala Metals environment with Visual Studio Code or some other LSP-compatible editor.
* **Clone this repo**. All the source code for Querki itself is here; the other open-source components will be downloaded during the build.
* **Install MySQL 8.4**. This is the version Querki runs on in Test and Production. Install it natively with Homebrew, not in Docker: `brew install mysql@8.4`, then `brew services start mysql@8.4` so it starts automatically at login. Querki itself runs in Docker and reaches this MySQL on the host through `host.docker.internal`.
* **Set up the Querki account in MySQL**. As the root MySQL user, create an account to use. You *may* want this to be named to match your host login; that makes logging into the MySQL shell slightly easier, but that's a minor goodie. Assuming that this account is named `querki`, you need to
```
create user 'querki'@'localhost' identified by '<password>';
```
* **Create Querki Databases**. Create two DBs, named `querkisystem` and `querkiuser`.
* **Grant permissions to the Querki account**:
```
GRANT SELECT,INSERT,UPDATE,DELETE,CREATE,DROP,INDEX,REFERENCES on querkisystem.* TO 'querki'@'localhost';
GRANT SELECT,INSERT,UPDATE,DELETE,CREATE,DROP,ALTER on querkiuser.* TO 'querki'@'localhost';
```
* **OLD: Install ccm**. ~~Querki relies on Cassandra for the bulk of the userland data, but setting up a full Cassandra install is a huge headache for a local copy. That is where [ccm](https://github.com/riptano/ccm) comes in: it creates and runs a small Cassandra pseudo-cluster on localhost. It isn't robust enough for commercial use, but it's great for development, and suffices for modest use.~~
* **OLD: Create a ccm cluster**. ~~Tell ccm to use Cassandra 3.0.6, which is what Querki is currently designed for. You can call it whatever you like; the name isn't relevant for Querki.~~
* **Install Docker**. Querki uses Docker for deployment, and the local infrastructure (Cassandra + AWS emulation) also runs in Docker. It's up to you whether to use Docker Desktop (some folks don't like the license) or an alternative.
* **Create application.conf**. In your Querki repo, find the file `querki/scalajvm/conf/application.conf.template`. Copy that to `application.conf`, and fill it all in. There is a *lot* there, and there will be a bunch of things to consider.
* **Create the secrets**. Then find the file `querki/scalajvm/conf/secrets.cass4.conf.template`. Copy it to `querki/localsecrets.cass4.conf`; that exact name is what `mise run local-up` loads into the local Secrets Manager, and it's covered by `.gitignore`. Generate the secret values expected there.
* **Build Querki**. In the `Querki/querki` directory, run `sbt` (which will download a lot of stuff); when that stops, say `compile` (which will download a lot more).
* **Figure out passwords**. Open the sbt Console, and import `querki.security.EncryptionUtil`. That gives you access to the `calcHash()` function. Feed that your desired admin account password, and 20000 iterations. (Or however many iterations you said in `application.conf`.) That will spit out the hashed admin password.
* **Fill in all.sql**. Find the file `querki/scalajvm/conf/evolutions/default/all.sql`. Copy it somewhere, and edit it to suit yourself, filling in all the lines marked **TODO**. This includes the system and admin passwords, which you computed above.
* **Run all.sql**. Now, feed that file to MySQL, for the querkisystem database. This will create the system tables. (The querkiuser database will build itself as you go.)

### Each Time You Start the Machine

Local development requires Cassandra and a local AWS Secrets Manager (via ministack) to be running.

* **Start local infrastructure**. In a terminal in `querki/`, run:
```
mise run local-up
```
This starts Cassandra and ministack (a lightweight Docker-based AWS emulator), then automatically injects the secrets from `localsecrets.cass4.conf` into the local Secrets Manager. Both services run in the background. To stop them: `mise run local-down`.

### Building and Running Querki

The version always comes from `appV` in `build.sbt`; these tasks pick it up automatically.

* **Create the Querki Docker image**: `mise run image`. This runs `sbt Docker/publishLocal`, producing `querkiserver:<appV>` in the local Docker.
* **Run Querki**. Here goes! Either:
  * `mise run run`: run it in the foreground (Ctrl-C to stop). Pass a full version, e.g. `mise run run 3.0.0.12`, to run an older image.
  * `mise run start`: run it in the background as the `querki-local` container, waiting until it answers on port 9000. Then `mise run logs [-f]` to see the log (`--errors` for just the error lines), and `mise run stop` to stop it.

  Under the hood, that's `docker run -e QUERKI_ENV=local -e AWS_ACCESS_KEY_ID=... -e AWS_SECRET_ACCESS_KEY=... -p 9000:9000 querkiserver:<appV>`; the AWS key values are irrelevant, but need to exist in order to boot.
* **Log in and use Querki**. When that settles down, navigate to `http://localhost:9000`, and theoretically it should show you Querki's login page. Try logging in as the admin.