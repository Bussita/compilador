# CI para las entregas
Los repositorios tienen configurada una _pipeline_ de [CI/CD de GitLab](https://docs.gitlab.com/ci/).

La misma está configurada en el archivo [`.gitlab-ci.yml`](/.gitlab-ci.yml) y su función es compilar el proyecto y
ejecutar los tests que corresponden de manera automática. Será requisito para aprobar las
_merge requests_ que la pipeline se ejecute exitosamente.

## Pipeline
Para su ejecución la pipeline utiliza una imagen de Docker local `compiladores:2026` hecha por la cátedra
que trae la versión pública del compilador ya compilado incluidas sus dependencias para acelerar el proceso.

Utiliza `cache` para acelerar la ejecución de subsiguientes builds y `artifact` para pasar lo que se
buildeo a la etapa de testing.

## _Stages_
El funcionamiento principal de la pipeline está dado por dos stages: `build` y `test`.
Cada stage define un job con el mismo nombre de la stage.

### build
Se encarga de compilar el proyecto y generar el _artifact_ que será utilizado por la próxima stage
y también podrá ser descargado desde GitLab una vez finalizada la pipeline.

### test
Se encarga de ejecutar los tests correspondientes basándose en los _tags_ que hay disponible.

Para esto primero se deciden los valores para `TESTDIRS` y `BACKENDS` en base a los tags de la siguiente
manera:

| Tag | Agrega a `TESTDIRS` | Agrega a `BACKENDS` |
|-----|---------------------|---------------------|
| *(ninguno)*               | `tests/base`         | `eval`                     |
| `entrega/tp1`             | `tests/tp1`          |                            |
| `entrega/tp1-opcional`    | `tests/tp1-opcional` |                            |
| `entrega/tp2`             | `tests/tp2`          |                            |
| `entrega/tp2-opcional`    | `tests/tp2-opcional` |                            |
| `entrega/tp3`             | `tests/tp3`          |                            |
| `entrega/tp3-opcional`    | `tests/tp3-opcional` |                            |
| `entrega/tp4`             |                      | `cek`                      |
| `entrega/tp5`             |                      | `bc_h` y `bc` (VM Haskell y C; compila `vm`) |
| `entrega/tp5-opcional`    |                      |                            |
| `entrega/tp6`             |                      | `cc`                       |
| `entrega/optimizacion`    |                      | `opt eval_opt`             |

Y luego ejecuta los tests haciendo una llamada al comando `make`.

## Tags
Para agregar un tag, por ejemplo `entrega/tp4`, se pueden utilizar los siguientes comandos:
```code
git tag entrega/tp4
git push origin entrega/tp4
```
No hace falta que el tag apunte a un commit particular pero si notar que hace falta que esté
especificado en el comando push porque sino no lo pushea.

## Verificación local
Recordar, antes de crear la merge request, y por lo tanto antes de ejecutar la pipeline, de verificar
localmente que los tests "pasen" para no sobrecargar innecesariamente el LabDCC.
