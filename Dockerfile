# Prim Zoo Mosh (Morphism Zoo)
# Static PureScript app served via nginx
#
# Build:   docker build -t psd3-zoo .
# Run:     docker run -p 8091:80 psd3-zoo

FROM nginx:alpine

# Copy public files to /zoo/ path (matches URL prefix)
COPY public/ /usr/share/nginx/html/zoo/

# Fix permissions
RUN chmod -R 755 /usr/share/nginx/html/ && \
    find /usr/share/nginx/html/ -type f -exec chmod 644 {} \;

# SPA routing config under /zoo/
RUN echo 'server { \
    listen 80; \
    root /usr/share/nginx/html; \
    index index.html; \
    location /zoo/ { \
        try_files $uri $uri/ /zoo/index.html; \
    } \
}' > /etc/nginx/conf.d/default.conf

EXPOSE 80

HEALTHCHECK --interval=30s --timeout=3s \
  CMD wget -q --spider http://localhost/ || exit 1
